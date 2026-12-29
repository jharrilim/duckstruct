use lexer::{token::TokenKind, Token};
use text_size::TextRange;

use syntax::{SyntaxKind, SyntaxNode};

use rowan::GreenNode;

use crate::{
  parse_error::{Expectations, ParseError},
  statements::{stmt, test_stmt},
};

use super::{event::Event, marker::Marker, source::Source};

const RECOVERY_SET: [TokenKind; 1] = [TokenKind::Let];

pub struct Parser<'l, 'input> {
  pub(crate) source: Source<'l, 'input>,
  pub(crate) events: Vec<Event>,
  expected_kinds: Vec<TokenKind>,
  /// Incremented for each [`Event::Error`] (used e.g. to avoid a redundant `let` rhs diagnostic).
  pub(crate) parse_errors_emitted: usize,
  /// The line of the last token consumed, to tell whether the next is on the same line.
  last_line: Option<usize>,
  /// In the header of an `if`, `match` or `for` (or a `for`'s `where`), a `{` after a name
  /// starts the body, not a struct literal (as in Rust). Brackets lift it.
  no_struct_literal: bool,
  /// In a loop's head: a `|` ends the expression (`pipes_end_in`).
  pipes_end: bool,
  /// How many type argument lists (`<...>`) are open, and whether the innermost one just
  /// closed took a `>>` that closes the one around it too.
  pub(crate) type_args_depth: u32,
  pub(crate) closed_by_inner: bool,
  /// The openers already reported as never closed: each is reported once, though the
  /// parser may miss its closer more than once at the end of the input.
  reported_unclosed: Vec<TextRange>,
}

impl<'l, 'input> Parser<'l, 'input> {
  pub(crate) fn new(tokens: &'l [Token<'input>]) -> Self {
    Self {
      source: Source::new(tokens),
      events: Vec::new(),
      expected_kinds: Vec::new(),
      parse_errors_emitted: 0,
      last_line: None,
      no_struct_literal: false,
      pipes_end: false,
      type_args_depth: 0,
      closed_by_inner: false,
      reported_unclosed: Vec::new(),
    }
  }

  /// Run `f` with struct literals after a name allowed (`true`) or not (`false`), then
  /// restore what was in force.
  pub(crate) fn struct_literals<T>(&mut self, allowed: bool, f: impl FnOnce(&mut Self) -> T) -> T {
    let outer = std::mem::replace(&mut self.no_struct_literal, !allowed);
    // In brackets, a `|` is an "or" again, even in a loop's head.
    let pipes = if allowed {
      std::mem::replace(&mut self.pipes_end, false)
    } else {
      self.pipes_end
    };
    let out = f(self);
    self.no_struct_literal = outer;
    self.pipes_end = pipes;
    out
  }

  /// Parses with a `|` ending the expression rather than or-ing: in a loop's head, where
  /// `|init|` and `|acc|` come next.
  pub(crate) fn pipes_end_in<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
    let outer = std::mem::replace(&mut self.pipes_end, true);
    let out = f(self);
    self.pipes_end = outer;
    out
  }

  pub(crate) fn pipes_end(&self) -> bool {
    self.pipes_end
  }

  pub(crate) fn struct_literals_allowed(&self) -> bool {
    !self.no_struct_literal
  }

  /// Whether an argument given by name starts here: `name=`.
  pub(crate) fn at_named_argument(&self) -> bool {
    self.source.peek_nth_kind(0) == Some(TokenKind::Identifier)
      && self.source.peek_nth_kind(1) == Some(TokenKind::Equals)
  }

  /// Whether a `||` here is followed by `|`: in a `for` head, a fold with no starting value,
  /// `|| |acc|`.
  pub(crate) fn at_fold_from_first(&self) -> bool {
    self.source.peek_nth_kind(0) == Some(TokenKind::Or)
      && self.source.peek_nth_kind(1) == Some(TokenKind::Pipe)
  }

  /// Whether a `{` here starts an object (`{ name: ...`, `{ name, ...`, or `{}`, the empty
  /// object) rather than a block. Where only a block can go (the body of an `if`, a loop or
  /// `f name() { }`), `{}` is an empty block, which isn't asked about here.
  pub(crate) fn at_object_start(&self) -> bool {
    (self.source.peek_nth_kind(0) == Some(TokenKind::LeftBrace)
      && self.source.peek_nth_kind(1) == Some(TokenKind::RightBrace))
      || self.at_object_with_fields()
  }

  /// Whether a `{` here starts an object with fields (`{ name: ...` or `{ name, ...`, or a
  /// struct literal's `{ ...base`): what a `{}` can't be told apart from where a block may
  /// follow (`for x in xs {}`).
  pub(crate) fn at_object_with_fields(&self) -> bool {
    if self.source.peek_nth_kind(0) == Some(TokenKind::LeftBrace)
      && self.source.peek_nth_kind(1) == Some(TokenKind::Ellipsis)
    {
      return true;
    }
    if self.source.peek_nth_kind(0) != Some(TokenKind::LeftBrace) {
      return false;
    }
    match (self.source.peek_nth_kind(1), self.source.peek_nth_kind(2)) {
      (Some(TokenKind::Identifier), Some(TokenKind::Colon | TokenKind::Comma)) => true,
      (Some(kind), Some(TokenKind::Colon)) => kind.is_word(),
      _ => false,
    }
  }

  /// Reports a mistake at the current token with its own message (`expected`), consuming
  /// nothing.
  pub(crate) fn report(&mut self, expected: Expectations) {
    let Some(Token {
      kind,
      text,
      range,
      line,
    }) = self.source.peek_token()
    else {
      return;
    };
    let error = ParseError {
      expected,
      found: Some(*kind),
      found_text: Some(text.to_string()),
      range: error_range(*kind, *range),
      line: *line,
    };
    self.events.push(Event::Error(error));
    self.parse_errors_emitted += 1;
  }

  pub(crate) fn parse(mut self) -> Vec<Event> {
    let root_marker = self.start();
    while self.source.peek_kind().is_some() {
      if self.source.at_test() || self.source.at_bench() {
        test_stmt(&mut self);
      } else {
        stmt(&mut self);
      }
    }
    root_marker.complete(&mut self, SyntaxKind::Root);

    self.events
  }

  pub(crate) fn start(&mut self) -> Marker {
    let pos = self.events.len();
    self.events.push(Event::Placeholder);

    Marker::new(pos)
  }

  pub(crate) fn expect(&mut self, kind: TokenKind) {
    if !self.at(kind) {
      self.error();
    }
  }

  pub(crate) fn error(&mut self) {
    let current_token = self.source.peek_token();

    let (found, found_text, range, line) = if let Some(Token {
      kind,
      text,
      range,
      line,
    }) = current_token
    {
      (
        Some(*kind),
        Some(text.to_string()),
        error_range(*kind, *range),
        *line,
      )
    } else {
      // At the end of the input: the very last token's range, just past it.
      let last = self.source.last_token_range().unwrap();
      (
        None,
        None,
        TextRange::empty(last.end()),
        self.source.last_token_line(),
      )
    };

    // At the end of the input, expecting a closer: the opener that's never closed, where
    // it is, says more than where the file ends.
    let closers = [
      TokenKind::RightParenthesis,
      TokenKind::RightBracket,
      TokenKind::RightBrace,
    ];
    let at_end_missing_a_closer =
      found.is_none() && self.expected_kinds.iter().any(|k| closers.contains(k));
    let unclosed = if at_end_missing_a_closer {
      let open = self.source.unclosed();
      // All reported already: nothing more to say.
      if !open.is_empty()
        && open
          .iter()
          .all(|(_, r, _)| self.reported_unclosed.contains(r))
      {
        self.expected_kinds.clear();
        return;
      }
      open
        .into_iter()
        .rev()
        .find(|(_, r, _)| !self.reported_unclosed.contains(r))
    } else {
      None
    };
    if let Some((opener, range, line)) = unclosed {
      self.reported_unclosed.push(range);
      self.expected_kinds.clear();
      self.events.push(Event::Error(ParseError {
        expected: Expectations::Unclosed(opener),
        found,
        found_text,
        range,
        line,
      }));
      self.parse_errors_emitted += 1;
    } else if !self.expected_kinds.is_empty() {
      self.events.push(Event::Error(ParseError {
        expected: Expectations::Tokens(std::mem::take(&mut self.expected_kinds)),
        found,
        found_text: found_text.clone(),
        range,
        line,
      }));
      self.parse_errors_emitted += 1;
    } else {
      self.events.push(Event::Error(ParseError {
        expected: Expectations::Expression,
        found,
        found_text,
        range,
        line,
      }));
      self.parse_errors_emitted += 1;
    }

    if !self.at_recovery_set() && !self.at_end() {
      // A word of the language where a value goes (`f(is) = is)`): what closes the list it's
      // in comes next, so all's well after it.
      let is_alone = self.at_keyword()
        && matches!(
          self.source.peek_next_kind(),
          Some(
            TokenKind::Comma
              | TokenKind::RightParenthesis
              | TokenKind::RightBracket
              | TokenKind::RightBrace
          )
        );
      let m = self.start();
      self.bump();
      m.complete(self, SyntaxKind::Error);
      if is_alone {
        return;
      }
      // Do not emit further diagnostics for junk on the same physical line; the next newline
      // (or `let` in the recovery set) starts a clean resync so following lines parse normally.
      self.recover_skip_rest_of_line(line);
    }
  }

  /// Whether the next token is one of the language's own words.
  pub(crate) fn at_keyword(&mut self) -> bool {
    self.source.peek_token().is_some_and(|t| {
      t.text.starts_with(|c: char| c.is_ascii_alphabetic())
        && !matches!(
          t.kind,
          TokenKind::Identifier
            | TokenKind::Boolean
            | TokenKind::Error
            | TokenKind::Bytes
            | TokenKind::Regex
        )
    })
  }

  /// After a diagnostic on `anchor_line`, consume remaining tokens on that line as `Error`
  /// nodes without additional [`ParseError`] entries (see `error`).
  fn recover_skip_rest_of_line(&mut self, anchor_line: usize) {
    while !self.at_end() && !self.at_recovery_set() {
      let Some(tok) = self.source.peek_token() else {
        break;
      };
      if tok.line != anchor_line {
        break;
      }
      let m = self.start();
      self.bump();
      m.complete(self, SyntaxKind::Error);
    }
  }

  // Similar to error but allows passing in expected tokens. Useful within
  // match when you land on something other than one of the expected branches.
  pub(crate) fn error_expected_one_of(&mut self, expected: &[TokenKind]) {
    self.expected_kinds.extend_from_slice(expected);
    self.error();
  }

  /// Add to the token kinds the next [`Parser::error`] reports as expected.
  pub(crate) fn expected_kinds_extend(&mut self, expected: &[TokenKind]) {
    self.expected_kinds.extend_from_slice(expected);
  }

  pub(crate) fn expected(&mut self, expected: TokenKind) {
    self.expected_kinds.push(expected);
    self.error();
  }

  pub(crate) fn peek(&mut self) -> Option<TokenKind> {
    self.source.peek_kind()
  }

  // Consume the current token and add it to the AST
  pub(crate) fn bump(&mut self) {
    self.expected_kinds.clear();
    if let Some(token) = self.source.next_token() {
      self.last_line = Some(token.line);
      self.events.push(Event::AddToken);
    }
  }

  /// Whether a name is here, or a keyword on the line of what's before it: where only a name can
  /// be, it's one (`cache.match`).
  pub(crate) fn at_any_name(&mut self) -> bool {
    self.at(TokenKind::Identifier)
      || self.next_on_same_line() && self.peek().is_some_and(TokenKind::is_word)
  }

  /// [`Parser::bump`], for a name that may be a keyword.
  pub(crate) fn bump_name(&mut self) {
    self.expected_kinds.clear();
    if let Some(token) = self.source.next_token() {
      self.last_line = Some(token.line);
      self.events.push(Event::AddName);
    }
  }

  /// Whether the next token is on the same line as the last one consumed.
  pub(crate) fn next_on_same_line(&mut self) -> bool {
    let last = self.last_line;
    matches!(self.source.peek_token(), Some(t) if Some(t.line) == last)
  }

  /// Reports a second statement starting on the line of the one before it, without a `;`
  /// between them. Consumes nothing: the second statement still parses.
  pub(crate) fn missing_separator(&mut self) {
    self.report(Expectations::StatementSeparator);
  }

  /// Without consuming anything: the item starting here on the line of the one before needs
  /// `token` between them (`,` between fields, `;` between trait methods); on its own line
  /// it would need none.
  pub(crate) fn missing_item_separator(&mut self, token: TokenKind, what: &'static str) {
    self.report(Expectations::ItemSeparator(token, what));
  }

  pub(crate) fn at(&mut self, kind: TokenKind) -> bool {
    self.expected_kinds.push(kind);
    self.peek() == Some(kind)
  }

  pub(crate) fn at_end(&mut self) -> bool {
    self.peek().is_none()
  }

  fn at_recovery_set(&mut self) -> bool {
    self.peek().is_some_and(|k| RECOVERY_SET.contains(&k))
  }
}

#[derive(Debug)]
pub struct Parse {
  pub root: GreenNode,
  pub errors: Vec<ParseError>,
}

impl Parse {
  pub fn debug_tree(&self) -> String {
    let syntax_node = SyntaxNode::new_root(self.root.clone());
    let formatted = format!("{:#?}", syntax_node);

    // We cut off the last byte because formatting the SyntaxNode adds on a newline at the end.
    formatted[0..formatted.len() - 1].to_string()
  }

  pub fn syntax(&self) -> SyntaxNode {
    SyntaxNode::new_root(self.root.clone())
  }
}

/// Where an error at a token points: a string's text after a value, at the value's `}`
/// it starts with, which is what's unexpected.
fn error_range(kind: TokenKind, range: TextRange) -> TextRange {
  match kind {
    TokenKind::StringMiddle | TokenKind::StringEnd => TextRange::at(range.start(), 1.into()),
    _ => range,
  }
}
