use lexer::{token::TokenKind, Token};
use rowan::TextRange;

/// Source is a wrapper around a slice of tokens that provides a peekable
/// interface. It also conveniently handles whitespace so the parser doesn't
/// need to.
pub(super) struct Source<'l, 'input> {
  tokens: &'l [Token<'input>],
  cursor: usize,
}

impl<'l, 'input> Source<'l, 'input> {
  pub(super) fn new(tokens: &'l [Token<'input>]) -> Self {
    Self { tokens, cursor: 0 }
  }

  pub(super) fn next_token(&mut self) -> Option<&'l Token<'input>> {
    self.eat_trivia();

    let token = self.tokens.get(self.cursor)?;
    self.cursor += 1;

    Some(token)
  }

  pub(super) fn peek_kind(&mut self) -> Option<TokenKind> {
    self.eat_trivia();
    self.peek_kind_raw()
  }

  fn peek_kind_raw(&self) -> Option<TokenKind> {
    self.peek_token_raw().map(|Token { kind, .. }| *kind)
  }

  /// Peek the next token kind after the current one, skipping trivia.
  /// Used e.g. to distinguish `pub let` from `pub f` without consuming.
  pub(crate) fn peek_next_kind(&self) -> Option<TokenKind> {
    self.peek_nth_kind(1)
  }

  /// Whether the `n`th token from here (skipping trivia) is the name `opaque` and the one
  /// after it, on the same line, `struct`: `opaque` is a word only there.
  pub(crate) fn opaque_struct_at(&self, n: usize) -> bool {
    self.word_before_at(n, "opaque", TokenKind::Struct)
  }

  /// Whether the `|` here opens a loop's starting value, `|init| |state|`: the next one outside
  /// brackets closes it, right before another.
  pub(crate) fn at_loop_start_value(&self) -> bool {
    let tokens = self.tokens.iter().skip(self.cursor).map(|t| t.kind);
    let mut kinds = tokens.filter(|kind| !kind.is_trivia());
    if kinds.next() != Some(TokenKind::Pipe) {
      return false;
    }
    let mut depth = 0;
    while let Some(kind) = kinds.next() {
      match kind {
        TokenKind::LeftParenthesis | TokenKind::LeftBracket | TokenKind::LeftBrace => depth += 1,
        TokenKind::RightParenthesis | TokenKind::RightBracket | TokenKind::RightBrace => {
          if depth == 0 {
            return false;
          }
          depth -= 1;
        }
        TokenKind::Pipe if depth == 0 => return kinds.next() == Some(TokenKind::Pipe),
        // (The next statement's.)
        TokenKind::Let | TokenKind::Semicolon if depth == 0 => return false,
        _ => {}
      }
    }
    false
  }

  /// Whether an `extern` block starts here: the name `extern` and, on the same line, a
  /// string (its calling convention). Anywhere else `extern` is a name.
  pub(crate) fn at_extern(&self) -> bool {
    self.word_before_at(0, "extern", TokenKind::String)
  }

  /// Whether `pub extern "js"` starts here.
  pub(crate) fn at_pub_extern(&self) -> bool {
    self.word_before_at(1, "extern", TokenKind::String)
  }

  /// Whether the `extern` block here is of the browser's things (`extern "js"`) rather than C's.
  pub(crate) fn at_extern_js(&self) -> bool {
    let mut tokens = self.tokens.iter().skip(self.cursor);
    let string = tokens.find(|t| t.kind == TokenKind::String);
    string.is_some_and(|t| t.text == "\"js\"")
  }

  /// Whether `export f` is here, on one line: a function C calls by its name.
  pub(crate) fn at_export(&self) -> bool {
    self.word_before_at(0, "export", TokenKind::Function)
  }

  /// Whether `export type` is here, on one line: a type C holds as a handle.
  pub(crate) fn at_export_type(&self) -> bool {
    let mut tokens = self
      .tokens
      .iter()
      .skip(self.cursor)
      .filter(|t| !t.kind.is_trivia());
    let (Some(export), Some(word)) = (tokens.next(), tokens.next()) else {
      return false;
    };
    export.kind == TokenKind::Identifier
      && export.text == "export"
      && word.kind == TokenKind::Identifier
      && word.text == "type"
      && word.line == export.line
  }

  /// Whether `out` or `take` is here before a parameter's type, on one line: an exported
  /// function's result C reads through a pointer, or what C gives it to let go of.
  pub(crate) fn at_param_mode(&self) -> bool {
    [
      TokenKind::Identifier,
      TokenKind::LeftBracket,
      TokenKind::LeftParenthesis,
    ]
    .iter()
    .any(|next| {
      ["out", "take"]
        .iter()
        .any(|word| self.word_before_at(0, word, *next))
    })
  }

  /// Whether `from "library"` is here, on one line, in an `extern` block's head.
  pub(crate) fn at_extern_from(&self) -> bool {
    self.word_before_at(0, "from", TokenKind::String)
  }

  /// Whether `type Name` is here, on one line, in an `extern` block.
  pub(crate) fn at_extern_type(&self) -> bool {
    self.word_before_at(0, "type", TokenKind::Identifier)
  }

  /// Whether `= "name" {` is here: what JavaScript calls a type, before what's in it.
  pub(crate) fn at_equals_string_brace(&self) -> bool {
    let kinds = [TokenKind::Equals, TokenKind::String, TokenKind::LeftBrace];
    (0..)
      .zip(kinds)
      .all(|(n, kind)| self.peek_nth_kind(n) == Some(kind))
  }

  /// Whether `out`, `take` or `keep` is here before a C function's parameter's type, on one
  /// line.
  pub(crate) fn at_extern_mode(&self) -> bool {
    self.word_before_at(0, "out", TokenKind::Identifier)
      || self.word_before_at(0, "take", TokenKind::Identifier)
      || self.word_before_at(0, "keep", TokenKind::Identifier)
  }

  /// Whether `extern f` is here, on one line, in a type: a C function pointer's type.
  pub(crate) fn at_extern_function_type(&self) -> bool {
    self.word_before_at(0, "extern", TokenKind::Function)
  }

  /// Whether `unsafe {` is here, on one line. Anywhere else `unsafe` is a name.
  pub(crate) fn at_unsafe(&self) -> bool {
    self.word_before_at(0, "unsafe", TokenKind::LeftBrace)
  }

  /// Whether a `with let` starts here, both on one line. Anywhere else `with` is a name.
  pub(crate) fn at_with_let(&self) -> bool {
    self.word_before_at(0, "with", TokenKind::Let)
  }

  /// Whether a test starts here: the name `test`, and on the same line a string, or a name
  /// that's called. Anywhere but at a file's top level, and before anything else, it's a name.
  pub(crate) fn at_test(&self) -> bool {
    self.at_block_named("test")
  }

  /// Whether a benchmark starts here: `bench`, where `test` would start a test.
  pub(crate) fn at_bench(&self) -> bool {
    self.at_block_named("bench")
  }

  fn at_block_named(&self, word: &str) -> bool {
    let called = || {
      self.word_before_at(0, word, TokenKind::Identifier)
        && matches!(
          self.peek_nth_kind(2),
          Some(TokenKind::LeftParenthesis | TokenKind::DoubleColon)
        )
    };
    self.word_before_at(0, word, TokenKind::String)
      || self.word_before_at(0, word, TokenKind::StringStart)
      || called()
  }

  /// Whether the old `new P { ... }` or `new { a: 1 }` starts here, written before `new`
  /// was dropped: the name `new`, then on the same line a name, or an object (any `{` where
  /// a struct literal may go, `literals`; one with fields where it can't).
  pub(crate) fn at_old_new(&self, literals: bool) -> bool {
    let object = || {
      self.word_before_at(0, "new", TokenKind::LeftBrace)
        && (literals
          || (self.peek_nth_kind(2) == Some(TokenKind::Identifier)
            && matches!(
              self.peek_nth_kind(3),
              Some(TokenKind::Colon | TokenKind::Comma)
            )))
    };
    self.word_before_at(0, "new", TokenKind::Identifier) || object()
  }

  /// Whether the `n`th token from here is the name `word`, with a `next` after it on the
  /// same line.
  fn word_before_at(&self, n: usize, named: &str, next: TokenKind) -> bool {
    let mut tokens = self
      .tokens
      .iter()
      .skip(self.cursor)
      .filter(|t| !t.kind.is_trivia());
    let Some(word) = tokens.nth(n) else {
      return false;
    };
    word.kind == TokenKind::Identifier
      && word.text == named
      && tokens
        .next()
        .is_some_and(|t| t.kind == next && t.line == word.line)
  }

  /// The kind of the `n`th token from here, skipping trivia (`0` is the current one).
  pub(crate) fn peek_nth_kind(&self, n: usize) -> Option<TokenKind> {
    self
      .tokens
      .iter()
      .skip(self.cursor)
      .filter(|t| !t.kind.is_trivia())
      .nth(n)
      .map(|t| t.kind)
  }

  /// Index of the next non-trivia token. Used to check that a parse step consumed something.
  pub(crate) fn position(&mut self) -> usize {
    self.eat_trivia();
    self.cursor
  }

  fn eat_trivia(&mut self) {
    while self.at_trivia() {
      self.cursor += 1;
    }
  }

  fn at_trivia(&self) -> bool {
    self.peek_kind_raw().is_some_and(TokenKind::is_trivia)
  }

  pub(crate) fn peek_token(&mut self) -> Option<&Token<'_>> {
    self.eat_trivia();
    self.peek_token_raw()
  }

  fn peek_token_raw(&self) -> Option<&Token<'_>> {
    self.tokens.get(self.cursor)
  }

  pub(crate) fn last_token_range(&self) -> Option<TextRange> {
    self.tokens.last().map(|Token { range, .. }| *range)
  }

  /// The `(`, `[` and `{` never closed in the whole input, outermost first, with where each
  /// is and its line: for an error at the end of the input, which is where they're missed.
  pub(crate) fn unclosed(&self) -> Vec<(TokenKind, TextRange, usize)> {
    let mut open: Vec<&Token<'_>> = Vec::new();
    for token in self.tokens {
      match token.kind {
        TokenKind::LeftParenthesis | TokenKind::LeftBracket | TokenKind::LeftBrace => {
          open.push(token)
        }
        TokenKind::RightParenthesis | TokenKind::RightBracket | TokenKind::RightBrace => {
          let opener = match token.kind {
            TokenKind::RightParenthesis => TokenKind::LeftParenthesis,
            TokenKind::RightBracket => TokenKind::LeftBracket,
            _ => TokenKind::LeftBrace,
          };
          // A stray closer closes nothing.
          if let Some(i) = open.iter().rposition(|t| t.kind == opener) {
            open.truncate(i);
          }
        }
        _ => {}
      }
    }
    open
      .into_iter()
      .map(|t| (t.kind, t.range, t.line))
      .collect()
  }

  /// The line of the last token, for errors at the end of the input.
  pub(crate) fn last_token_line(&self) -> usize {
    self.tokens.last().map(|t| t.line).unwrap_or(0)
  }
}
