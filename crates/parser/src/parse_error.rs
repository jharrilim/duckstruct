use lexer::token::TokenKind;
use std::fmt;
use text_size::TextRange;

#[derive(Debug, PartialEq, Eq, Clone)]
pub enum Expectations {
  Expression,
  Tokens(Vec<TokenKind>),
  /// A `;` between two statements on one line.
  StatementSeparator,
  /// A `,` between two fields on one line (`P { x: 1 y: 2 }`), or a `;` between two trait
  /// methods: on separate lines they need none.
  ItemSeparator(TokenKind, &'static str),
  /// `new` before an object or struct literal, which isn't written any more.
  NoNew,
  /// A struct literal right in the header of an `if`, `match` or `for`, where its `{`
  /// would start the body: it needs brackets.
  StructLiteralInHeader,
  /// A guard's `else` right after a value that ends with a block (`if`, `match`, a loop
  /// or a block): which `else` is which is hard to see.
  BlockBeforeGuardElse,
  /// The file ends with this `(`, `[` or `{` still open (the error is at it).
  Unclosed(TokenKind),
  /// A type before an array pattern (`array [a, b]`), which is written alone.
  TypedArrayPattern,
  /// `struct Name()`: brackets after a struct's or a variant's name, with no types in them.
  NoPositionalFields,
  /// A `|` between two patterns that aren't both types or both values.
  OrPattern,
  /// A `while` with a starting value, `|init|`, but no `|state|` naming it.
  WhileState,
  /// A `with let name = value` with no block after it.
  WithBlock,
  /// A `test` that isn't at the file's top level.
  TestInBlock,
  /// A `bench` that isn't.
  BenchInBlock,
  /// Nothing after the `=` of a parameter's default or a named argument.
  ValueAfterEquals,
  /// A key in a map, `[key: value, ...]`, with no value.
  MapValue,
  /// A `...base` after a field of a struct literal or an object, or a second one: it goes first.
  StructBaseFirst,
  /// A `...` in one with nothing after it.
  StructBaseValue,
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct ParseError {
  pub(super) expected: Expectations,
  pub(super) found: Option<TokenKind>,
  /// The text of the token found, if any (to name an unknown character, or see that a
  /// string was never closed).
  pub(super) found_text: Option<String>,
  /// Byte range in the source (for LSP/tooling).
  pub range: TextRange,
  /// 0-based line number.
  pub line: usize,
}

impl ParseError {
  /// The diagnostic code: what kind of syntax mistake this is.
  pub fn code(&self) -> &'static str {
    match self.expected {
      Expectations::StatementSeparator => return "parse::missing_semicolon",
      Expectations::ItemSeparator(TokenKind::Comma, _) => return "parse::missing_comma",
      Expectations::ItemSeparator(..) => return "parse::missing_semicolon",
      Expectations::NoNew => return "parse::new",
      Expectations::StructLiteralInHeader => return "parse::struct_literal_in_header",
      Expectations::BlockBeforeGuardElse => return "parse::block_before_else",
      Expectations::Unclosed(_) => return "parse::unclosed_delimiter",
      Expectations::TypedArrayPattern => return "parse::typed_array_pattern",
      Expectations::NoPositionalFields => return "parse::no_fields",
      Expectations::OrPattern => return "parse::or_pattern",
      Expectations::WhileState => return "parse::while_state",
      Expectations::WithBlock => return "parse::with_block",
      Expectations::TestInBlock => return "parse::test_in_block",
      Expectations::BenchInBlock => return "parse::bench_in_block",
      Expectations::ValueAfterEquals | Expectations::MapValue => return "parse::expected",
      Expectations::StructBaseFirst | Expectations::StructBaseValue => return "parse::struct_base",
      _ => {}
    }
    if self.stray_closer().is_some() {
      return "parse::unmatched_delimiter";
    }
    match self.unrecognized() {
      Some(Unrecognized::String | Unrecognized::Bytes | Unrecognized::Regex) => {
        "parse::unterminated_string"
      }
      Some(Unrecognized::Comment) => "parse::unterminated_comment",
      Some(Unrecognized::Character(_)) => "parse::unknown_character",
      None => "parse::expected",
    }
  }

  /// The error's title, like `expected `)`, found `;``.
  pub fn message_body(&self) -> String {
    match self.expected {
      Expectations::StatementSeparator => {
        return "expected `;` between two statements on one line".to_string()
      }
      Expectations::ItemSeparator(token, what) => {
        return format!("expected {} between two {}s on one line", token, what)
      }
      Expectations::NoNew => return "`new` isn't needed".to_string(),
      Expectations::StructLiteralInHeader => {
        return "a struct literal here needs brackets".to_string()
      }
      Expectations::BlockBeforeGuardElse => {
        return "a value ending in a block needs brackets before a guard's `else`".to_string()
      }
      Expectations::Unclosed(opener) => return format!("unclosed {}", opener),
      Expectations::TypedArrayPattern => return "an array pattern doesn't take a type".to_string(),
      Expectations::NoPositionalFields => {
        return "brackets after this name need a type in them".to_string()
      }
      Expectations::OrPattern => {
        return "`|` in a pattern goes between two types or two values".to_string()
      }
      Expectations::WhileState => {
        return "this `while` has a starting value but no name for its state".to_string()
      }
      Expectations::WithBlock => {
        return "a `with let` needs a block, to say how long it lasts".to_string()
      }
      Expectations::TestInBlock => return "a test goes at the top level of a file".to_string(),
      Expectations::BenchInBlock => {
        return "a benchmark goes at the top level of a file".to_string()
      }
      Expectations::ValueAfterEquals => return "expected a value after `=`".to_string(),
      Expectations::MapValue => return "this map's entry has no value".to_string(),
      Expectations::StructBaseFirst => {
        return "a `...` goes before the fields, and there's only one".to_string()
      }
      Expectations::StructBaseValue => return "this `...` has no value".to_string(),
      _ => {}
    }
    match self.unrecognized() {
      Some(Unrecognized::String) => return "unterminated string".to_string(),
      Some(Unrecognized::Bytes) => return "unterminated byte literal".to_string(),
      Some(Unrecognized::Regex) => return "unterminated regex literal".to_string(),
      Some(Unrecognized::Comment) => return "unterminated comment".to_string(),
      Some(Unrecognized::Character(c)) => return format!("unknown character `{}`", c),
      None => {}
    }
    if let Some(closer) = self.stray_closer() {
      return format!("unexpected closing `{}`", closer);
    }
    let expected = match &self.expected {
      Expectations::Expression => "an expression".to_string(),
      Expectations::StatementSeparator => "`;`".to_string(),
      Expectations::ItemSeparator(token, _) => token.to_string(),
      Expectations::NoNew
      | Expectations::StructLiteralInHeader
      | Expectations::BlockBeforeGuardElse
      | Expectations::Unclosed(_)
      | Expectations::TypedArrayPattern
      | Expectations::NoPositionalFields
      | Expectations::OrPattern
      | Expectations::WhileState
      | Expectations::WithBlock
      | Expectations::TestInBlock
      | Expectations::BenchInBlock
      | Expectations::ValueAfterEquals
      | Expectations::MapValue
      | Expectations::StructBaseFirst
      | Expectations::StructBaseValue => "something else".to_string(),
      Expectations::Tokens(tokens) => {
        let names: Vec<String> = Self::expected_tokens(tokens)
          .iter()
          .map(|k| k.to_string())
          .collect();
        match names.as_slice() {
          [] => "something else".to_string(),
          [one] => one.clone(),
          [rest @ .., last] => format!("one of {} or {}", rest.join(", "), last),
        }
      }
    };
    format!("expected {}, found {}", expected, self.found_name())
  }

  /// What to write under the spot.
  pub fn label(&self) -> String {
    match self.expected {
      Expectations::StatementSeparator => return "a second statement starts here".to_string(),
      Expectations::ItemSeparator(_, what) => return format!("a second {} starts here", what),
      Expectations::NoNew => return "remove this".to_string(),
      Expectations::StructLiteralInHeader => return "this `{` would start the body".to_string(),
      Expectations::Unclosed(opener) => {
        return format!("this {} is never closed", opener);
      }
      Expectations::BlockBeforeGuardElse => {
        return "this `else` comes right after the value's block".to_string()
      }
      Expectations::TypedArrayPattern => return "remove this".to_string(),
      Expectations::NoPositionalFields => return "expected a type before this".to_string(),
      Expectations::OrPattern => return "not between these patterns".to_string(),
      Expectations::WhileState => return "expected `|state|` before this".to_string(),
      Expectations::WithBlock => return "expected `{` here".to_string(),
      Expectations::TestInBlock | Expectations::BenchInBlock => {
        return "this is inside a block".to_string()
      }
      Expectations::ValueAfterEquals => return "expected a value before this".to_string(),
      Expectations::MapValue => return "expected `: value` before this".to_string(),
      Expectations::StructBaseFirst => return "not after another field".to_string(),
      Expectations::StructBaseValue => return "expected a value before this".to_string(),
      _ => {}
    }
    if let Some(closer) = self.stray_closer() {
      let opener = match closer {
        ")" => "(",
        "]" => "[",
        "*/" => "/*",
        _ => "{",
      };
      return format!("no `{}` before this is still open", opener);
    }
    match self.unrecognized() {
      Some(Unrecognized::String) => "this string is never closed".to_string(),
      Some(Unrecognized::Bytes) => "this byte literal is never closed".to_string(),
      Some(Unrecognized::Regex) => "this regex literal is never closed".to_string(),
      Some(Unrecognized::Comment) => "this comment is never closed".to_string(),
      Some(Unrecognized::Character(_)) => "not part of the language".to_string(),
      None => match self.found {
        None => "the file ends here".to_string(),
        Some(_) => format!("unexpected {}", self.found_name()),
      },
    }
  }

  /// What to do about it, when there's something specific to say.
  pub fn help(&self) -> Option<String> {
    match self.expected {
      Expectations::StatementSeparator => {
        return Some(
          "end the statement before it with `;`, or start this one on a new line".to_string(),
        )
      }
      Expectations::ItemSeparator(token, what) => {
        return Some(format!(
          "end the {} before it with {}, or start this one on a new line",
          what, token
        ))
      }
      Expectations::NoNew => {
        return Some("write a struct as `Point { x: 1 }` and an object as `{ x: 1 }`".to_string())
      }
      Expectations::StructLiteralInHeader => {
        return Some("put the struct literal in brackets: `(Point { x: 0 })`".to_string())
      }
      Expectations::BlockBeforeGuardElse => {
        return Some(
          "put the value in brackets: `let x = (if c { a } else { b }) else { ... }`".to_string(),
        )
      }
      Expectations::Unclosed(opener) => {
        let closer = match opener {
          TokenKind::LeftParenthesis => TokenKind::RightParenthesis,
          TokenKind::LeftBracket => TokenKind::RightBracket,
          _ => TokenKind::RightBrace,
        };
        return Some(format!("close it with {} where it ends", closer));
      }
      Expectations::NoPositionalFields => {
        return Some(
          "a struct without fields is `struct Name {}`, and a variant is only its name".to_string(),
        )
      }
      Expectations::TypedArrayPattern => {
        return Some("only an array matches an array pattern: write `[first, ...rest]`".to_string())
      }
      Expectations::OrPattern => {
        return Some(
          "write a case for each, or types before one pattern: `A | B { x }`".to_string(),
        )
      }
      Expectations::WhileState => {
        return Some("name it after the starting value: `while n < 10 |0| |n| n + 1`".to_string())
      }
      Expectations::MapValue => {
        return Some("each entry of a map is a key and a value: `[\"a\": 1, \"b\": 2]`".to_string())
      }
      Expectations::StructBaseFirst => {
        return Some(
          "write it first, and then the fields that differ: `{ ...p, x: 1 }`".to_string(),
        )
      }
      Expectations::StructBaseValue => {
        return Some("give what the other fields come from: `{ ...p, x: 1 }`".to_string())
      }
      _ => {}
    }
    match self.unrecognized() {
      Some(Unrecognized::String) => Some("end the string with `\"`".to_string()),
      Some(Unrecognized::Bytes) => Some("end the byte literal with `\"`".to_string()),
      Some(Unrecognized::Regex) => Some("end the regex literal with `\"`".to_string()),
      Some(Unrecognized::Comment) => Some(
        "end the comment with `*/`; a `/*` inside it opens another, which needs its own"
          .to_string(),
      ),
      _ => self
        .keyword_for_a_name()
        .map(|word| format!("`{word}` is a word of the language: use another name")),
    }
  }

  /// The keyword that's where only a name could be.
  fn keyword_for_a_name(&self) -> Option<&str> {
    let text = self.found_text.as_deref()?;
    let only_a_name =
      matches!(&self.expected, Expectations::Tokens(kinds) if kinds[..] == [TokenKind::Identifier]);
    let is_word = text.starts_with(|c: char| c.is_ascii_alphabetic());
    let is_other = matches!(
      self.found,
      Some(TokenKind::Identifier | TokenKind::Error | TokenKind::Bytes | TokenKind::Regex)
    );
    (only_a_name && is_word && !is_other).then_some(text)
  }

  /// The expected tokens worth naming: each once, in order, without the ones that would
  /// only continue a type (`::`, `|`, `<` for type arguments) when there are others.
  fn expected_tokens(tokens: &[TokenKind]) -> Vec<TokenKind> {
    let mut out: Vec<TokenKind> = Vec::new();
    for t in tokens {
      // A string's text after a value starts with the value's `}`.
      let t = match t {
        TokenKind::StringMiddle | TokenKind::StringEnd => TokenKind::RightBrace,
        t => *t,
      };
      if !out.contains(&t) {
        out.push(t);
      }
    }
    let main: Vec<TokenKind> = out
      .iter()
      .copied()
      .filter(|t| {
        !matches!(
          t,
          TokenKind::DoubleColon | TokenKind::Pipe | TokenKind::LessThan
        )
      })
      .collect();
    if main.is_empty() {
      out
    } else {
      main
    }
  }

  fn found_name(&self) -> String {
    match (self.found, &self.found_text) {
      (None, _) => "end of file".to_string(),
      // A name or literal: what's written, not what kind it is.
      (
        Some(
          TokenKind::Identifier
          | TokenKind::Number
          | TokenKind::String
          | TokenKind::Bytes
          | TokenKind::Regex
          | TokenKind::Boolean,
        ),
        Some(text),
      ) => format!("`{}`", text),
      // A value's closing `}` in a string, which the text after it is lexed with.
      (Some(TokenKind::StringMiddle | TokenKind::StringEnd), _) => "`}`".to_string(),
      (Some(kind), _) => kind.to_string(),
    }
  }

  /// A closing bracket where none was expected: one that closes nothing.
  fn stray_closer(&self) -> Option<&'static str> {
    let closer = match self.found? {
      TokenKind::RightParenthesis => ")",
      TokenKind::RightBracket => "]",
      TokenKind::RightBrace => "}",
      TokenKind::CommentEnd => "*/",
      _ => return None,
    };
    let expected = match &self.expected {
      Expectations::Tokens(tokens) => tokens.contains(&self.found?),
      Expectations::Expression
      | Expectations::StatementSeparator
      | Expectations::ItemSeparator(..)
      | Expectations::NoNew
      | Expectations::StructLiteralInHeader
      | Expectations::BlockBeforeGuardElse
      | Expectations::Unclosed(_)
      | Expectations::TypedArrayPattern
      | Expectations::NoPositionalFields
      | Expectations::OrPattern
      | Expectations::WhileState
      | Expectations::WithBlock
      | Expectations::TestInBlock
      | Expectations::BenchInBlock
      | Expectations::ValueAfterEquals
      | Expectations::MapValue
      | Expectations::StructBaseFirst
      | Expectations::StructBaseValue => false,
    };
    (!expected).then_some(closer)
  }

  /// A token the lexer didn't recognize: a string missing its closing quote, or a
  /// character the language doesn't use.
  fn unrecognized(&self) -> Option<Unrecognized> {
    if self.found != Some(TokenKind::Error) {
      return None;
    }
    let text = self.found_text.as_deref().unwrap_or("");
    if text.starts_with("/*") {
      return Some(Unrecognized::Comment);
    }
    if text.starts_with("b\"") {
      return Some(Unrecognized::Bytes);
    }
    if text.starts_with("re\"") {
      return Some(Unrecognized::Regex);
    }
    // A string, or the rest of one after a value's `}`, with no closing quote.
    if text.starts_with('"') || (text.starts_with('}') && text.len() > 1) {
      Some(Unrecognized::String)
    } else {
      Some(Unrecognized::Character(text.chars().next().unwrap_or('?')))
    }
  }
}

enum Unrecognized {
  String,
  /// A byte literal with no closing quote.
  Bytes,
  /// A regex literal with no closing quote.
  Regex,
  Comment,
  Character(char),
}

impl fmt::Display for ParseError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(
      f,
      "parse error on line {}: {}",
      self.line + 1,
      self.message_body()
    )
  }
}

#[cfg(test)]
mod tests {
  use super::*;
  use std::ops::Range as StdRange;

  fn check(expected: Vec<TokenKind>, found: Option<TokenKind>, range: StdRange<u32>, output: &str) {
    let error = ParseError {
      expected: Expectations::Tokens(expected),
      found,
      found_text: None,
      range: {
        let start = range.start.into();
        let end = range.end.into();
        TextRange::new(start, end)
      },
      line: 0,
    };

    assert_eq!(error.message_body(), output);
  }

  #[test]
  fn one_expected_did_find() {
    check(
      vec![TokenKind::Equals],
      Some(TokenKind::Identifier),
      10..20,
      "expected `=`, found a name",
    );
  }

  #[test]
  fn one_expected_did_not_find() {
    check(
      vec![TokenKind::RightParenthesis],
      None,
      5..6,
      "expected `)`, found end of file",
    );
  }

  #[test]
  fn two_expected_did_find() {
    check(
      vec![TokenKind::Plus, TokenKind::Minus],
      Some(TokenKind::Equals),
      0..1,
      "expected one of `+` or `-`, found `=`",
    );
  }

  #[test]
  fn multiple_expected_did_find() {
    check(
      vec![
        TokenKind::Number,
        TokenKind::Identifier,
        TokenKind::Minus,
        TokenKind::LeftParenthesis,
      ],
      Some(TokenKind::Let),
      100..105,
      "expected one of a number, a name, `-` or `(`, found `let`",
    );
  }
}
