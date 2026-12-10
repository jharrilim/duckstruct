use lexer::token::TokenKind;
use std::fmt;
use text_size::TextRange;

#[derive(Debug, PartialEq, Eq, Clone)]
pub enum Expectations {
  Expression,
  Tokens(Vec<TokenKind>),
  /// A `;` between two statements on one line.
  StatementSeparator,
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
    if self.expected == Expectations::StatementSeparator {
      return "parse::missing_semicolon";
    }
    if self.stray_closer().is_some() {
      return "parse::unmatched_delimiter";
    }
    match self.unrecognized() {
      Some(Unrecognized::String) => "parse::unterminated_string",
      Some(Unrecognized::Character(_)) => "parse::unknown_character",
      None => "parse::expected",
    }
  }

  /// The error's title, like `expected `)`, found `;``.
  pub fn message_body(&self) -> String {
    if self.expected == Expectations::StatementSeparator {
      return "expected `;` between two statements on one line".to_string();
    }
    match self.unrecognized() {
      Some(Unrecognized::String) => return "unterminated string".to_string(),
      Some(Unrecognized::Character(c)) => return format!("unknown character `{}`", c),
      None => {}
    }
    if let Some(closer) = self.stray_closer() {
      return format!("unexpected closing `{}`", closer);
    }
    let expected = match &self.expected {
      Expectations::Expression => "an expression".to_string(),
      Expectations::StatementSeparator => "`;`".to_string(),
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
    if self.expected == Expectations::StatementSeparator {
      return "a second statement starts here".to_string();
    }
    if let Some(closer) = self.stray_closer() {
      let opener = match closer {
        ")" => "(",
        "]" => "[",
        _ => "{",
      };
      return format!("no `{}` before this is still open", opener);
    }
    match self.unrecognized() {
      Some(Unrecognized::String) => "this string is never closed".to_string(),
      Some(Unrecognized::Character(_)) => "not part of the language".to_string(),
      None => match self.found {
        None => "the file ends here".to_string(),
        Some(_) => format!("unexpected {}", self.found_name()),
      },
    }
  }

  /// What to do about it, when there's something specific to say.
  pub fn help(&self) -> Option<String> {
    if self.expected == Expectations::StatementSeparator {
      return Some(
        "end the statement before it with `;`, or start this one on a new line".to_string(),
      );
    }
    match self.unrecognized() {
      Some(Unrecognized::String) => Some("end the string with `\"`".to_string()),
      _ => None,
    }
  }

  /// The expected tokens worth naming: each once, in order, without the ones that would
  /// only continue a type (`::`, `|`) when there are others.
  fn expected_tokens(tokens: &[TokenKind]) -> Vec<TokenKind> {
    let mut out: Vec<TokenKind> = Vec::new();
    for t in tokens {
      if !out.contains(t) {
        out.push(*t);
      }
    }
    let main: Vec<TokenKind> = out
      .iter()
      .copied()
      .filter(|t| !matches!(t, TokenKind::DoubleColon | TokenKind::Pipe))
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
        Some(TokenKind::Identifier | TokenKind::Number | TokenKind::String | TokenKind::Boolean),
        Some(text),
      ) => format!("`{}`", text),
      (Some(kind), _) => kind.to_string(),
    }
  }

  /// A closing bracket where none was expected: one that closes nothing.
  fn stray_closer(&self) -> Option<&'static str> {
    let closer = match self.found? {
      TokenKind::RightParenthesis => ")",
      TokenKind::RightBracket => "]",
      TokenKind::RightBrace => "}",
      _ => return None,
    };
    let expected = match &self.expected {
      Expectations::Tokens(tokens) => tokens.contains(&self.found?),
      Expectations::Expression | Expectations::StatementSeparator => false,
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
    if text.starts_with('"') {
      Some(Unrecognized::String)
    } else {
      Some(Unrecognized::Character(text.chars().next().unwrap_or('?')))
    }
  }
}

enum Unrecognized {
  String,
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
