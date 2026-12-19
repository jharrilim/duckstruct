pub mod token;

use std::ops::Range;

use logos::Logos;
use text_size::{TextRange, TextSize};
use token::TokenKind;

pub struct Lexer<'a> {
  inner: logos::Lexer<'a, TokenKind>,
  /// The 0-based line the next token starts on.
  line: usize,
  /// For each `${` in a string not yet closed, how many `{`s are open inside it: its `}`
  /// is the one met with none open.
  values: Vec<usize>,
  /// The last token that wasn't whitespace or a comment.
  last: Option<TokenKind>,
  /// The rest of a token split in two: the `.1` of `t.0.1`.
  pending: Vec<Token<'a>>,
}

impl<'a> Lexer<'a> {
  pub fn new(input: &'a str) -> Self {
    Self {
      inner: TokenKind::lexer(input),
      line: 0,
      values: Vec::new(),
      last: None,
      pending: Vec::new(),
    }
  }

  /// After a `.`, a number with a point is two tuple indexes: `t.0.1` is `t`, `.`, `0`, `.`,
  /// `1`, not `t`, `.`, `0.1`. Gives the first, keeping the other two for the next calls.
  fn split_index(&mut self, token: Token<'a>) -> Token<'a> {
    let Some(point) = token.text.find('.') else {
      return token;
    };
    let start = token.range.start();
    let at = |n: usize| start + TextSize::try_from(n).unwrap();
    let piece = |kind, from: usize, to: usize| Token {
      kind,
      text: &token.text[from..to],
      range: TextRange::new(at(from), at(to)),
      line: token.line,
    };
    let len = token.text.len();
    // Given back last first.
    self.pending.push(piece(TokenKind::Number, point + 1, len));
    self
      .pending
      .push(piece(TokenKind::Period, point, point + 1));
    piece(TokenKind::Number, 0, point)
  }

  /// Reads a string's text on from its `"` or a value's closing `}`, to the closing `"`
  /// (`done`) or the next `${` (`more`). A string never closed runs to the end, as an
  /// error.
  fn string_text(&mut self, done: TokenKind, more: TokenKind) -> TokenKind {
    let rest = self.inner.remainder().as_bytes();
    let mut i = 0;
    while i < rest.len() {
      match rest[i] {
        b'\\' => i += 2,
        b'"' => {
          self.inner.bump(i + 1);
          return done;
        }
        b'$' if rest.get(i + 1) == Some(&b'{') => {
          self.inner.bump(i + 2);
          self.values.push(0);
          return more;
        }
        _ => i += 1,
      }
    }
    self.inner.bump(rest.len());
    TokenKind::Error
  }
}

impl Lexer<'_> {
  /// Reads a byte literal on from its `b"` (or a regex literal from its `re"`) to the
  /// closing `"`, as `done`. One never closed runs to the end, as an error.
  fn bytes_text(&mut self, done: TokenKind) -> TokenKind {
    let rest = self.inner.remainder().as_bytes();
    let mut i = 0;
    while i < rest.len() {
      match rest[i] {
        b'\\' => i += 2,
        b'"' => {
          self.inner.bump(i + 1);
          return done;
        }
        _ => i += 1,
      }
    }
    self.inner.bump(rest.len());
    TokenKind::Error
  }
}

impl<'a> Iterator for Lexer<'a> {
  type Item = Token<'a>;

  fn next(&mut self) -> Option<Self::Item> {
    let token = match self.pending.pop() {
      Some(token) => token,
      None => {
        let token = self.read()?;
        if token.kind == TokenKind::Number && self.last == Some(TokenKind::Period) {
          self.split_index(token)
        } else {
          token
        }
      }
    };
    if !matches!(token.kind, TokenKind::Whitespace | TokenKind::Comment) {
      self.last = Some(token.kind);
    }
    Some(token)
  }
}

impl<'a> Lexer<'a> {
  fn read(&mut self) -> Option<Token<'a>> {
    let mut kind = self.inner.next()?;
    match kind {
      TokenKind::String => kind = self.string_text(TokenKind::String, TokenKind::StringStart),
      TokenKind::Bytes => kind = self.bytes_text(TokenKind::Bytes),
      TokenKind::Regex => kind = self.bytes_text(TokenKind::Regex),
      TokenKind::LeftBrace => {
        if let Some(open) = self.values.last_mut() {
          *open += 1;
        }
      }
      TokenKind::RightBrace => match self.values.last_mut() {
        Some(0) => {
          self.values.pop();
          kind = self.string_text(TokenKind::StringEnd, TokenKind::StringMiddle);
        }
        Some(open) => *open -= 1,
        None => {}
      },
      _ => {}
    }
    let text = self.inner.slice();
    // Each newline a token contains (whitespace, or a string spanning lines) moves the
    // next token down a line.
    let line = self.line;
    self.line += text.matches('\n').count();

    // Absolute byte offsets in the full source. (Previously ranges were line-relative, which
    // broke multi-line diagnostics and any consumer treating `TextRange` as file offsets.)
    let range = {
      let Range { start, end } = self.inner.span();
      let start = TextSize::try_from(start).unwrap();
      let end = TextSize::try_from(end).unwrap();
      TextRange::new(start, end)
    };

    Some(Token {
      kind,
      text,
      range,
      line,
    })
  }
}

#[derive(Debug, PartialEq, Eq)]
pub struct Token<'a> {
  pub kind: TokenKind,
  pub text: &'a str,
  /// Byte range in the full source (`TextSize` offsets from the start of the file).
  pub range: TextRange,
  /// 0-based line index for this token (handy for messages; spans use [`Self::range`]).
  pub line: usize,
}

#[cfg(test)]
mod line_tests {
  use super::*;

  #[test]
  fn tokens_know_their_line_after_indentation_and_blank_lines() {
    let src = "struct P {\n  x: number,\n}\n\nf d(p) { p }\nlet s = \"a\nb\"\nlet t = 1";
    let lines: Vec<(&str, usize)> = Lexer::new(src)
      .filter(|t| t.kind != TokenKind::Whitespace)
      .map(|t| (t.text, t.line))
      .collect();
    let line_of = |text: &str| lines.iter().find(|(t, _)| *t == text).unwrap().1;
    assert_eq!(line_of("x"), 1);
    assert_eq!(line_of("f"), 4);
    // A string spanning a line break: what follows it is on the next line.
    assert_eq!(line_of("t"), 7);
  }
}

#[cfg(test)]
mod index_tests {
  use super::*;

  fn tokens(src: &str) -> Vec<(TokenKind, &str)> {
    Lexer::new(src)
      .filter(|t| t.kind != TokenKind::Whitespace)
      .map(|t| (t.kind, t.text))
      .collect()
  }

  #[test]
  fn a_number_with_a_point_after_a_period_is_two_indexes() {
    use TokenKind::*;
    assert_eq!(
      tokens("t.0.1 + 2.5"),
      [
        (Identifier, "t"),
        (Period, "."),
        (Number, "0"),
        (Period, "."),
        (Number, "1"),
        (Plus, "+"),
        (Number, "2.5"),
      ]
    );
    // Ranges stay as they were.
    assert_eq!(
      tokens("0..1.5"),
      [(Number, "0"), (DotDot, ".."), (Number, "1.5")]
    );
    let pieces: Vec<TextRange> = Lexer::new("t.10.2").map(|t| t.range).collect();
    assert_eq!(pieces[2], TextRange::new(2.into(), 4.into()));
    assert_eq!(pieces[4], TextRange::new(5.into(), 6.into()));
  }
}
