pub mod token;

use std::ops::Range;

use logos::Logos;
use text_size::{TextRange, TextSize};
use token::TokenKind;

pub struct Lexer<'a> {
  inner: logos::Lexer<'a, TokenKind>,
  /// The 0-based line the next token starts on.
  line: usize,
}

impl<'a> Lexer<'a> {
  pub fn new(input: &'a str) -> Self {
    Self {
      inner: TokenKind::lexer(input),
      line: 0,
    }
  }
}

impl<'a> Iterator for Lexer<'a> {
  type Item = Token<'a>;

  fn next(&mut self) -> Option<Self::Item> {
    let kind = self.inner.next()?;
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

    Some(Self::Item {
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
