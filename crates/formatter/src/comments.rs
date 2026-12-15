//! Which token each comment belongs to.
//!
//! The syntax tree keeps every comment, but inside whichever node was open when the parser
//! reached it: in `let a = 1`, a comment on the line below is part of the `1`. So comments
//! are attached by where they're written instead. One after a token, with nothing but
//! comments following on the line, trails that token; any other leads the token after it.

use std::collections::HashMap;

use syntax::{SyntaxKind, SyntaxNode, SyntaxToken, TextSize};

use crate::doc::{blank_line, concat, hardline, text, Doc};

#[derive(Debug, Clone, PartialEq)]
struct Comment {
  text: String,
  /// The line ends after it.
  ends_line: bool,
  /// An empty line comes before it.
  blank_before: bool,
}

#[derive(Debug, Default)]
struct Around {
  leading: Vec<Comment>,
  trailing: Vec<Comment>,
  /// An empty line comes right before the token (after its leading comments, if any).
  blank_before: bool,
  /// The token isn't on the line of the one before it.
  newline_before: bool,
}

/// Every comment of a file, by the start of the token it belongs to.
#[derive(Debug, Default)]
pub struct Comments {
  around: HashMap<TextSize, Around>,
  /// After the last token, on lines of their own.
  at_end: Vec<Comment>,
}

pub fn is_trivia(kind: SyntaxKind) -> bool {
  matches!(kind, SyntaxKind::Whitespace | SyntaxKind::Comment)
}

/// The tokens of `node` that aren't spaces or comments.
pub fn code_tokens(node: &SyntaxNode) -> impl Iterator<Item = SyntaxToken> {
  node
    .descendants_with_tokens()
    .filter_map(|e| e.into_token())
    .filter(|t| !is_trivia(t.kind()))
}

/// Whether a token of this kind has no space before it.
fn follows_closely(kind: SyntaxKind) -> bool {
  matches!(
    kind,
    SyntaxKind::Comma
      | SyntaxKind::Semicolon
      | SyntaxKind::Colon
      | SyntaxKind::Period
      | SyntaxKind::Question
      | SyntaxKind::RightParenthesis
      | SyntaxKind::RightBracket
  )
}

/// A comment's text without spaces at the ends of its lines (or the `\r` of a `\r\n`).
pub fn clean(comment: &str) -> String {
  let lines: Vec<&str> = comment.split('\n').map(str::trim_end).collect();
  lines.join("\n")
}

impl Comments {
  pub fn new(root: &SyntaxNode) -> Self {
    let mut comments = Self::default();
    let mut previous = None;
    let mut between = Vec::new();
    for token in root
      .descendants_with_tokens()
      .filter_map(|e| e.into_token())
    {
      if is_trivia(token.kind()) {
        between.push(token);
        continue;
      }
      let start = token.text_range().start();
      comments.attach(previous, Some(start), &between);
      between.clear();
      previous = Some(start);
    }
    comments.attach(previous, None, &between);
    comments
  }

  /// Shares out the comments in `between`, what's written from `previous` to `next`.
  fn attach(
    &mut self,
    previous: Option<TextSize>,
    next: Option<TextSize>,
    between: &[SyntaxToken],
  ) {
    let mut found: Vec<Comment> = Vec::new();
    // How many of `found` are on the line of `previous`.
    let mut on_first_line = 0;
    let mut line_ended = false;
    let mut newlines = 0;
    for token in between {
      if token.kind() == SyntaxKind::Whitespace {
        let n = token.text().matches('\n').count();
        newlines += n;
        if n > 0 {
          line_ended = true;
          if let Some(last) = found.last_mut() {
            last.ends_line = true;
          }
        }
      } else {
        found.push(Comment {
          text: clean(token.text()),
          ends_line: false,
          blank_before: newlines > 1,
        });
        newlines = 0;
        if !line_ended {
          on_first_line += 1;
        }
      }
    }

    if let Some(previous) = previous {
      // With the next token on the same line, they lead that one.
      if line_ended || next.is_none() {
        let rest = found.split_off(on_first_line);
        self.around.entry(previous).or_default().trailing = found;
        found = rest;
      }
    }
    match next {
      Some(next) => {
        let around = self.around.entry(next).or_default();
        around.leading = found;
        around.blank_before = newlines > 1;
        around.newline_before = line_ended;
      }
      None => self.at_end = found,
    }
  }

  fn around(&self, token: &SyntaxToken) -> Option<&Around> {
    self.around.get(&token.text_range().start())
  }

  /// Whether an empty line comes before `token` and the comments leading it.
  pub fn blank_before(&self, token: &SyntaxToken) -> bool {
    self.around(token).is_some_and(|a| match a.leading.first() {
      Some(comment) => comment.blank_before,
      None => a.blank_before,
    })
  }

  /// Whether `token` is on a later line than the token before it.
  pub fn newline_before(&self, token: &SyntaxToken) -> bool {
    self.around(token).is_some_and(|a| a.newline_before)
  }

  /// Whether a comment leads `token`, or trails it.
  pub fn leads(&self, token: &SyntaxToken) -> bool {
    self.around(token).is_some_and(|a| !a.leading.is_empty())
  }

  pub fn trails(&self, token: &SyntaxToken) -> bool {
    self.around(token).is_some_and(|a| !a.trailing.is_empty())
  }

  /// Whether a comment that ends its line leads `token`.
  pub fn lines_lead(&self, token: &SyntaxToken) -> bool {
    self
      .around(token)
      .is_some_and(|a| a.leading.iter().any(|c| c.ends_line))
  }

  /// The comments leading the closing bracket `token`, as the last things inside the
  /// brackets.
  pub fn before_closer(&self, token: &SyntaxToken) -> Doc {
    let leading = self.around(token).map_or(&[][..], |a| &a.leading);
    let mut docs = Vec::new();
    let mut after_line = false;
    for c in leading {
      if c.ends_line || after_line {
        docs.push(if c.blank_before {
          blank_line()
        } else {
          hardline()
        });
        docs.push(text(c.text.as_str()));
      } else {
        docs.push(Doc::LeadingComment {
          text: c.text.as_str().into(),
          ends_line: false,
          blank_after: false,
          space_after: false,
        });
      }
      after_line = c.ends_line;
    }
    concat(docs)
  }

  /// The comments leading `token`.
  pub fn leading(&self, token: &SyntaxToken) -> Doc {
    let Some(around) = self.around(token) else {
      return concat([]);
    };
    let blanks = around
      .leading
      .iter()
      .skip(1)
      .map(|c| c.blank_before)
      .chain([around.blank_before]);
    concat(
      around
        .leading
        .iter()
        .zip(blanks)
        .map(|(c, blank_after)| Doc::LeadingComment {
          text: c.text.as_str().into(),
          ends_line: c.ends_line,
          blank_after,
          space_after: !follows_closely(token.kind()),
        }),
    )
  }

  /// The comments trailing `token`.
  pub fn trailing(&self, token: &SyntaxToken) -> Doc {
    let trailing = self.around(token).map_or(&[][..], |a| &a.trailing);
    concat(
      trailing
        .iter()
        .map(|c| Doc::TrailingComment(c.text.as_str().into())),
    )
  }

  /// `printed` in place of `token`, with the token's comments around it.
  pub fn around_token(&self, token: &SyntaxToken, printed: &str) -> Doc {
    concat([self.leading(token), text(printed), self.trailing(token)])
  }

  /// The comments after the last token: whether an empty line comes before each, and its
  /// text.
  pub fn at_end(&self) -> impl Iterator<Item = (bool, &str)> {
    self
      .at_end
      .iter()
      .map(|c| (c.blank_before, c.text.as_str()))
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  /// Each token with comments, as `leading > token < trailing`.
  fn attached(source: &str) -> Vec<String> {
    let root = parser::parse(source).syntax();
    let comments = Comments::new(&root);
    let texts = |c: &[Comment]| {
      let texts: Vec<&str> = c.iter().map(|c| c.text.as_str()).collect();
      texts.join(" ")
    };
    let mut out: Vec<String> = code_tokens(&root)
      .filter_map(|t| {
        let a = comments.around(&t)?;
        let mut s = t.text().to_string();
        if !a.leading.is_empty() {
          s = format!("{} > {s}", texts(&a.leading));
        }
        if !a.trailing.is_empty() {
          s = format!("{s} < {}", texts(&a.trailing));
        }
        (s != t.text()).then_some(s)
      })
      .collect();
    if !comments.at_end.is_empty() {
      out.push(format!("{} > end", texts(&comments.at_end)));
    }
    out
  }

  #[test]
  fn comments_belong_to_the_code_they_are_beside() {
    assert_eq!(
      attached("let x = 1 // one\n// about y\nlet y = 2"),
      ["1 < // one", "// about y > let"]
    );
    assert_eq!(
      attached("f g(a, /* b */ c) = a"),
      ["/* b */ > c"],
      "with code after it on the line"
    );
    assert_eq!(
      attached("[\n  1, // one\n  // none\n]"),
      [", < // one", "// none > ]"]
    );
  }

  #[test]
  fn comments_at_the_ends_of_the_file() {
    assert_eq!(attached("// top\na"), ["// top > a"]);
    assert_eq!(attached("a // b"), ["a < // b"]);
    assert_eq!(attached("a // b\n// c\n"), ["a < // b", "// c > end"]);
    assert_eq!(attached("// only"), ["// only > end"]);
  }

  #[test]
  fn a_block_comment_over_lines_can_lead_the_code_after_it() {
    assert_eq!(attached("a\n/* b\n c */ d"), ["/* b\n c */ > d"]);
  }

  #[test]
  fn empty_lines_are_found_around_comments() {
    let root = parser::parse("a\n\n// b\nc\n// d\n\ne").syntax();
    let comments = Comments::new(&root);
    let tokens: Vec<_> = code_tokens(&root).collect();
    let blanks: Vec<bool> = tokens.iter().map(|t| comments.blank_before(t)).collect();
    assert_eq!(blanks, [false, true, false]);
    // `e` comes after an empty line, but its comment doesn't.
    assert!(comments.around(&tokens[2]).unwrap().blank_before);
  }
}
