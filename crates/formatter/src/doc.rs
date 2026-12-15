//! The layout language: a [`Doc`] says what to print and where lines may break, and
//! [`render`] picks the breaks so lines fit the width.
//!
//! A [`group`] is laid out on one line if it fits there; otherwise its own [`line`]s all
//! become line breaks (the groups inside it are then decided one by one). Comments are
//! part of the language, since where one can go depends on the line it ends up on.

use std::rc::Rc;

use unicode_width::UnicodeWidthStr;

const INDENT: usize = 2;

/// Cloning one is cheap: its parts are shared.
#[derive(Debug, Clone)]
pub enum Doc {
  /// Printed as it is. It may span lines (a string does): those are never indented.
  Text(Rc<str>),
  /// A line break if the group around it is broken (with an empty line too if `blank`),
  /// else `flat`.
  Line {
    flat: &'static str,
    blank: bool,
  },
  /// Always a line break, with an empty line too if `blank`.
  HardLine {
    blank: bool,
  },
  /// One text if the group around it is broken, else another (a trailing comma).
  IfBroken {
    broken: &'static str,
    flat: &'static str,
  },
  /// The lines inside are one level deeper.
  Indent(Rc<Doc>),
  Group {
    doc: Rc<Doc>,
    flow: Flow,
  },
  Concat(Rc<[Doc]>),
  /// The first of these that fits, up to its first line break, or else the last.
  FirstFit {
    options: Rc<[Doc]>,
    flow: Flow,
  },
  /// A value after `=` or `=>`: after a space if it fits there, or on the next line, one
  /// level deeper, if it all fits there. If it fits on neither, it starts on the next line
  /// if `prefer_next_line`.
  Hang {
    doc: Rc<Doc>,
    prefer_next_line: bool,
  },
  /// An `if` written with each branch on its own line, when every line fits; `otherwise`
  /// if one doesn't. With `hang`, it starts on the next line, one level deeper.
  Ladder {
    /// Each with what comes before it on lines of their own (comments).
    lines: Rc<[(Doc, Doc)]>,
    hang: bool,
    otherwise: Rc<Doc>,
  },
  /// A comment before a token. At the start of a line it stays there; elsewhere, one that
  /// something must not follow on its line waits for the line's end.
  LeadingComment {
    text: Rc<str>,
    /// Nothing can, or did, follow it on its line.
    ends_line: bool,
    /// An empty line comes after it.
    blank_after: bool,
    /// What follows it on its line is set off with a space (not a `,`).
    space_after: bool,
  },
  /// A comment after a token, at the end of its line: printed when the line ends, whatever
  /// is printed before then.
  TrailingComment(Rc<str>),
}

pub fn text(s: impl Into<Rc<str>>) -> Doc {
  Doc::Text(s.into())
}

pub fn nil() -> Doc {
  concat([])
}

/// A space, or a line break if the group is broken.
pub fn line() -> Doc {
  Doc::Line {
    flat: " ",
    blank: false,
  }
}

/// Nothing, or a line break if the group is broken.
pub fn softline() -> Doc {
  Doc::Line {
    flat: "",
    blank: false,
  }
}

pub fn hardline() -> Doc {
  Doc::HardLine { blank: false }
}

pub fn blank_line() -> Doc {
  Doc::HardLine { blank: true }
}

pub fn if_broken(broken: &'static str, flat: &'static str) -> Doc {
  Doc::IfBroken { broken, flat }
}

pub fn indent(doc: Doc) -> Doc {
  Doc::Indent(Rc::new(doc))
}

pub fn concat(docs: impl IntoIterator<Item = Doc>) -> Doc {
  Doc::Concat(docs.into_iter().collect())
}

/// Lays `doc` out on one line if it fits. One holding a line break, or a comment that ends
/// its line before the last of it, never does.
pub fn group(doc: Doc) -> Doc {
  let flow = flow(&doc);
  Doc::Group {
    doc: Rc::new(doc),
    flow,
  }
}

/// A group on several lines if `broken`, even if it would fit on one.
pub fn group_broken_if(broken: bool, doc: Doc) -> Doc {
  let mut flow = flow(&doc);
  flow.broken |= broken;
  Doc::Group {
    doc: Rc::new(doc),
    flow,
  }
}

pub fn first_fit(options: impl IntoIterator<Item = Doc>) -> Doc {
  let options: Rc<[Doc]> = options.into_iter().collect();
  let flow = options.first().map(flow).unwrap_or_default();
  Doc::FirstFit { options, flow }
}

/// `doc` with the group it ends with broken, if it ends with one.
pub fn break_last_group(doc: &Doc) -> Option<Doc> {
  match doc {
    Doc::Group { doc, .. } => Some(group_broken_if(true, (**doc).clone())),
    Doc::Concat(docs) => {
      let (last, rest) = docs.split_last()?;
      let last = break_last_group(last)?;
      Some(concat(rest.iter().cloned().chain([last])))
    }
    _ => None,
  }
}

/// What a doc does to the lines around it.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Flow {
  /// It can't be laid out on one line.
  pub broken: bool,
  /// It starts with a comment that ends its line: nothing can come before it on that line.
  pub leads: bool,
  /// It ends with one: nothing can come after it.
  pub trails: bool,
  /// It prints nothing but comments.
  empty: bool,
}

impl Default for Flow {
  fn default() -> Self {
    Self {
      broken: false,
      leads: false,
      trails: false,
      empty: true,
    }
  }
}

impl Flow {
  /// One thing after another. A comment at the very start or end of the two leaves them on
  /// one line; one in the middle doesn't.
  fn then(self, next: Self) -> Self {
    Self {
      broken: self.broken
        || next.broken
        || (self.trails && !next.empty)
        || (!self.empty && next.leads),
      leads: self.leads || (self.empty && next.leads),
      trails: next.trails || (next.empty && self.trails),
      empty: self.empty && next.empty,
    }
  }

  /// It can go in the middle of a line.
  pub fn is_inline(self) -> bool {
    !self.broken && !self.leads && !self.trails
  }
}

pub fn flow(doc: &Doc) -> Flow {
  let nothing = Flow::default();
  match doc {
    Doc::HardLine { .. } => Flow {
      broken: true,
      ..nothing
    },
    Doc::Ladder { .. } => Flow {
      broken: true,
      empty: false,
      ..nothing
    },
    Doc::TrailingComment(_) => Flow {
      trails: true,
      ..nothing
    },
    Doc::LeadingComment { ends_line, .. } => Flow {
      leads: *ends_line,
      ..nothing
    },
    Doc::Text(s) => Flow {
      empty: s.is_empty(),
      ..nothing
    },
    Doc::Line { .. } | Doc::IfBroken { .. } => nothing,
    Doc::Indent(doc) | Doc::Hang { doc, .. } => flow(doc),
    // Worked out when it was made.
    Doc::Group { flow, .. } | Doc::FirstFit { flow, .. } => *flow,
    Doc::Concat(docs) => docs.iter().map(flow).fold(nothing, Flow::then),
  }
}

#[derive(Clone, Copy, PartialEq)]
enum Mode {
  Flat,
  Broken,
}

type Command<'d> = (usize, Mode, &'d Doc);

/// `doc` as text, its lines at most `width` columns where its groups allow, ending with one
/// newline (unless it's empty).
pub fn render(doc: &Doc, width: usize) -> String {
  let mut out = Output::default();
  let mut stack: Vec<Command> = vec![(0, Mode::Broken, doc)];
  while let Some((indent, mode, doc)) = stack.pop() {
    out.indent = indent;
    match doc {
      Doc::Text(s) => out.text(s),
      Doc::Line { flat, blank } => match mode {
        Mode::Flat => out.text(flat),
        Mode::Broken => out.newline(*blank),
      },
      Doc::HardLine { blank } => out.newline(*blank),
      Doc::IfBroken { broken, flat } => out.text(match mode {
        Mode::Flat => flat,
        Mode::Broken => broken,
      }),
      Doc::Indent(doc) => stack.push((indent + INDENT, mode, doc)),
      Doc::Group { doc, flow } => {
        let flat = (indent, Mode::Flat, &**doc);
        let mode = if !flow.broken && fits(flat, &stack, width, out.next_column()) {
          Mode::Flat
        } else {
          Mode::Broken
        };
        stack.push((indent, mode, doc));
      }
      Doc::Concat(docs) => stack.extend(docs.iter().rev().map(|d| (indent, mode, d))),
      Doc::FirstFit { options, .. } => {
        let chosen = options
          .iter()
          .map(|option| (indent, Mode::Flat, option))
          .find(|option| fits(*option, &stack, width, out.next_column()));
        stack.extend(chosen.or(options.last().map(|o| (indent, Mode::Broken, o))));
      }
      Doc::Hang {
        doc,
        prefer_next_line,
      } => {
        let here = (indent, Mode::Flat, &**doc);
        let below = (indent + INDENT, Mode::Flat, &**doc);
        if mode == Mode::Flat || fits(here, &stack, width, out.next_column() + 1) {
          out.text(" ");
          stack.push(here);
        } else if fits(below, &stack, width, indent + INDENT) {
          out.newline(false);
          stack.push(below);
        } else if *prefer_next_line {
          out.newline(false);
          stack.push((indent + INDENT, Mode::Broken, doc));
        } else {
          out.text(" ");
          stack.push((indent, Mode::Broken, doc));
        }
      }
      Doc::Ladder {
        lines,
        hang,
        otherwise,
      } => {
        let inner = if *hang { indent + INDENT } else { indent };
        let starts_line = *hang || out.next_column() == indent;
        let last = lines.len() - 1;
        let all_fit = lines.iter().enumerate().all(|(i, (_, line))| {
          let rest = if i == last { &stack[..] } else { &[] };
          fits((inner, Mode::Flat, line), rest, width, inner)
        });
        if starts_line && all_fit {
          if *hang {
            out.newline(false);
          }
          for (i, (before, line)) in lines.iter().enumerate().rev() {
            stack.push((inner, Mode::Flat, line));
            stack.push((inner, Mode::Flat, before));
            if i > 0 {
              stack.push((inner, Mode::Flat, &Doc::HardLine { blank: false }));
            }
          }
        } else {
          if *hang {
            out.text(" ");
          }
          stack.push((indent, Mode::Broken, otherwise));
        }
      }
      Doc::LeadingComment {
        text,
        ends_line,
        blank_after,
        space_after,
      } => out.leading_comment(text, *ends_line, *blank_after, *space_after),
      Doc::TrailingComment(text) => out.pending.push(text.clone()),
    }
  }
  out.finish()
}

/// Whether `first`, and what follows it up to the next line break, fits from `column`.
fn fits(first: Command, rest: &[Command], width: usize, column: usize) -> bool {
  let Some(mut left) = width.checked_sub(column) else {
    return false;
  };
  let mut rest = rest.iter().rev();
  let mut stack = vec![first];
  loop {
    let Some((indent, mode, doc)) = stack.pop().or_else(|| rest.next().copied()) else {
      return true;
    };
    let printed = match doc {
      Doc::Text(s) => match s.split_once('\n') {
        // The rest of it is on other lines.
        Some((first_line, _)) => return first_line.width() <= left,
        None => s.width(),
      },
      Doc::Line { flat, .. } => match mode {
        Mode::Flat => flat.width(),
        Mode::Broken => return true,
      },
      Doc::HardLine { .. } => return true,
      Doc::IfBroken { broken, flat } => match mode {
        Mode::Flat => flat.width(),
        Mode::Broken => broken.width(),
      },
      Doc::Indent(doc) => {
        stack.push((indent, mode, doc));
        0
      }
      Doc::Group { doc, flow } => {
        let mode = if flow.broken { Mode::Broken } else { mode };
        stack.push((indent, mode, doc));
        0
      }
      Doc::Concat(docs) => {
        stack.extend(docs.iter().rev().map(|d| (indent, mode, d)));
        0
      }
      Doc::FirstFit { options, .. } => {
        let option = match mode {
          Mode::Flat => options.first(),
          Mode::Broken => options.last(),
        };
        stack.extend(option.map(|o| (indent, mode, o)));
        0
      }
      Doc::Hang { doc, .. } => match mode {
        Mode::Flat => {
          stack.push((indent, mode, doc));
          1
        }
        Mode::Broken => return true,
      },
      Doc::Ladder { hang: true, .. } => return true,
      Doc::Ladder { otherwise, .. } => {
        stack.push((indent, mode, otherwise));
        0
      }
      Doc::LeadingComment {
        text, ends_line, ..
      } if !ends_line => text.width() + 1,
      // Comments at the end of a line may run past the width.
      Doc::LeadingComment { .. } | Doc::TrailingComment(_) => 0,
    };
    match left.checked_sub(printed) {
      Some(l) => left = l,
      None => return false,
    }
  }
}

struct Output {
  text: String,
  column: usize,
  /// Nothing is on the current line yet. Its indentation is written with its first text, so
  /// empty lines have none.
  at_line_start: bool,
  /// Something other than a comment is on the current line.
  code_on_line: bool,
  /// The indentation in force.
  indent: usize,
  /// The current line's own indentation.
  line_indent: usize,
  /// Comments waiting for the current line to end, in order.
  pending: Vec<Rc<str>>,
}

impl Default for Output {
  fn default() -> Self {
    Self {
      text: String::new(),
      column: 0,
      at_line_start: true,
      code_on_line: false,
      indent: 0,
      line_indent: 0,
      pending: Vec::new(),
    }
  }
}

impl Output {
  /// The column the next text would start at.
  fn next_column(&self) -> usize {
    if self.at_line_start {
      self.indent
    } else {
      self.column
    }
  }

  fn text(&mut self, s: &str) {
    if !s.is_empty() {
      self.write(s);
      self.code_on_line = true;
    }
  }

  fn write(&mut self, s: &str) {
    if self.at_line_start {
      self.start_line(self.indent);
    }
    self.text.push_str(s);
    match s.rsplit_once('\n') {
      Some((_, last_line)) => self.column = last_line.width(),
      None => self.column += s.width(),
    }
  }

  fn start_line(&mut self, indent: usize) {
    self.text.extend(std::iter::repeat_n(' ', indent));
    self.column = indent;
    self.line_indent = indent;
    self.at_line_start = false;
    self.code_on_line = false;
  }

  /// Ends the current line, if anything is on it, then leaves an empty line if `blank`:
  /// never more than one, and none at the top of the file.
  fn newline(&mut self, blank: bool) {
    self.flush_comments();
    self.end_line();
    if blank && !self.text.is_empty() && !self.text.ends_with("\n\n") {
      self.text.push('\n');
    }
  }

  fn end_line(&mut self) {
    if !self.at_line_start {
      self.text.truncate(self.text.trim_end_matches(' ').len());
      self.text.push('\n');
      self.at_line_start = true;
    }
  }

  fn leading_comment(
    &mut self,
    text: &Rc<str>,
    ends_line: bool,
    blank_after: bool,
    space_after: bool,
  ) {
    let after_code = !self.at_line_start && self.code_on_line;
    if !self.pending.is_empty() || (ends_line && after_code) {
      // After the ones already waiting, or code would follow it on its line.
      self.pending.push(text.clone());
      return;
    }
    if !self.at_line_start && !self.text.ends_with([' ', '(', '[', '{', '|']) {
      self.write(" ");
    }
    self.write(text);
    if ends_line {
      self.newline(blank_after);
    } else if space_after {
      self.write(" ");
    }
  }

  /// Puts the waiting comments at the end of the line. Nothing can follow a `//` comment, so
  /// any after one go on lines of their own.
  fn flush_comments(&mut self) {
    let mut after_line_comment = false;
    for comment in std::mem::take(&mut self.pending) {
      if after_line_comment {
        let indent = self.line_indent;
        self.end_line();
        self.start_line(indent);
      }
      if self.column > self.line_indent && !self.text.ends_with(' ') {
        self.write(" ");
      }
      self.write(&comment);
      after_line_comment = comment.starts_with("//");
    }
  }

  fn finish(mut self) -> String {
    self.newline(false);
    self.text
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  /// `[a, b, ...]`, as lists are laid out.
  fn list(items: impl IntoIterator<Item = Doc>) -> Doc {
    let mut inner = vec![softline()];
    for (i, item) in items.into_iter().enumerate() {
      if i > 0 {
        inner.extend([text(","), line()]);
      }
      inner.push(item);
    }
    inner.push(if_broken(",", ""));
    group(concat([
      text("["),
      indent(concat(inner)),
      softline(),
      text("]"),
    ]))
  }

  fn comment(s: &str, ends_line: bool) -> Doc {
    Doc::LeadingComment {
      text: s.into(),
      ends_line,
      blank_after: false,
      space_after: true,
    }
  }

  #[test]
  fn a_group_stays_on_one_line_up_to_the_width() {
    let doc = list([text("aa"), text("bb")]);
    assert_eq!(render(&doc, 8), "[aa, bb]\n");
    assert_eq!(render(&doc, 7), "[\n  aa,\n  bb,\n]\n");
  }

  #[test]
  fn what_follows_a_group_counts_towards_its_line() {
    let doc = concat([list([text("aa")]), text(".b")]);
    assert_eq!(render(&doc, 6), "[aa].b\n");
    assert_eq!(render(&doc, 5), "[\n  aa,\n].b\n");
  }

  #[test]
  fn an_outer_group_breaks_before_an_inner_one() {
    let doc = list([list([text("aa"), text("bb")]), text("cc")]);
    assert_eq!(render(&doc, 12), "[\n  [aa, bb],\n  cc,\n]\n");
  }

  #[test]
  fn width_is_in_columns_not_bytes() {
    assert_eq!(render(&list([text("ÀÉ")]), 4), "[ÀÉ]\n");
    assert_eq!(render(&list([text("鴨")]), 3), "[\n  鴨,\n]\n");
  }

  #[test]
  fn text_spanning_lines_is_not_indented() {
    let doc = list([text("\"a\n b\""), text("c")]);
    assert_eq!(render(&doc, 80), "[\"a\n b\", c]\n");
    let broken = list([text("\"a\n b\""), hardline(), text("c")]);
    assert!(render(&broken, 80).starts_with("[\n  \"a\n b\""));
  }

  #[test]
  fn empty_lines_collapse_and_have_no_spaces() {
    let doc = indent(concat([
      blank_line(),
      text("a"),
      blank_line(),
      blank_line(),
      hardline(),
      text("b"),
    ]));
    assert_eq!(render(&doc, 80), "  a\n\n  b\n");
  }

  #[test]
  fn a_trailing_comment_waits_for_the_end_of_its_line() {
    let doc = concat([
      text("a"),
      Doc::TrailingComment("// one".into()),
      text(";"),
      hardline(),
      text("b"),
    ]);
    assert_eq!(render(&doc, 80), "a; // one\nb\n");
  }

  #[test]
  fn a_comment_ending_its_line_breaks_the_group() {
    let doc = list([
      concat([text("a"), Doc::TrailingComment("// one".into())]),
      text("b"),
    ]);
    assert_eq!(render(&doc, 80), "[\n  a, // one\n  b,\n]\n");
  }

  #[test]
  fn comments_never_swallow_code_or_each_other() {
    let doc = concat([
      text("let x = "),
      comment("// one", true),
      comment("/* two */", false),
      comment("// three", true),
      text("1"),
    ]);
    assert_eq!(render(&doc, 80), "let x = 1 // one\n/* two */ // three\n");
  }

  #[test]
  fn a_comment_inside_a_line_stays_there() {
    let doc = concat([text("f("), comment("/* n */", false), text("1)")]);
    assert_eq!(render(&doc, 80), "f(/* n */ 1)\n");
    let doc = concat([text("a"), comment("/* n */", false), text("+ 1")]);
    assert_eq!(render(&doc, 80), "a /* n */ + 1\n");
  }

  #[test]
  fn comments_alone_on_a_line_stay_before_the_code() {
    let doc = concat([
      comment("/* one */", false),
      comment("// two", true),
      text("a"),
    ]);
    assert_eq!(render(&doc, 80), "/* one */ // two\na\n");
  }

  #[test]
  fn nothing_is_an_empty_file() {
    assert_eq!(render(&nil(), 80), "");
  }
}
