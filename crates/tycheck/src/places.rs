//! Where code is written, as a program's own messages have it: `src/main.ds:3:5`.

use std::rc::Rc;

use syntax::TextRange;

/// A file of a program: what it's called, and its text.
#[derive(Debug, Clone)]
pub struct File {
  pub label: String,
  pub text: Rc<str>,
}

/// The files of a program and of the modules linked into it.
#[derive(Debug, Clone, Default)]
pub struct Files {
  pub program: Option<File>,
  /// By the module's name.
  pub modules: data_structures::FxHashMap<String, File>,
}

impl Files {
  /// Where `span`, in the linked module `module` or else the program, starts: its file, line
  /// and column, counted from 1.
  pub fn place(&self, module: Option<&str>, span: TextRange) -> String {
    let file = match module {
      Some(name) => self.modules.get(name),
      None => self.program.as_ref(),
    };
    let Some(file) = file else {
      return "an unknown place".to_string();
    };
    let at = usize::from(span.start()).min(file.text.len());
    let before = file.text.get(..at).unwrap_or_default();
    let line = before.matches('\n').count() + 1;
    let column = before.rsplit('\n').next().unwrap_or_default();
    format!("{}:{}:{}", file.label, line, column.chars().count() + 1)
  }
}

/// Which file an expression is written in.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum SourceFile {
  /// The program's own file.
  Program,
  /// A module linked into the program, by its name.
  Module(String),
  /// The prelude, with the parts of the modules the program uses.
  Prelude,
}

/// Where each line of a text starts, to find a place's line and column without reading the
/// text from its start each time.
#[derive(Debug, Clone)]
pub struct Lines {
  starts: Vec<usize>,
}

impl Lines {
  pub fn new(text: &str) -> Self {
    let starts = std::iter::once(0)
      .chain(text.match_indices('\n').map(|(at, _)| at + 1))
      .collect();
    Lines { starts }
  }

  /// The line and column of byte `at` of `text` (the text this was made from), counted from
  /// 1: the column in characters.
  pub fn line_column(&self, text: &str, at: usize) -> (u32, u32) {
    let at = at.min(text.len());
    let line = self.starts.partition_point(|&start| start <= at) - 1;
    let column = text
      .get(self.starts[line]..at)
      .map_or(0, |before| before.chars().count());
    (line as u32 + 1, column as u32 + 1)
  }
}

#[cfg(test)]
mod tests {
  use super::Lines;

  #[test]
  fn lines_and_columns_count_from_one_in_characters() {
    let text = "ab\nçé x\n\nlast";
    let lines = Lines::new(text);
    assert_eq!(lines.line_column(text, 0), (1, 1));
    assert_eq!(lines.line_column(text, 2), (1, 3));
    assert_eq!(lines.line_column(text, 3), (2, 1));
    // `x` is after two characters of two bytes each, and a space.
    assert_eq!(lines.line_column(text, 8), (2, 4));
    assert_eq!(lines.line_column(text, 10), (3, 1));
    assert_eq!(lines.line_column(text, 11), (4, 1));
    // Past the end is at the end.
    assert_eq!(lines.line_column(text, 99), (4, 5));
  }
}
