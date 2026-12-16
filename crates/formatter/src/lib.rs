//! Formats Duckstruct source, for `ds fmt`.
//!
//! [`format`] prints from the concrete syntax tree, which keeps the comments, in three
//! steps: [`comments`] finds the token each comment belongs to, [`print`] builds a layout
//! from the tree, and [`doc`] fits that layout to the width. Then [`verify`] checks that
//! the result is still the same program, so a mistake here can't change what code does.

mod comments;
mod doc;
mod print;
mod verify;

use std::fmt;

use parser::ParseError;

/// How code is laid out: the `[fmt]` section of `duckstruct.toml`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Options {
  /// The columns lines should fit in. Strings and comments may be longer.
  pub width: usize,
  /// Whether statements end with `;`. If not, only the ones that need it do.
  pub semicolons: bool,
}

impl Default for Options {
  fn default() -> Self {
    Self {
      width: 100,
      semicolons: false,
    }
  }
}

#[derive(Debug)]
pub enum FormatError {
  /// The source has syntax errors, so there's no telling how to lay it out.
  Syntax(Vec<ParseError>),
  /// The formatted code isn't the same program: a bug in the formatter. Says what changed.
  Changed(String),
}

impl fmt::Display for FormatError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Syntax(errors) => write!(f, "the code has {} syntax error(s)", errors.len()),
      Self::Changed(what) => write!(
        f,
        "a bug in the formatter would have changed the program ({what})"
      ),
    }
  }
}

impl std::error::Error for FormatError {}

/// How many times a result is formatted again, at most, for it to settle.
const MAX_PASSES: usize = 5;

/// `source`, formatted. Formatting the result again gives the same text.
pub fn format(source: &str, options: &Options) -> Result<String, FormatError> {
  let mut formatted = format_once(source, options)?;
  // A comment in the middle of an expression moves to the end of its line, and what it was
  // in the middle of may then fit on fewer lines.
  for _ in 1..MAX_PASSES {
    let again = format_once(&formatted, options)?;
    if again == formatted {
      break;
    }
    formatted = again;
  }
  Ok(formatted)
}

fn format_once(source: &str, options: &Options) -> Result<String, FormatError> {
  let parsed = parser::parse(source);
  if !parsed.errors.is_empty() {
    return Err(FormatError::Syntax(parsed.errors));
  }
  let before = parsed.syntax();
  let formatted = doc::render(&print::file(&before, options), options.width);

  let after = parser::parse(&formatted);
  if !after.errors.is_empty() {
    return Err(FormatError::Changed("it has syntax errors".to_string()));
  }
  verify::same_program(&before, &after.syntax()).map_err(FormatError::Changed)?;
  Ok(formatted)
}

#[cfg(test)]
mod tests {
  use super::*;

  #[track_caller]
  fn check_with(options: &Options, source: &str, expected: &str) {
    let formatted = format(source, options).unwrap_or_else(|e| panic!("{e}"));
    assert_eq!(formatted, expected);
    let again = format(&formatted, options).unwrap_or_else(|e| panic!("{e}"));
    assert_eq!(again, formatted, "formatting twice");
  }

  #[track_caller]
  fn check(source: &str, expected: &str) {
    check_with(&Options::default(), source, expected);
  }

  #[track_caller]
  fn check_semicolons(source: &str, expected: &str) {
    let options = Options {
      semicolons: true,
      ..Options::default()
    };
    check_with(&options, source, expected);
  }

  #[test]
  fn empty_files() {
    check("", "");
    check("\n\n  \n", "");
    check("\n\n// only\n\n\n", "// only\n");
  }

  #[test]
  fn statements_go_on_their_own_lines() {
    check(
      "  let a = 1; let b = 2; print(a)",
      "let a = 1\nlet b = 2\nprint(a)\n",
    );
  }

  #[test]
  fn at_most_one_empty_line_is_kept() {
    check("\n\na\n\n\n\nb\nc\n\n\n", "a\n\nb\nc\n");
    check("a\n\n\n// b\n\n\n\n// c\nd", "a\n\n// b\n\n// c\nd\n");
  }

  #[test]
  fn semicolons_are_dropped_unless_needed() {
    check(
      "use a::{ b };\nlet c = 1;\nc;",
      "use a::{ b }\nlet c = 1\nc\n",
    );
    check("use a::{ b };;\nc", "use a::{ b }\nc\n");
    check("a;\n-b;\n(c);\n[d];", "a;\n-b\n(c)\n[d]\n");
    check("f g() = a;\n-b", "f g() = a;\n-b\n");
    // Nothing for the `-` to carry on from.
    check("f g() { a };\n-b", "f g() { a }\n-b\n");
  }

  #[test]
  fn semicolons_are_added_when_asked_for() {
    check_semicolons(
      "use a::{ b }\nlet c = { d: 1 }\nprint(c)\nif c { d }\nf g() = 1\nstruct P { x: number }",
      "use a::{ b };\nlet c = { d: 1 };\nprint(c);\nif c { d }\nf g() = 1\nstruct P { x: number }\n",
    );
    check_semicolons("f g() = a\nb", "f g() = a\nb;\n");
    check_semicolons("if a { b };\n-c", "if a { b };\n-c;\n");
  }

  #[test]
  fn comments_stay_with_their_statements() {
    check(
      "// top\n\nlet a = 1; // one\n// about b\nlet b = 2 /* two */; // three\n\n// end",
      "// top\n\nlet a = 1 // one\n// about b\nlet b = 2 /* two */ // three\n\n// end\n",
    );
    check("a; /* b */ c", "a\n/* b */ c\n");
    check("a // b\n;\nc", "a // b\nc\n");
    check(
      "/* a */ // b\nf g() {\n  c // d\n}",
      "/* a */ // b\nf g() {\n  c // d\n}\n",
    );
    check_semicolons("a // b\nc", "a; // b\nc;\n");
  }

  #[test]
  fn windows_line_endings_become_newlines() {
    check(
      "let a = 1 // one\r\nf g() {\r\n  a\r\n}\r\n",
      "let a = 1 // one\nf g() {\n  a\n}\n",
    );
  }

  #[test]
  fn spaces_at_line_ends_go_but_strings_keep_theirs() {
    check("f g() {  \n  a  // b  \n\n}  ", "f g() {\n  a // b\n}\n");
    check("let a = \"x  \n  y\"  ", "let a = \"x  \n  y\"\n");
    check("let a = \"x ${ b }  \n\"", "let a = \"x ${ b }  \n\"\n");
  }

  #[test]
  fn maps_are_laid_out_as_arrays_are() {
    check(
      "let m=[ \"a\":1 ,\"b\" :[:],]\nlet e = [ : ]",
      "let m = [\"a\": 1, \"b\": [:]]\nlet e = [:]\n",
    );
    let long = "a".repeat(90);
    check(
      &format!("let m = [\"{long}\": 1, \"b\": 2, \"a long key\": 3]"),
      &format!("let m = [\n  \"{long}\": 1,\n  \"b\": 2,\n  \"a long key\": 3,\n]\n"),
    );
    check("let e = [ // none\n:]", "let e = [:] // none\n");
  }

  #[test]
  fn syntax_errors_are_given_back() {
    let error = format("let x = ;", &Options::default()).unwrap_err();
    assert!(matches!(error, FormatError::Syntax(errors) if !errors.is_empty()));
  }
}
