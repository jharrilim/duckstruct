use parser::ParseError;

use crate::{Diagnostic, Severity};

/// Build a [`Diagnostic`] from a parser [`ParseError`] (primary span is `err.range`).
pub fn diagnostic_from_parse_error(err: &ParseError) -> Diagnostic {
  Diagnostic {
    code: err.code().to_string(),
    severity: Severity::Error,
    message: err.message_body(),
    span: err.range,
    label: Some(err.label()),
    labels: Vec::new(),
    notes: Vec::new(),
    help: err.help().into_iter().collect(),
  }
}

/// Convert parse errors to a bundle: the first on each line. The parser recovers by
/// skipping ahead, and what it reports after that on the same line is usually the same
/// mistake seen again.
pub fn bundle_from_parse_errors(errors: &[ParseError]) -> crate::DiagnosticBundle {
  let mut b = crate::DiagnosticBundle::default();
  let mut lines = std::collections::HashSet::new();
  for e in errors {
    if lines.insert(e.line) {
      b.push(diagnostic_from_parse_error(e));
    }
  }
  b
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn bundle_from_parse_smoke() {
    let parsed = parser::parse("let x =");
    assert!(!parsed.errors.is_empty());
    let b = bundle_from_parse_errors(&parsed.errors);
    assert!(!b.items.is_empty() && b.items.len() <= parsed.errors.len());
    assert!(!b.items[0].message.is_empty());
    assert_eq!(b.items[0].code, "parse::expected");
  }

  #[test]
  fn bundle_to_lsp_json_from_incomplete_let() {
    let src = "let x =\n";
    let parsed = parser::parse(src);
    assert!(!parsed.errors.is_empty());
    let b = bundle_from_parse_errors(&parsed.errors);
    let j = crate::bundle_to_lsp_json(src, "file:///tmp/x.ds", &Default::default(), &b);
    assert!(j.starts_with('['), "{}", j);
  }
}
