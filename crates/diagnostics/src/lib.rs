//! Shared diagnostics for parse, typecheck, and tooling (LSP JSON + human-readable reports).

mod human;
mod lsp;
mod parse_bridge;
mod position;

#[cfg(test)]
mod parse_lsp_snapshots;

pub use human::{emit_human, emit_human_string, render_failure, HumanEmitConfig};

pub use lsp::{
  bundle_to_lsp_diagnostics, bundle_to_lsp_json, diagnostic_to_lsp, LspDiagnostic, LspPosition,
  LspRange, RelatedInformation,
};
pub use parse_bridge::{bundle_from_parse_errors, diagnostic_from_parse_error};
pub use position::{byte_offset_to_line_character_utf16, line_character_utf16_to_byte_offset};

pub use syntax::TextRange;

#[cfg(test)]
mod trim_tests {
  use super::*;
  use text_size::TextSize;

  #[test]
  fn spans_lose_trailing_whitespace_only() {
    let src = "let n: string = \"http://x\"  \n}";
    let at = |s: u32, e: u32| TextRange::new(TextSize::from(s), TextSize::from(e));
    // `string ` (the annotation with the space after it) becomes `string`.
    assert_eq!(&src[trim_span(src, at(7, 14))], "string");
    // A string with `//` in it keeps all of it; the spaces and newline after it go.
    assert_eq!(&src[trim_span(src, at(16, 29))], "\"http://x\"");
  }
}

/// Severity of a diagnostic (maps to LSP `DiagnosticSeverity`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Severity {
  Error = 1,
  Warning = 2,
  Information = 3,
  Hint = 4,
}

impl Severity {
  pub fn lsp_u8(self) -> u8 {
    self as u8
  }
}

/// One compiler diagnostic, rendered like rustc's (see docs/design/diagnostics.md):
///
/// ```text
/// error[type::mismatch]: field `x` of `P` has the wrong type    <- code, message (the title)
///  --> main.ds:1:35
///   |
/// 1 | struct P { x: number } P { x: "a" }
///   |               ------              ^^^ expected `number`, found `string`   <- span, label
///   |               |
///   |               `x` is declared here                         <- labels (secondary)
///   |
///   = note: ...                                                  <- notes
///   = help: ...                                                  <- help
/// ```
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Diagnostic {
  pub code: String,
  pub severity: Severity,
  /// The title: what's wrong, in one line.
  pub message: String,
  pub span: TextRange,
  /// The specific fact at `span` (`expected `number`, found `string``), if any; never
  /// the title again.
  pub label: Option<String>,
  /// Related spans: where an expectation came from (a declaration, an annotation, ...).
  pub labels: Vec<SecondaryLabel>,
  /// Background facts.
  pub notes: Vec<String>,
  /// What to do about it.
  pub help: Vec<String>,
}

/// A secondary span with its own message (shown as related labels / LSP `relatedInformation`).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SecondaryLabel {
  pub span: TextRange,
  pub message: String,
  /// The module whose source `span` is in (`lib::shapes`, `math`), when it isn't the file
  /// the diagnostic is about: looked up in [`SourceFiles`] to show it.
  pub file: Option<String>,
}

/// A source file other than the one being reported on: a module the program uses.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SourceFile {
  /// What to call it in a report: its path, or `std::math` for a standard library module.
  pub path: String,
  pub source: String,
  /// Its `file://` URI, for editors; `None` when it isn't a file on disk (the standard
  /// library's modules).
  pub uri: Option<String>,
}

/// The modules a diagnostic's labels can point into, by module name.
pub type SourceFiles = std::collections::BTreeMap<String, SourceFile>;

impl Diagnostic {
  pub fn error(code: impl Into<String>, message: impl Into<String>, span: TextRange) -> Self {
    Self {
      code: code.into(),
      severity: Severity::Error,
      message: message.into(),
      span,
      label: None,
      labels: Vec::new(),
      notes: Vec::new(),
      help: Vec::new(),
    }
  }

  pub fn warning(code: impl Into<String>, message: impl Into<String>, span: TextRange) -> Self {
    Self {
      code: code.into(),
      severity: Severity::Warning,
      message: message.into(),
      span,
      label: None,
      labels: Vec::new(),
      notes: Vec::new(),
      help: Vec::new(),
    }
  }

  /// The text under the primary span.
  pub fn with_primary_label(mut self, label: impl Into<String>) -> Self {
    self.label = Some(label.into());
    self
  }

  /// A related span and what it shows.
  pub fn with_label(mut self, span: TextRange, message: impl Into<String>) -> Self {
    self.labels.push(SecondaryLabel {
      span,
      message: message.into(),
      file: None,
    });
    self
  }

  /// A related span in another file: `module`'s source (see [`SecondaryLabel::file`]).
  pub fn with_label_in(
    mut self,
    module: impl Into<String>,
    span: TextRange,
    message: impl Into<String>,
  ) -> Self {
    self.labels.push(SecondaryLabel {
      span,
      message: message.into(),
      file: Some(module.into()),
    });
    self
  }

  pub fn with_note(mut self, note: impl Into<String>) -> Self {
    self.notes.push(note.into());
    self
  }

  pub fn with_help(mut self, help: impl Into<String>) -> Self {
    self.help.push(help.into());
    self
  }

  pub fn message(&self) -> &str {
    &self.message
  }

  pub fn span(&self) -> TextRange {
    self.span
  }

  pub fn is_error(&self) -> bool {
    matches!(self.severity, Severity::Error)
  }
}

/// `span` without the whitespace after it in `source`: a syntax node carries what
/// follows it up to the next token, which a diagnostic shouldn't underline. A span that's
/// all whitespace is left as it is.
pub fn trim_span(source: &str, span: TextRange) -> std::ops::Range<usize> {
  let start = usize::from(span.start()).min(source.len());
  let end = usize::from(span.end()).min(source.len());
  let kept = source.get(start..end).unwrap_or("").trim_end();
  if kept.is_empty() {
    start..end
  } else {
    start..start + kept.len()
  }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct DiagnosticBundle {
  pub items: Vec<Diagnostic>,
}

impl DiagnosticBundle {
  pub fn push(&mut self, diagnostic: Diagnostic) {
    self.items.push(diagnostic);
  }

  pub fn extend_bundle(&mut self, other: DiagnosticBundle) {
    self.items.extend(other.items);
  }

  pub fn has_errors(&self) -> bool {
    self.items.iter().any(|d| d.severity == Severity::Error)
  }

  pub fn is_empty(&self) -> bool {
    self.items.is_empty()
  }

  /// Diagnostics with severity `Error` (for tests and simple consumers).
  pub fn errors(&self) -> impl Iterator<Item = &Diagnostic> {
    self.items.iter().filter(|d| d.severity == Severity::Error)
  }
}
