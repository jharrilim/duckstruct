use serde::Serialize;

use crate::{byte_offset_to_line_character_utf16, DiagnosticBundle, SourceFiles, TextRange};

#[derive(Serialize)]
pub struct LspDiagnostic {
  pub range: LspRange,
  pub message: String,
  pub severity: u8,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub code: Option<String>,
  #[serde(skip_serializing_if = "Option::is_none")]
  pub related_information: Option<Vec<RelatedInformation>>,
}

#[derive(Serialize)]
pub struct LspRange {
  pub start: LspPosition,
  pub end: LspPosition,
}

#[derive(Serialize)]
pub struct LspPosition {
  pub line: u32,
  pub character: u32,
}

#[derive(Serialize)]
pub struct RelatedInformation {
  pub location: RelatedLocation,
  pub message: String,
}

#[derive(Serialize)]
pub struct RelatedLocation {
  pub uri: String,
  pub range: LspRange,
}

fn range_to_lsp(source: &str, span: TextRange) -> LspRange {
  let std::ops::Range { start, end } = crate::trim_span(source, span);
  let (sl, sc) = byte_offset_to_line_character_utf16(source, start);
  let (el, ec) = byte_offset_to_line_character_utf16(source, end);
  LspRange {
    start: LspPosition {
      line: sl,
      character: sc,
    },
    end: LspPosition {
      line: el,
      character: ec,
    },
  }
}

/// Convert diagnostics to LSP JSON structs. `uri` is the file they're about; a label in one
/// of the program's modules (`files`) is related information at that module's URI.
pub fn bundle_to_lsp_diagnostics(
  source: &str,
  uri: &str,
  files: &SourceFiles,
  bundle: &DiagnosticBundle,
) -> Vec<LspDiagnostic> {
  bundle
    .items
    .iter()
    .map(|d| diagnostic_to_lsp(source, uri, files, d))
    .collect()
}

/// The editor shows one message: the title, then the primary label, notes and help on
/// lines of their own. `elsewhere` are labels with no file to point to, said as notes.
fn lsp_message(d: &crate::Diagnostic, elsewhere: &[String]) -> String {
  let mut lines = vec![d.message.clone()];
  lines.extend(d.label.iter().cloned());
  lines.extend(elsewhere.iter().map(|n| format!("note: {}", n)));
  lines.extend(d.notes.iter().map(|n| format!("note: {}", n)));
  lines.extend(d.help.iter().map(|h| format!("help: {}", h)));
  lines.join("\n")
}

pub fn diagnostic_to_lsp(
  source: &str,
  uri: &str,
  files: &SourceFiles,
  d: &crate::Diagnostic,
) -> LspDiagnostic {
  let mut related = Vec::new();
  let mut elsewhere = Vec::new();
  for label in &d.labels {
    let at = match label.file.as_deref() {
      None => Some((uri, source)),
      Some(module) => files
        .get(module)
        .and_then(|f| f.uri.as_deref().map(|u| (u, f.source.as_str()))),
    };
    match at {
      Some((uri, source)) => related.push(RelatedInformation {
        location: RelatedLocation {
          uri: uri.to_string(),
          range: range_to_lsp(source, label.span),
        },
        message: label.message.clone(),
      }),
      None => elsewhere.push(format!(
        "{} (in `{}`)",
        label.message,
        label.file.as_deref().unwrap_or_default()
      )),
    }
  }
  let related_information = (!related.is_empty()).then_some(related);

  LspDiagnostic {
    range: range_to_lsp(source, d.span),
    message: lsp_message(d, &elsewhere),
    severity: d.severity.lsp_u8(),
    code: if d.code.is_empty() {
      None
    } else {
      Some(d.code.clone())
    },
    related_information,
  }
}

/// Serialize bundle as JSON array (for `check --json`).
pub fn bundle_to_lsp_json(
  source: &str,
  uri: &str,
  files: &SourceFiles,
  bundle: &DiagnosticBundle,
) -> String {
  let v = bundle_to_lsp_diagnostics(source, uri, files, bundle);
  serde_json::to_string(&v).unwrap_or_else(|_| "[]".to_string())
}
