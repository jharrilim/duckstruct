use std::io::Write;

use annotate_snippets::{Annotation, AnnotationKind, Group, Level, Renderer, Snippet};

use crate::{Diagnostic, DiagnosticBundle, Severity, SourceFiles};

#[derive(Clone)]
pub struct HumanEmitConfig {
  /// When false, disable ANSI colors (also respect `NO_COLOR` in [`HumanEmitConfig::from_env`]).
  pub colors: bool,
  /// Label shown in the margin (file path or `"<stdin>"`).
  pub file_label: String,
  /// Whether to end with the "could not compile" summary line (not in the REPL, where
  /// nothing is being compiled as a whole).
  pub summary: bool,
  /// Other files labels can point into: the modules the program uses.
  pub files: SourceFiles,
}

impl HumanEmitConfig {
  pub fn from_env(file_label: impl Into<String>) -> Self {
    Self {
      colors: std::env::var_os("NO_COLOR").is_none(),
      file_label: file_label.into(),
      summary: true,
      files: SourceFiles::new(),
    }
  }

  /// With the modules labels can point into.
  pub fn with_files(mut self, files: SourceFiles) -> Self {
    self.files = files;
    self
  }

  /// Leave out the summary line.
  pub fn without_summary(mut self) -> Self {
    self.summary = false;
    self
  }
}

impl Default for HumanEmitConfig {
  fn default() -> Self {
    Self::from_env("<source>")
  }
}

fn level(sev: Severity) -> Level<'static> {
  match sev {
    Severity::Error => Level::ERROR,
    Severity::Warning => Level::WARNING,
    Severity::Information => Level::INFO,
    Severity::Hint => Level::HELP,
  }
}

/// One diagnostic as an annotate-snippets report: the title with its code, the source with
/// the primary and secondary labels, then each other file's labels against its own source
/// (in the order they first appear), then notes and help.
fn report<'a>(
  source: &'a str,
  file: &'a str,
  files: &'a SourceFiles,
  d: &'a Diagnostic,
) -> Group<'a> {
  let mut primary = AnnotationKind::Primary.span(crate::trim_span(source, d.span));
  if let Some(label) = &d.label {
    primary = primary.label(label.as_str());
  }
  let mut snippet = Snippet::source(source)
    .path(file)
    .fold(true)
    .annotation(primary);
  // Labels in other files, grouped by file; one in a file there's no source for is
  // still said, as a note.
  let mut elsewhere: Vec<(&crate::SourceFile, Vec<Annotation<'a>>)> = Vec::new();
  let mut unshown: Vec<String> = Vec::new();
  for l in &d.labels {
    match l.file.as_deref() {
      None => {
        snippet = snippet.annotation(
          AnnotationKind::Context
            .span(crate::trim_span(source, l.span))
            .label(l.message.as_str()),
        );
      }
      Some(module) => match files.get(module) {
        Some(other) => {
          let annotation = AnnotationKind::Context
            .span(crate::trim_span(&other.source, l.span))
            .label(l.message.as_str());
          match elsewhere.iter_mut().find(|(f, _)| std::ptr::eq(*f, other)) {
            Some((_, annotations)) => annotations.push(annotation),
            None => elsewhere.push((other, vec![annotation])),
          }
        }
        None => unshown.push(format!("{} (in `{}`)", l.message, module)),
      },
    }
  }
  let mut title = level(d.severity).primary_title(d.message.as_str());
  if !d.code.is_empty() {
    title = title.id(d.code.as_str());
  }
  title
    .element(snippet)
    .elements(elsewhere.into_iter().map(|(other, annotations)| {
      Snippet::source(other.source.as_str())
        .path(other.path.as_str())
        .fold(true)
        .annotations(annotations)
    }))
    .elements(unshown.into_iter().map(|n| Level::NOTE.message(n)))
    .elements(d.notes.iter().map(|n| Level::NOTE.message(n.as_str())))
    .elements(d.help.iter().map(|h| Level::HELP.message(h.as_str())))
}

/// The line after all diagnostics: how many errors and warnings, like rustc's
/// "could not compile" line.
fn summary(bundle: &DiagnosticBundle, file: &str) -> Option<(Level<'static>, String)> {
  let count = |sev: Severity| bundle.items.iter().filter(|d| d.severity == sev).count();
  let plural = |n: usize, word: &str| format!("{} {}{}", n, word, if n == 1 { "" } else { "s" });
  let (errors, warnings) = (count(Severity::Error), count(Severity::Warning));
  if errors > 0 {
    let mut line = format!(
      "could not compile `{}` due to {}",
      file,
      plural(errors, "error")
    );
    if warnings > 0 {
      line.push_str(&format!("; {} emitted", plural(warnings, "warning")));
    }
    Some((Level::ERROR, line))
  } else if warnings > 0 {
    Some((
      Level::WARNING,
      format!("`{}` generated {}", file, plural(warnings, "warning")),
    ))
  } else {
    None
  }
}

/// Emit all diagnostics to `writer` in rustc's style, in source order, then a summary line.
pub fn emit_human(
  source: &str,
  bundle: &DiagnosticBundle,
  writer: &mut dyn Write,
  config: &HumanEmitConfig,
) -> std::io::Result<()> {
  let renderer = if config.colors {
    Renderer::styled()
  } else {
    Renderer::plain()
  };
  let file = config.file_label.as_str();
  let mut items: Vec<&Diagnostic> = bundle.items.iter().collect();
  items.sort_by_key(|d| d.span.start());
  for d in items {
    writeln!(
      writer,
      "{}\n",
      renderer.render(&[report(source, file, &config.files, d)])
    )?;
  }
  if let Some((level, line)) = summary(bundle, file).filter(|_| config.summary) {
    writeln!(
      writer,
      "{}",
      renderer.render(&[Group::with_title(level.primary_title(line))])
    )?;
  }
  Ok(())
}

/// A compile failure, ready to print: rendered diagnostics as they are (they end with
/// their summary line), any other message (a missing linker, an unreadable file) as an
/// `error:` line.
pub fn render_failure(failure: &str, colors: bool) -> String {
  if failure.contains("could not compile `") {
    return failure.to_string();
  }
  let renderer = if colors {
    Renderer::styled()
  } else {
    Renderer::plain()
  };
  renderer.render(&[Group::with_title(Level::ERROR.primary_title(failure))])
}

/// [`emit_human`] into a string.
pub fn emit_human_string(
  source: &str,
  bundle: &DiagnosticBundle,
  config: &HumanEmitConfig,
) -> String {
  let mut buf = Vec::new();
  if emit_human(source, bundle, &mut buf, config).is_ok() {
    String::from_utf8_lossy(&buf).into_owned()
  } else {
    String::new()
  }
}

#[cfg(test)]
mod tests {
  use super::*;
  use crate::{Diagnostic, TextRange};
  use text_size::TextSize;

  #[test]
  fn human_output_snapshot() {
    let source = "let x = 1;\nlet y = x();\n";
    let span = TextRange::new(TextSize::from(22), TextSize::from(23));
    let bundle = DiagnosticBundle {
      items: vec![Diagnostic::error(
        "type::cannot_call",
        "cannot call this expression",
        span,
      )],
    };
    let cfg = HumanEmitConfig {
      colors: false,
      file_label: "test.ds".into(),
      summary: true,
      files: Default::default(),
    };
    let out = emit_human_string(source, &bundle, &cfg);
    insta::assert_snapshot!(out);
  }

  #[test]
  fn every_part_of_a_diagnostic() {
    // A title with its code, the primary label, a secondary label at a declaration, a
    // note and help; then a warning; then the summary line counting both.
    let source = "struct P { x: number }\nP { x: \"a\" }\n";
    let at = |s: u32, e: u32| TextRange::new(TextSize::from(s), TextSize::from(e));
    let bundle = DiagnosticBundle {
      items: vec![
        Diagnostic::error(
          "type::mismatch",
          "field `x` of `P` has the wrong type",
          at(34, 37),
        )
        .with_primary_label("expected `number`, found `string`")
        .with_label(at(11, 20), "`x` is declared here")
        .with_note("struct fields keep the type they're declared with")
        .with_help("give `x` a number, like `x: 1`"),
        Diagnostic::warning(
          "type::unreachable_case",
          "this case never matches",
          at(23, 28),
        ),
      ],
    };
    let cfg = HumanEmitConfig {
      colors: false,
      file_label: "main.ds".into(),
      summary: true,
      files: Default::default(),
    };
    insta::assert_snapshot!(emit_human_string(source, &bundle, &cfg));
  }

  /// A program and the module it uses, for labels that point into the module.
  fn shapes() -> (&'static str, crate::SourceFiles) {
    let program = "use root::lib::shapes::{ ring }\nprint(ring(\"a\", 2))\n";
    let module = "f square(x) = x * x\npub f ring(outer, inner) = square(outer) - square(inner)\n";
    let mut files = crate::SourceFiles::new();
    files.insert(
      "lib::shapes".to_string(),
      crate::SourceFile {
        path: "lib/shapes.ds".to_string(),
        source: module.to_string(),
        uri: Some("file:///project/lib/shapes.ds".to_string()),
      },
    );
    (program, files)
  }

  fn at(s: u32, e: u32) -> TextRange {
    TextRange::new(TextSize::from(s), TextSize::from(e))
  }

  #[test]
  fn labels_in_another_file_show_its_source() {
    // The error is at the call; its labels point into the module the call reached, and
    // one more into the program itself.
    let (program, files) = shapes();
    let bundle = DiagnosticBundle {
      items: vec![Diagnostic::error(
        "type::mismatch",
        "`ring` can't take a string as `outer`",
        at(43, 46),
      )
      .with_primary_label("this is a `string`")
      .with_label(at(25, 29), "`ring` is imported here")
      .with_label_in("lib::shapes", at(14, 19), "`*` needs numbers")
      .with_label_in(
        "lib::shapes",
        at(47, 60),
        "`outer` is passed to `square` here",
      )],
    };
    let cfg = HumanEmitConfig {
      colors: false,
      file_label: "src/main.ds".into(),
      summary: false,
      files,
    };
    insta::assert_snapshot!(emit_human_string(program, &bundle, &cfg));
  }

  #[test]
  fn a_label_in_a_file_without_its_source_is_a_note() {
    let (program, _) = shapes();
    let bundle = DiagnosticBundle {
      items: vec![
        Diagnostic::error("type::mismatch", "`ring` can't take a string", at(43, 46))
          .with_label_in("lib::shapes", at(14, 19), "`*` needs numbers"),
      ],
    };
    let cfg = HumanEmitConfig {
      colors: false,
      file_label: "src/main.ds".into(),
      summary: false,
      files: Default::default(),
    };
    let out = emit_human_string(program, &bundle, &cfg);
    assert!(
      out.contains("note: `*` needs numbers (in `lib::shapes`)"),
      "{out}"
    );
  }

  #[test]
  fn editors_get_labels_in_other_files_at_their_uri() {
    let (program, mut files) = shapes();
    let d = Diagnostic::error("type::mismatch", "`ring` can't take a string", at(43, 46))
      .with_label(at(25, 29), "`ring` is imported here")
      .with_label_in("lib::shapes", at(14, 19), "`*` needs numbers")
      .with_label_in("math", at(0, 3), "from the standard library");
    files.insert(
      "math".to_string(),
      crate::SourceFile {
        path: "std::math".to_string(),
        source: "pub let pi = 3.141592653589793\n".to_string(),
        uri: None,
      },
    );
    let lsp = crate::diagnostic_to_lsp(program, "file:///project/src/main.ds", &files, &d);
    let related = lsp.related_information.expect("related information");
    let at_uri: Vec<(&str, u32, u32, &str)> = related
      .iter()
      .map(|r| {
        (
          r.location.uri.as_str(),
          r.location.range.start.line,
          r.location.range.start.character,
          r.message.as_str(),
        )
      })
      .collect();
    assert_eq!(
      at_uri,
      vec![
        (
          "file:///project/src/main.ds",
          0,
          25,
          "`ring` is imported here"
        ),
        ("file:///project/lib/shapes.ds", 0, 14, "`*` needs numbers"),
      ]
    );
    // The standard library's modules aren't files an editor can open: said in the message.
    assert!(
      lsp
        .message
        .ends_with("note: from the standard library (in `math`)"),
      "{}",
      lsp.message
    );
  }

  #[test]
  fn other_failures_are_error_lines() {
    assert_eq!(
      render_failure("No linker found", false),
      "error: No linker found"
    );
  }
}
