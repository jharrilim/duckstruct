use diagnostics::{emit_human_string, Diagnostic, DiagnosticBundle, HumanEmitConfig, TextRange};

/// Type checker diagnostics (shared model with CLI / LSP).
#[derive(Debug, Default)]
pub struct Diagnostics {
  pub bundle: DiagnosticBundle,
  /// While above 0, warnings aren't recorded: a function's body being checked again at a
  /// call, with that call's argument types, would warn about what's true of that call (a
  /// case it doesn't reach) rather than of the code.
  pub quiet_warnings: usize,
}

impl Diagnostics {
  pub fn has_errors(&self) -> bool {
    self.bundle.has_errors()
  }

  /// Stable error code + message + primary span.
  pub fn push_error(&mut self, code: &str, message: String, span: TextRange) {
    self.add(Diagnostic::error(code, message, span));
  }

  pub fn push_warning(&mut self, code: &str, message: String, span: TextRange) {
    self.add(Diagnostic::warning(code, message, span));
  }

  /// An error whose primary label says the specific fact at `span`.
  pub fn push_labeled(&mut self, code: &str, title: String, span: TextRange, label: String) {
    self.add(Diagnostic::error(code, title, span).with_primary_label(label));
  }

  /// Records `diagnostic`, unless one with the same code at the same spot is already
  /// there: a function's body is checked again at each call, and the same mistake in it
  /// is one error.
  fn add(&mut self, diagnostic: Diagnostic) {
    if self.quiet_warnings > 0 && diagnostic.severity == diagnostics::Severity::Warning {
      return;
    }
    let seen = self
      .bundle
      .items
      .iter()
      .any(|d| d.code == diagnostic.code && d.span == diagnostic.span);
    if !seen {
      self.bundle.push(diagnostic);
    }
  }

  pub fn push(&mut self, diagnostic: Diagnostic) {
    self.add(diagnostic);
  }

  /// All diagnostics with severity [`diagnostics::Severity::Error`].
  pub fn errors(&self) -> impl Iterator<Item = &Diagnostic> {
    self.bundle.errors()
  }

  pub fn items(&self) -> &[Diagnostic] {
    &self.bundle.items
  }

  pub fn print_errors(&self) {
    for d in &self.bundle.items {
      println!("{}", d.message);
    }
  }

  /// Print errors with rustc-style source snippets when `source` is non-empty.
  pub fn print_errors_with_source(&self, source: &str, file_label: &str) {
    if source.is_empty() {
      self.print_errors();
      return;
    }
    let cfg = HumanEmitConfig {
      colors: std::env::var_os("NO_COLOR").is_none(),
      file_label: file_label.to_string(),
      // Only the REPL prints this way: no summary line.
      summary: false,
      files: Default::default(),
    };
    let out = emit_human_string(source, &self.bundle, &cfg);
    eprint!("{}", out);
  }
}
