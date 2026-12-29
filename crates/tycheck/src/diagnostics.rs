use std::rc::Rc;

use diagnostics::{
  emit_human_string, Diagnostic, DiagnosticBundle, HumanEmitConfig, SecondaryLabel, Severity,
  TextRange,
};

/// Type checker diagnostics (shared model with CLI / LSP).
#[derive(Debug, Default)]
pub struct Diagnostics {
  pub bundle: DiagnosticBundle,
  /// While above 0, warnings aren't recorded: a function's body being checked again at a
  /// call, with that call's argument types, would warn about what's true of that call (a
  /// case it doesn't reach) rather than of the code.
  pub quiet_warnings: usize,
  /// While checking a linked module's code (see docs/design/modules.md): the module, and
  /// the call in the program's own code that led there, if one did. A mistake found there
  /// is reported at that call, pointing into the module; without a call, or as a warning,
  /// it's the module's own check's to report, so it isn't recorded here.
  pub context: Option<InModule>,
  /// While checking a prelude method's body for a call: that call. A mistake found there is
  /// one the call made, and the prelude's source isn't the program's to show, so it's
  /// reported at the call.
  pub prelude_call: Option<TextRange>,
  /// The prefixes linked modules' items are qualified with (`lib/shapes/`), taken out of
  /// messages so items are called by their own names.
  pub qualifiers: Vec<String>,
  /// How many errors have been found, those not recorded included: one found before, or in
  /// a module's code no call of the program's led to.
  pub errors_found: usize,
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
    if diagnostic.severity == Severity::Error {
      self.errors_found += 1;
    }
    let mut diagnostic = diagnostic;
    if let Some(call) = self.prelude_call {
      diagnostic.span = call;
      diagnostic.labels.clear();
    }
    if let Some(here) = &self.context {
      match here.call {
        Some(call) if diagnostic.severity == Severity::Error => {
          diagnostic = at_call(diagnostic, here, call)
        }
        _ => return,
      }
    }
    self.unqualify(&mut diagnostic);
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

  /// `text` with linked modules' items named by their own names (`Circle`, not
  /// `lib/shapes/Circle`), and the prelude's that the file's own hide told apart from
  /// those (`prelude::Result`).
  pub fn unqualified(&self, text: &str) -> String {
    let mut text = text.to_string();
    for q in &self.qualifiers {
      if text.contains(q.as_str()) {
        text = text.replace(q.as_str(), "");
      }
    }
    if text.contains(hir::HIDDEN_PRELUDE) {
      text = text.replace(hir::HIDDEN_PRELUDE, "prelude::");
    }
    patterns_by_place(text)
  }

  /// `diagnostic`'s text with linked items called by their own names.
  fn unqualify(&self, diagnostic: &mut Diagnostic) {
    let plain = |text: &mut String| *text = self.unqualified(text);
    plain(&mut diagnostic.message);
    if let Some(l) = &mut diagnostic.label {
      plain(l);
    }
    for l in &mut diagnostic.labels {
      plain(&mut l.message);
    }
    diagnostic.notes.iter_mut().for_each(plain);
    diagnostic.help.iter_mut().for_each(plain);
    if let Some(name) = diagnostic.label.as_deref().and_then(same_name) {
      let note = format!("these are two types called `{name}`, defined in different places");
      diagnostic.notes.push(note);
    }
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

/// Where in a linked module's code the checker is (see [`Diagnostics::context`]).
#[derive(Debug, Clone)]
pub struct InModule {
  pub module: Rc<str>,
  /// The call in the program's own code that led there.
  pub call: Option<TextRange>,
  /// The calls in modules' code on the way.
  pub through: CallPath,
}

/// The calls made in modules' code on the way to somewhere, each with its module: the last
/// one, and the path before it. (Every call checked is added to it and noted, so it's
/// shared rather than copied.)
#[derive(Debug, Clone, Default)]
pub struct CallPath(Option<Rc<(CallPath, Rc<str>, TextRange)>>);

impl CallPath {
  /// This path, and then the call at `span` in `module`.
  pub fn then(&self, module: Rc<str>, span: TextRange) -> CallPath {
    CallPath(Some(Rc::new((self.clone(), module, span))))
  }

  /// The calls, outermost first.
  fn calls(&self) -> Vec<(&str, TextRange)> {
    let mut calls = Vec::new();
    let mut path = self;
    while let Some(last) = &path.0 {
      calls.push((&*last.1, last.2));
      path = &last.0;
    }
    calls.reverse();
    calls
  }
}

/// `diagnostic`, found in a module's code, reported at `call`, the call in the program
/// that led there: the calls on the way and the mistake are shown in the modules' files.
fn at_call(diagnostic: Diagnostic, here: &InModule, call: TextRange) -> Diagnostic {
  let module = &*here.module;
  let mut labels: Vec<SecondaryLabel> = here
    .through
    .calls()
    .into_iter()
    .map(|(m, span)| SecondaryLabel {
      span,
      message: "called on the way".to_string(),
      file: Some(m.to_string()),
    })
    .collect();
  labels.push(SecondaryLabel {
    span: diagnostic.span,
    message: diagnostic
      .label
      .clone()
      .unwrap_or_else(|| diagnostic.message.clone()),
    file: Some(module.to_string()),
  });
  labels.extend(diagnostic.labels.into_iter().map(|l| SecondaryLabel {
    file: l.file.or_else(|| Some(module.to_string())),
    ..l
  }));
  Diagnostic {
    span: call,
    label: Some("in what this call runs".to_string()),
    labels,
    ..diagnostic
  }
}

/// The name in "expected `Point`, found `Point`", if a program can have two types called that: not
/// `number`, nor an array of those.
fn same_name(label: &str) -> Option<&str> {
  let (expected, found) = label.strip_prefix("expected `")?.split_once("`, found `")?;
  let built_in = |word: &str| {
    matches!(word, "number" | "string" | "boolean" | "bytes" | "f" | "_")
      || word.starts_with(|c: char| c.is_ascii_digit())
      || crate::typed_hir::NumTy::from_name(word).is_some()
  };
  let mut words = expected.split(|c: char| !c.is_alphanumeric() && c != '_');
  let has_own = words.any(|w| !w.is_empty() && !built_in(w));
  (has_own && found.strip_suffix('`') == Some(expected)).then_some(expected)
}

/// `text` with parameters that are patterns, which have no name, called by where they are:
/// "`add`'s first parameter".
fn patterns_by_place(mut text: String) -> String {
  let hidden = format!("`{}", ast::ty::HIDDEN_PARAMETER);
  while let Some(at) = text.find(&hidden) {
    let rest = &text[at + hidden.len()..];
    let Some((place, after)) = rest.split_once('`') else {
      break;
    };
    let n = place.parse::<usize>().unwrap_or_default() + 1;
    text = match after.strip_prefix(" parameter") {
      Some(after) => format!("{}{} parameter{}", &text[..at], ordinal(n), after),
      None => format!("{}parameter {}{}", &text[..at], n, after),
    };
  }
  text
}

pub(crate) fn ordinal(n: usize) -> String {
  match n {
    1 => "first".to_string(),
    2 => "second".to_string(),
    3 => "third".to_string(),
    n => format!("{n}th"),
  }
}

#[cfg(test)]
mod tests {
  use super::same_name;

  #[test]
  fn only_a_programs_own_types_can_share_a_name() {
    for own in ["Point", "[Point]", "geo/Point"] {
      let label = format!("expected `{own}`, found `{own}`");
      assert_eq!(same_name(&label), Some(own));
    }
    for built_in in [
      "number",
      "string",
      "i32",
      "[i32]",
      "(f64, boolean)",
      "f(i32): _",
    ] {
      let label = format!("expected `{built_in}`, found `{built_in}`");
      assert_eq!(same_name(&label), None);
    }
    assert_eq!(same_name("expected `Point`, found `Line`"), None);
  }
}
