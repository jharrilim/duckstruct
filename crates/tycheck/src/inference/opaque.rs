//! `opaque struct`s: a standard library module's types whose insides are its own business
//! (a `net::Connection` holds a handle into the runtime's table of open sockets). Outside
//! the module's code, one can't be built and its fields can't be read, so a program can't
//! make one up or depend on what's in it. Everything else works as for any struct: it can
//! be passed around, compared, tested with `is`, and named in annotations.

use diagnostics::Diagnostic;

use super::*;

impl TyCheck {
  /// The module that declares the struct `name`, when that's an opaque struct and the
  /// code being checked isn't that module's.
  pub(super) fn opaque_elsewhere(&self, name: &str) -> Option<String> {
    if !self.opaque_structs.contains(name) {
      return None;
    }
    // A struct of the checked file itself (a module checked on its own) is unqualified.
    let (owner, _) = name.rsplit_once('/')?;
    let here = self.code_module.as_deref().map(|m| m.replace("::", "/"));
    (here.as_deref() != Some(owner)).then(|| owner.replace('/', "::"))
  }

  /// Reports building (`building`) or reading the fields of the opaque struct `name` at
  /// `span`, outside `module`.
  pub(super) fn push_opaque(&mut self, name: &str, module: &str, span: TextRange, building: bool) {
    let own = name.rsplit('/').next().unwrap_or(name);
    let (message, help) = if building {
      (
        format!("a `{}` can't be made here", own),
        format!(
          "only the `{}` module makes one: get it from the module's functions",
          module
        ),
      )
    } else {
      (
        format!("a `{}`'s fields can't be read here", own),
        format!(
          "only the `{}` module reads them: use its functions and methods instead",
          module
        ),
      )
    };
    self.diagnostics.push(
      Diagnostic::error("type::opaque", message, span)
        .with_primary_label(format!("`{}` is opaque", own))
        .with_help(help),
    );
  }

  /// Reports each `opaque` written outside the standard library.
  pub(super) fn report_misplaced_opaques(&mut self) {
    for span in self.hir_db.misplaced_opaques().to_vec() {
      self.diagnostics.push(
        Diagnostic::error(
          "type::opaque_outside_std",
          "`opaque` is only for the standard library".to_string(),
          span,
        )
        .with_primary_label("not allowed in a program or its modules".to_string())
        .with_help(
          "remove `opaque`: a struct of your own can be built and read anywhere".to_string(),
        ),
      );
    }
  }
}
