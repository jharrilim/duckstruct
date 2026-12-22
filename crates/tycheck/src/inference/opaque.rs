//! `opaque struct`s: a standard library module's types whose insides are its own business
//! (a `net::Connection` holds a handle into the runtime's table of open sockets). Outside
//! the module's code, one can't be built and its fields can't be read, so a program can't
//! make one up or depend on what's in it. Everything else works as for any struct: it can
//! be passed around, compared, tested with `is`, and named in annotations.
//!
//! Its module's own traits, implemented for it there, are its methods: they come with the
//! value wherever it goes, without importing the trait (`conn.read()` with only
//! `connect` imported), as a Rust type's inherent methods do. The same goes for every
//! type a standard library module declares (`http`'s `req.header(...)`).

use diagnostics::Diagnostic;

use super::*;

/// The prelude's pointer type (docs/design/ffi.md).
const PRELUDE_POINTER: &str = "Ptr";

impl TyCheck {
  /// The module that declares the struct `name`, when that's an opaque struct and the
  /// code being checked isn't that module's.
  pub(super) fn opaque_elsewhere(&self, name: &str) -> Option<String> {
    if !self.is_opaque(name) {
      return None;
    }
    // The prelude's own (`Ptr`, which only C gives): the prelude's code alone makes one.
    if name == PRELUDE_POINTER {
      return (!self.prelude_code).then(|| "prelude".to_string());
    }
    // A struct of the checked file itself (a module checked on its own) is unqualified.
    let (owner, _) = name.rsplit_once('/')?;
    let here = self.code_module.as_deref().map(|m| m.replace("::", "/"));
    (here.as_deref() != Some(owner)).then(|| owner.replace('/', "::"))
  }

  /// Whether `trait_name`'s methods come with the type `for_type`: the trait of the module
  /// that declares the type, implemented for it, when the type is opaque or the module is
  /// the standard library's.
  pub(super) fn comes_with_type(&self, trait_name: &str, for_type: &str) -> bool {
    let module = |name: &str| name.rsplit_once('/').map(|(m, _)| m.to_string());
    let Some(owner) = module(for_type) else {
      return false;
    };
    let standard = self
      .stdlib_modules
      .is_some_and(|is_std| is_std(&owner.replace('/', "::")));
    (self.is_opaque(for_type) || standard) && module(trait_name).as_ref() == Some(&owner)
  }

  /// Reports building (`building`) or reading the fields of the opaque struct `name` at
  /// `span`, outside `module`.
  pub(super) fn push_opaque(&mut self, name: &str, module: &str, span: TextRange, building: bool) {
    let own = name.rsplit('/').next().unwrap_or(name);
    if name == PRELUDE_POINTER {
      let message = if building {
        "a `Ptr` can't be made here"
      } else {
        "a `Ptr`'s address can't be read here"
      };
      self.diagnostics.push(
        Diagnostic::error("type::opaque", message.to_string(), span)
          .with_primary_label("`Ptr` is opaque".to_string())
          .with_help(
            "only C gives a `Ptr`: read through one with `text` or `bytes` in `unsafe { ... }`"
              .to_string(),
          ),
      );
      return;
    }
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
}
