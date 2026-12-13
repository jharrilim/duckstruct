//! Registry data model for the duckstruct standard library.
//!
//! The stdlib is described as a set of `ModuleDescriptor`s plus a prelude (globals
//! and external/builtin functions). The `register_stdlib!` macro in `lib.rs` turns
//! a declarative listing into the static slices consumed by the compiler.

use ast::Root;
use parser::parse;
use tycheck::typed_hir::{Ty, TypedExpr};
use tycheck::TyCheck;

/// Backend selector for which prelude items to surface.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Backend {
  Js,
  Llvm,
}

/// Set of backends a prelude item participates in. Constructed via the `JS` / `LLVM` /
/// `ALL` constants from the `register_stdlib!` macro DSL.
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub struct BackendSet {
  pub js: bool,
  pub llvm: bool,
}

impl BackendSet {
  /// No backend; useful as a default placeholder.
  #[allow(dead_code)]
  pub const NONE: Self = Self {
    js: false,
    llvm: false,
  };
  pub const ALL: Self = Self {
    js: true,
    llvm: true,
  };
  /// JS-only items; reserved for future descriptors.
  #[allow(dead_code)]
  pub const JS: Self = Self {
    js: true,
    llvm: false,
  };
  /// LLVM-only items; reserved for future descriptors.
  #[allow(dead_code)]
  pub const LLVM: Self = Self {
    js: false,
    llvm: true,
  };

  pub const fn contains(self, b: Backend) -> bool {
    match b {
      Backend::Js => self.js,
      Backend::Llvm => self.llvm,
    }
  }
}

/// Describes an importable stdlib module (e.g. `file`). The `source` is parsed and
/// type-checked on demand to produce the `TyCheck` that the compiler links against.
/// `globals` let a module contribute prelude items; usually empty. `externals` are
/// built-in functions only the module's own source can call (backends implement them by
/// name), such as `file`'s `__io_read`.
#[derive(Debug)]
pub struct ModuleDescriptor {
  pub name: &'static str,
  pub source: &'static str,
  pub globals: &'static [GlobalDescriptor],
  pub externals: &'static [ExternalDescriptor],
}

/// A top-level constant injected into the prelude (no `use` required). There are none
/// at the moment: constants like `pi` are in modules (`math`).
/// `factory` builds the `TypedExpr` lazily so non-`const` constructors (like
/// `f64::consts::PI`) are still expressible.
#[derive(Debug)]
pub struct GlobalDescriptor {
  pub name: &'static str,
  pub backends: BackendSet,
  pub factory: fn() -> TypedExpr,
}

/// A top-level external (builtin) function, e.g. `print`. Bodies are provided by
/// the codegen backend. The typechecker uses [`ExternalDescriptor::signature`];
/// [`globals::external_functions_for_backend`] derives arity for LLVM declarations from it.
#[derive(Copy, Clone)]
pub struct ExternalDescriptor {
  pub name: &'static str,
  pub backends: BackendSet,
  /// Must return [`Ty::Function`]. Invoked when assembling the prelude for a backend.
  pub signature: fn() -> Ty,
}

impl std::fmt::Debug for ExternalDescriptor {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    f.debug_struct("ExternalDescriptor")
      .field("name", &self.name)
      .field("backends", &self.backends)
      .finish_non_exhaustive()
  }
}

/// Parse + lower + typecheck the source for a stdlib module. Shared by every
/// module so per-module files only carry data, not boilerplate.
pub(crate) fn build_module_tycheck(
  name: &str,
  source: &str,
  externals: &[ExternalDescriptor],
) -> Result<TyCheck, String> {
  let parse = parse(source);
  if !parse.errors.is_empty() {
    return Err(format!(
      "stdlib module `{}` parse errors: {:?}",
      name, parse.errors
    ));
  }
  let ast = Root::cast(parse.syntax())
    .ok_or_else(|| format!("Failed to build AST for stdlib module `{}`", name))?;
  // The `file` module builds `FileError`s, which programs using it get in their prelude.
  let hir = if name == "file" {
    hir::lower_with_file_prelude(ast)
  } else {
    hir::lower(ast)
  };
  let mut tycheck = TyCheck::new(hir);
  let externals: Vec<(String, Ty)> = externals
    .iter()
    .map(|e| (e.name.to_string(), (e.signature)()))
    .collect();
  tycheck.infer_with_modules(None, None, Some(&externals), Some(crate::PRIMITIVE_METHODS));
  if tycheck.diagnostics.has_errors() {
    return Err(format!(
      "stdlib module `{}` has type errors: {:?}",
      name,
      tycheck
        .diagnostics
        .items()
        .iter()
        .map(|d| d.message().to_string())
        .collect::<Vec<_>>()
    ));
  }
  Ok(tycheck)
}
