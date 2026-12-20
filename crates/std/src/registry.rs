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
  /// LLVM-only items: modules that need the system a native program runs on.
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

/// Describes an importable stdlib module (e.g. `file`), whose `source` is parsed and
/// linked into the programs that use it.
/// `globals` let a module contribute prelude items; usually empty. `externals` are
/// built-in functions only the module's own source can call (backends implement them by
/// name), such as `file`'s `__io_read`. `backends` are the targets it can be compiled for:
/// JavaScript output runs in the browser (docs/design/targets.md), so a module that needs
/// the system (files, sockets, the environment) is `BackendSet::LLVM`.
#[derive(Debug)]
pub struct ModuleDescriptor {
  pub name: &'static str,
  pub backends: BackendSet,
  pub source: &'static str,
  /// JavaScript's own, for a module that can't be written once for both: `source` uses others
  /// that need a native build. `externals` are then those of either.
  pub js_source: Option<&'static str>,
  pub globals: &'static [GlobalDescriptor],
  pub externals: &'static [ExternalDescriptor],
}

impl ModuleDescriptor {
  pub(crate) fn source_for(&self, backend: Backend) -> &'static str {
    match backend {
      Backend::Js => self.js_source.unwrap_or(self.source),
      Backend::Llvm => self.source,
    }
  }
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

/// The modules a stdlib module's source `use`s, by name, in the order written.
pub(crate) fn module_uses(root: &Root) -> Vec<String> {
  let mut out: Vec<String> = Vec::new();
  for stmt in root.stmts() {
    if let ast::Stmt::Use(u) = stmt {
      if let Some(first) = u.path().and_then(|p| p.segments().first().cloned()) {
        if !out.contains(&first) {
          out.push(first);
        }
      }
    }
  }
  out
}

pub(crate) fn parsed(name: &str, source: &str) -> Result<Root, String> {
  let parse = parse(source);
  if !parse.errors.is_empty() {
    return Err(format!(
      "stdlib module `{}` parse errors: {:?}",
      name, parse.errors
    ));
  }
  Root::cast(parse.syntax())
    .ok_or_else(|| format!("Failed to build AST for stdlib module `{}`", name))
}

/// The stdlib modules `name` uses, directly or through another, each after those it uses
/// (the order they're linked in). A module may use only stdlib modules, and none may use
/// itself through another.
pub(crate) fn module_dependencies(
  name: &str,
  backend: Backend,
  modules: &'static [&'static ModuleDescriptor],
) -> Result<Vec<&'static ModuleDescriptor>, String> {
  fn visit(
    name: &str,
    backend: Backend,
    modules: &'static [&'static ModuleDescriptor],
    path: &mut Vec<String>,
    out: &mut Vec<&'static ModuleDescriptor>,
  ) -> Result<(), String> {
    let descriptor: &'static ModuleDescriptor = modules
      .iter()
      .copied()
      .find(|m| m.name == name)
      .ok_or_else(|| format!("unknown stdlib module: {}", name))?;
    if path.iter().any(|p| p == name) {
      return Err(format!(
        "stdlib modules use each other: {} -> {}",
        path.join(" -> "),
        name
      ));
    }
    path.push(name.to_string());
    for dep in module_uses(&parsed(descriptor.name, descriptor.source_for(backend))?) {
      if !modules.iter().any(|m| m.name == dep) {
        return Err(format!(
          "stdlib module `{}` uses `{}`, which isn't a stdlib module",
          name, dep
        ));
      }
      visit(&dep, backend, modules, path, out)?;
      let dep_descriptor = modules
        .iter()
        .copied()
        .find(|m| m.name == dep)
        .expect("checked above");
      if !out.iter().any(|m| m.name == dep) {
        out.push(dep_descriptor);
      }
    }
    path.pop();
    Ok(())
  }
  let mut out = Vec::new();
  visit(name, backend, modules, &mut Vec::new(), &mut out)?;
  Ok(out)
}

/// Parse + lower the source for a stdlib module, linked with the stdlib modules it uses
/// (from `modules`).
pub(crate) fn build_module_hir(
  descriptor: &ModuleDescriptor,
  backend: Backend,
  modules: &'static [&'static ModuleDescriptor],
) -> Result<hir::Database, String> {
  let name = descriptor.name;
  let ast = parsed(name, descriptor.source_for(backend))?;
  let deps = module_dependencies(name, backend, modules)?;
  // `file` builds `FileError`s and `net` `NetError`s, which programs using them get in
  // their prelude.
  Ok(if deps.is_empty() {
    hir::lower_standard_library(ast, name)
  } else {
    let linked = deps
      .iter()
      .map(|m| {
        Ok(hir::Module {
          name: m.name.to_string(),
          root: parsed(m.name, m.source_for(backend))?,
          imports: hir::Imports::default(),
        })
      })
      .collect::<Result<Vec<_>, String>>()?;
    let (hir, problems) = hir::link_standard_library(ast, name, &hir::Imports::default(), linked);
    if let Some(problem) = problems.first() {
      return Err(format!(
        "stdlib module `{}` can't link what it uses: {:?}",
        name, problem
      ));
    }
    hir
  })
}

/// [`build_module_hir`] + typecheck, mistakes and all. The module may also reach the
/// externals of the modules it uses through them. Shared by every module so per-module
/// files only carry data, not boilerplate.
pub(crate) fn checked_module(
  descriptor: &ModuleDescriptor,
  backend: Backend,
  modules: &'static [&'static ModuleDescriptor],
) -> Result<TyCheck, String> {
  let name = descriptor.name;
  let deps = module_dependencies(name, backend, modules)?;
  let mut tycheck = TyCheck::new(build_module_hir(descriptor, backend, modules)?);
  tycheck.stdlib_modules = Some(crate::is_stdlib_module);
  // The prelude's built-ins every backend has (`print`), then its own and those of the
  // modules it uses.
  let mut externals: Vec<(String, Ty)> = crate::PRELUDE_EXTERNALS
    .iter()
    .filter(|e| e.backends.contains(Backend::Js) && e.backends.contains(Backend::Llvm))
    .map(|e| (e.name.to_string(), (e.signature)()))
    .collect();
  externals.extend(
    std::iter::once(descriptor)
      .chain(deps.iter().copied())
      .flat_map(|m| m.externals.iter())
      .map(|e| (e.name.to_string(), (e.signature)())),
  );
  tycheck.infer_with_modules(None, None, Some(&externals), Some(crate::PRIMITIVE_METHODS));
  Ok(tycheck)
}

/// [`checked_module`], failing if it has mistakes.
pub(crate) fn build_module_tycheck(
  descriptor: &ModuleDescriptor,
  backend: Backend,
  modules: &'static [&'static ModuleDescriptor],
) -> Result<TyCheck, String> {
  let name = descriptor.name;
  let tycheck = checked_module(descriptor, backend, modules)?;
  if tycheck.diagnostics.has_errors() {
    return Err(format!(
      "stdlib module `{}` has type errors: {:?}",
      name,
      tycheck
        .diagnostics
        .items()
        .iter()
        .map(|d| {
          // Its line in the module's source, counted from 1.
          let source = descriptor.source_for(backend);
          let at = usize::from(d.span().start()).min(source.len());
          let line = source[..at].matches('\n').count() + 1;
          format!("line {}: {}", line, d.message())
        })
        .collect::<Vec<_>>()
    ));
  }
  Ok(tycheck)
}
