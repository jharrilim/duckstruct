//! Module resolution and dependency loading for the Rust-like import system.
//! One file = one module; module name = filename without extension.
//! Standard library modules (e.g. `file`) are resolved from duckstruct_std, not the filesystem.

use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Mutex, PoisonError};

use ast::Root;
use data_structures::FxHashSet;
use diagnostics::{bundle_from_parse_errors, emit_human_string, HumanEmitConfig};
use parser::parse;
use tycheck::TyCheck;

/// Resolve a module name to a file path. When the first segment is `root`, resolve from
/// `project_root`; otherwise resolve relative to the current file's directory.
/// Returns an error if `root::` is used but `project_root` is None.
pub fn resolve_module_path(
  current_file: &Path,
  module_name: &str,
  project_root: Option<&Path>,
) -> Result<PathBuf, String> {
  let parts: Vec<&str> = module_name.split("::").collect();
  let (base, path_parts): (&Path, _) = if parts.first().map(|s| *s == "root").unwrap_or(false) {
    let root = match project_root {
      Some(r) => r,
      None => {
        return Err(
          "`root::` requires a project with a manifest file (duckstruct.toml)".to_string(),
        );
      }
    };
    (root, &parts[1..])
  } else {
    let base = current_file.parent().unwrap_or_else(|| Path::new("."));
    (base, parts.as_slice())
  };

  if path_parts.is_empty() {
    return Err(format!("Invalid module path: {}", module_name));
  }
  if path_parts.len() == 1 {
    Ok(base.join(format!("{}.ds", path_parts[0])))
  } else {
    let mut p = base.to_path_buf();
    for (i, part) in path_parts.iter().enumerate() {
      if i == path_parts.len() - 1 {
        p.push(format!("{}.ds", part));
      } else {
        p.push(part);
      }
    }
    Ok(p)
  }
}

/// The file of the module `module_name` that a `use` in the file at `current_file` names,
/// with the project's dependencies (`graph`): in a dependency, when its first part (or first
/// two, for one in a scope) names one of those of the file's package, else as [`resolve_module_path`] finds it, with `root::`
/// the file's package's folder. A dependency's name means the dependency, even with a file of
/// that name beside the file.
pub fn resolve_use(
  current_file: &Path,
  module_name: &str,
  project_root: Option<&Path>,
  graph: Option<&crate::deps::Graph>,
) -> Result<PathBuf, String> {
  let package = graph.and_then(|g| g.package_of(current_file));
  let parts: Vec<&str> = module_name.split("::").collect();
  if let (Some(graph), Some(package)) = (graph, package) {
    if let Some(dep_root) = graph.dependency(package, parts[0]) {
      return Ok(graph.module_path(dep_root, &parts[1..]));
    }
    if parts.len() > 1 {
      if let Some(dep_root) = graph.dependency(package, &parts[..2].join("::")) {
        return Ok(graph.module_path(dep_root, &parts[2..]));
      }
    }
    // A scope's name means the scope, so what isn't in it isn't looked for in files.
    let scope = graph.scope(package, parts[0]);
    if !scope.is_empty() {
      return Err(format!(
        "`{module_name}` isn't a dependency: `{}` is a scope, with `{}`",
        parts[0],
        scope.join("`, `")
      ));
    }
  }
  resolve_module_path(current_file, module_name, package.or(project_root))
}

/// Where `ast` first writes a path to one of `methods` on a type (`Shape::decode`).
fn method_path(ast: &Root, methods: &[&str]) -> Option<syntax::TextRange> {
  ast.syntax().descendants().find_map(|node| {
    if node.kind() != syntax::SyntaxKind::PathExpression {
      return None;
    }
    let range = node.text_range();
    match ast::expr::Expr::cast(node)? {
      ast::expr::Expr::PathExpr(p) => {
        let segments = p.segments();
        (segments.len() == 2 && methods.contains(&segments[1].as_str())).then_some(range)
      }
      _ => None,
    }
  })
}

/// Collect module names that are used in the given AST.
/// For `use foo::bar` the module is `foo`; for `use subdir::helper::item` the module is `subdir::helper`.
pub fn collect_use_deps(ast: &Root) -> Vec<String> {
  let mut deps = Vec::new();
  // `Shape::decode(text)` and `Shape::from_json(value)` read JSON with the `json` module,
  // and `Shape::encode(shape)` and `Shape::to_json(shape)` write it: they bring it in
  // without a `use`. So does `Duck::from_row(row)` the `sqlite` module, `Duck::to_table(ducks)`
  // the `dataframe` module, and a `re"..."` the `regex` module.
  let decodes = method_path(ast, &["decode", "from_json", "encode", "to_json"]).is_some();
  let reads_rows = method_path(ast, &["from_row"]).is_some();
  let tables = method_path(ast, &["to_table", "from_table"]).is_some();
  // A `re"..."` literal is compiled by the `regex` module.
  let regex_literal = ast
    .syntax()
    .descendants_with_tokens()
    .any(|t| t.kind() == syntax::SyntaxKind::Regex);
  for stmt in ast.stmts() {
    if let ast::Stmt::Use(use_stmt) = stmt {
      if let Some(path) = use_stmt.path() {
        let segments = path.segments();
        if segments.is_empty() {
          continue;
        }
        let mod_key = if segments.len() == 1 {
          segments[0].clone()
        } else {
          segments.join("::")
        };
        if !deps.contains(&mod_key) {
          deps.push(mod_key);
        }
      }
    }
  }
  if decodes && !deps.iter().any(|d| d == "json") {
    deps.push("json".to_string());
  }
  if reads_rows && !deps.iter().any(|d| d == "sqlite") {
    deps.push("sqlite".to_string());
  }
  if tables && !deps.iter().any(|d| d == "dataframe") {
    deps.push("dataframe".to_string());
  }
  if regex_literal && !deps.iter().any(|d| d == "regex") {
    deps.push("regex".to_string());
  }
  deps
}

/// Result of loading a single module: its name, syntax and type-checked state.
pub struct LoadedModule {
  pub name: String,
  /// It checked on its own (includes HIR), when that was asked for ([`load_modules`]): `None`
  /// for a standard library module, which is only checked as part of the program (see
  /// [`duckstruct_std::load_stdlib_module`]).
  pub tycheck: Option<TyCheck>,
  /// Its path and source, for errors in the program that point into it.
  pub file: diagnostics::SourceFile,
  /// Its syntax, for linking it into a program.
  pub syntax: Root,
  /// What the paths its `use`s write name.
  pub imports: hir::Imports,
  /// Its warnings, as they were given when it was loaded (empty without any).
  pub warnings: String,
  /// Whether it's one of the program's own that hasn't been checked on its own: a check of the
  /// program then finds out whether it has to be.
  pub unchecked: bool,
}

/// `program` checked with `modules` (its dependencies, in the order they were loaded)
/// linked into it, for `backend` (`label` is what the program's file is called, and `tests`
/// what becomes of its tests): one program, whose calls into modules are checked
/// through their bodies (see docs/design/modules.md).
pub fn check_linked(
  program: Root,
  label: &str,
  imports: &hir::Imports,
  modules: &[LoadedModule],
  backend: duckstruct_std::Backend,
  tests: hir::Tests,
) -> TyCheck {
  let modules = (imports, modules);
  check_linked_and_tell(program, label, modules, backend, tests, &|_| {})
}

/// [`check_linked`], telling `on_linked` of the program once it's linked with `modules` (which its
/// `use`s name as the first of the two says).
pub(crate) fn check_linked_and_tell(
  program: Root,
  label: &str,
  (imports, modules): (&hir::Imports, &[LoadedModule]),
  backend: duckstruct_std::Backend,
  tests: hir::Tests,
  on_linked: OnLinked,
) -> TyCheck {
  let mut native_only = native_only_uses(&program, modules, backend);
  native_only.extend(foreign_in_javascript(&program, modules, backend));
  native_only.extend(js_in_native(&program, modules, backend));
  native_only.extend(export_clashes(&program, modules));
  let for_js = backend == duckstruct_std::Backend::Js;
  let in_tests: Vec<_> = program
    .stmts()
    .filter_map(|stmt| match stmt {
      ast::Stmt::Test(test) | ast::Stmt::Bench(test) => Some(test.span()),
      _ => None,
    })
    .collect();
  let own = modules.iter().filter(|m| m.unchecked);
  let own = own.map(|m| m.name.clone()).collect();
  let program = Linked {
    program,
    imports,
    tests,
    on_linked,
  };
  let mut tycheck = check_linked_module(program, label, modules, backend, for_js, own);
  // What's known of a test's values is the point of it, rather than a mistake. (Of a benchmark's
  // it's `bench::known`.)
  tycheck.diagnostics.bundle.items.retain(|d| {
    d.code != "type::unreachable_case" || !in_tests.iter().any(|t| t.contains_range(d.span))
  });
  for d in native_only {
    tycheck.diagnostics.push(d);
  }
  tycheck
}

/// An error for each `use` of a whole module that gives a name an earlier one gave another
/// module (`use http` and `use acme::http`): `http::get` could only mean one of them.
fn whole_use_clashes(program: &Root) -> Vec<diagnostics::Diagnostic> {
  let mut named: HashMap<String, String> = HashMap::new();
  let mut out = Vec::new();
  for stmt in program.stmts() {
    let ast::Stmt::Use(u) = stmt else {
      continue;
    };
    let (true, Some(path)) = (u.is_whole(), u.path()) else {
      continue;
    };
    let (Some(name), path) = (u.module_name(), path.segments().join("::")) else {
      continue;
    };
    let first = named.entry(name.clone()).or_insert_with(|| path.clone());
    if *first != path {
      out.push(
        diagnostics::Diagnostic::error(
          "module::name_clash",
          format!("`{first}` and `{path}` would both be `{name}` here"),
          u.span(),
        )
        .with_primary_label(format!("`{name}` is already `{first}`"))
        .with_help(format!(
          "import what you need of one of them by name instead: `use {path}::{{ ... }}`"
        )),
      );
    }
  }
  out
}

/// An error for each standard library module the program writes a path into
/// (`math::pi`) without a `use` of it, at the first such path; and where each such path is.
/// The module isn't loaded without one, so the path can't name anything.
fn std_paths_without_use(program: &Root) -> (Vec<diagnostics::Diagnostic>, Vec<syntax::TextRange>) {
  use syntax::SyntaxKind;
  // A whole module's `use` gives its last name (`use acme::http` is `http`), which is then what
  // that name means.
  let mut used = collect_use_deps(program);
  used.extend(program.stmts().filter_map(|stmt| match stmt {
    ast::Stmt::Use(u) if u.is_whole() => u.module_name(),
    _ => None,
  }));
  // A program's own item (an enum `time`) is what its name means.
  let own: Vec<String> = program
    .stmts()
    .filter_map(|stmt| match stmt {
      ast::Stmt::FunctionDef(d) => d.name().map(|n| n.text().to_string()),
      ast::Stmt::StructDef(d) => d.name().map(|n| n.text().to_string()),
      ast::Stmt::EnumDef(d) => d.name().map(|n| n.text().to_string()),
      ast::Stmt::TraitDef(d) => d.name().map(|n| n.text().to_string()),
      ast::Stmt::VariableDef(d) => d.name().map(|n| n.text().to_string()),
      _ => None,
    })
    .collect();
  let mut reported: Vec<String> = Vec::new();
  let mut out = Vec::new();
  let mut paths = Vec::new();
  for node in program.syntax().descendants() {
    if !matches!(
      node.kind(),
      SyntaxKind::PathExpression
        | SyntaxKind::NamedType
        | SyntaxKind::StructPattern
        | SyntaxKind::Pattern
    ) {
      continue;
    }
    let mut tokens = node
      .children_with_tokens()
      .filter_map(syntax::SyntaxElement::into_token)
      .filter(|t| !matches!(t.kind(), SyntaxKind::Whitespace | SyntaxKind::Comment));
    let (Some(first), Some(sep)) = (tokens.next(), tokens.next()) else {
      continue;
    };
    let name = first.text().to_string();
    if first.kind() != SyntaxKind::Identifier
      || sep.kind() != SyntaxKind::DoubleColon
      || !duckstruct_std::is_stdlib_module(&name)
      || used.contains(&name)
      || own.contains(&name)
    {
      continue;
    }
    paths.push(node.text_range());
    if reported.contains(&name) {
      continue;
    }
    out.push(
      diagnostics::Diagnostic::error(
        "module::not_used",
        format!("`{}` isn't `use`d here", name),
        node.text_range(),
      )
      .with_primary_label(format!("a path into the `{}` module", name))
      .with_help(format!(
        "`{name}` is a module of the standard library: add `use {name}`"
      )),
    );
    reported.push(name);
  }
  (out, paths)
}

/// A program to link with its modules.
struct Linked<'a> {
  program: Root,
  imports: &'a hir::Imports,
  tests: hir::Tests,
  on_linked: OnLinked<'a>,
}

/// [`check_linked`] without the check that the modules it uses can be compiled for
/// `backend`: for a module of the program's own, which the program's check reports for.
/// `for_js`: whether what can't be done in JavaScript is an error. `looks_into`: the modules to
/// find out whether they have mistakes ([`TyCheck::suspects`]).
fn check_linked_module(
  linked: Linked,
  label: &str,
  modules: &[LoadedModule],
  backend: duckstruct_std::Backend,
  for_js: bool,
  looks_into: FxHashSet<String>,
) -> TyCheck {
  let Linked {
    program,
    imports,
    tests,
    on_linked,
  } = linked;
  let files = program_files(&program, label, modules);
  let clashes = whole_use_clashes(&program);
  let (not_used, not_reached) = std_paths_without_use(&program);
  let linked = to_link(modules);
  // What the program can't reach of its modules isn't lowered, checked or generated. (Set
  // `DS_KEEP_UNREACHED` to keep it, to compare.)
  let keep_all = std::env::var_os("DS_KEEP_UNREACHED").is_some();
  let (mut hir, problems) = if keep_all {
    hir::link(program, imports, linked)
  } else {
    hir::link_tests(program, imports, linked, tests)
  };
  if !keep_all {
    hir.keep_reached();
  }
  on_linked(&hir);
  let mut tycheck = infer(hir, modules, files, backend, for_js, looks_into);
  // A module's own imports are its own check's to report.
  for problem in problems {
    if let Some(mut d) = link_problem_diagnostic(&problem) {
      if let hir::LinkProblem::Private { module, item, .. } = &problem {
        if declares_foreign(modules, module, item) {
          d.help = vec![format!(
            "what an `extern` block declares can't be `pub`: give `{}` a `pub` function or type that uses `{}`",
            module, item
          )];
        }
      }
      tycheck.diagnostics.push(d);
    }
  }
  // What else is said at a path into a module there's no `use` of follows from that.
  let overlaps =
    |a: syntax::TextRange, b: syntax::TextRange| a.contains_range(b) || b.contains_range(a);
  let items = &mut tycheck.diagnostics.bundle.items;
  items.retain(|d| !not_reached.iter().any(|&path| overlaps(d.span, path)));
  for d in not_used.into_iter().chain(clashes) {
    tycheck.diagnostics.push(d);
  }
  tycheck
}

/// `modules` as they're linked.
fn to_link(modules: &[LoadedModule]) -> Vec<hir::Module> {
  let linked = modules.iter().map(|m| hir::Module {
    name: m.name.clone(),
    root: m.syntax.clone(),
    imports: m.imports.clone(),
  });
  linked.collect()
}

/// `hir`, a program linked with `modules`, checked (see [`check_linked_module`]).
fn infer(
  hir: hir::Database,
  modules: &[LoadedModule],
  files: tycheck::places::Files,
  backend: duckstruct_std::Backend,
  for_js: bool,
  looks_into: FxHashSet<String>,
) -> TyCheck {
  let prelude = duckstruct_std::globals_for_backend(backend);
  let mut externals = duckstruct_std::external_signatures_for_backend(backend);
  for m in modules {
    externals.extend(duckstruct_std::module_external_signatures(&m.name));
  }
  let mut tycheck = TyCheck::new(hir);
  tycheck.stdlib_exports = Some(duckstruct_std::stdlib_module_exporting);
  tycheck.host_names = Some(duckstruct_std::browser_members);
  tycheck.stdlib_modules = Some(duckstruct_std::is_stdlib_module);
  tycheck.for_js = for_js;
  tycheck.versions_values = for_js;
  tycheck.files = files;
  tycheck.looks_into = looks_into;
  tycheck.infer_with_modules(
    None,
    (!prelude.is_empty()).then_some(prelude.as_slice()),
    (!externals.is_empty()).then_some(externals.as_slice()),
    Some(duckstruct_std::PRIMITIVE_METHODS),
  );
  tycheck
}

/// The program's files, for code that says where it is.
fn program_files(program: &Root, label: &str, modules: &[LoadedModule]) -> tycheck::places::Files {
  use tycheck::places::File;
  tycheck::places::Files {
    program: Some(File {
      label: label.to_string(),
      text: program.syntax().text().to_string().into(),
    }),
    modules: modules
      .iter()
      .map(|m| {
        let file = File {
          label: m.file.path.clone(),
          text: m.file.source.as_str().into(),
        };
        (m.name.clone(), file)
      })
      .collect(),
  }
}

/// The names C sees in `root`: each `export f`'s, and each `export type`'s with its `_free`,
/// with where each is written (a `_free`'s is its type's name, which it says).
fn exported_names(
  root: &Root,
  taken: &[String],
) -> Vec<(String, syntax::TextRange, Option<String>)> {
  let mut out = Vec::new();
  for stmt in root.stmts() {
    match stmt {
      ast::Stmt::FunctionDef(def) if def.export().is_some() => {
        if let Some(n) = def.name() {
          out.push((n.text().to_string(), n.text_range(), None));
        }
      }
      ast::Stmt::ExportType(export) => {
        if let Some(n) = export.name() {
          out.push((n.text().to_string(), n.text_range(), None));
          // One an export takes has no `_free`.
          let held = match hir::ty::TypeExpr::lower(export.ty()) {
            hir::ty::TypeExpr::Named { path, .. } => path.last().cloned(),
            _ => None,
          };
          if !held.is_some_and(|h| taken.contains(&h)) {
            let note = format!("the `_free` of `{}`", n.text());
            out.push((format!("{}_free", n.text()), n.text_range(), Some(note)));
          }
        }
      }
      _ => {}
    }
  }
  out
}

/// An error for each name C sees that's exported by more than one of the program's files
/// (docs/design/ffi.md, phase 4c): C has one of each. It's at the entry file's when that's
/// one of them, else at the `use` of the module. (Twice in one file is that file's check's.)
fn export_clashes(program: &Root, modules: &[LoadedModule]) -> Vec<diagnostics::Diagnostic> {
  use diagnostics::Diagnostic;
  let own: Vec<&LoadedModule> = modules
    .iter()
    .filter(|m| !duckstruct_std::is_stdlib_module(&m.name))
    .collect();
  if own.is_empty() {
    return Vec::new();
  }
  let place = |m: &LoadedModule, span: syntax::TextRange| {
    let at = usize::from(span.start()).min(m.file.source.len());
    let before = &m.file.source[..at];
    let line = before.matches('\n').count() + 1;
    let column = before
      .rsplit('\n')
      .next()
      .unwrap_or_default()
      .chars()
      .count()
      + 1;
    format!(
      "{}:{}:{}",
      m.file.path.trim_start_matches("./"),
      line,
      column
    )
  };
  let uses: Vec<(String, syntax::TextRange)> = program
    .stmts()
    .filter_map(|stmt| match stmt {
      ast::Stmt::Use(u) => Some((u.path()?.segments().join("::"), u.span())),
      _ => None,
    })
    .collect();
  let use_of = |name: &str| {
    uses
      .iter()
      .find(|(path, _)| path == name || path.starts_with(&format!("{}::", name)))
      .or(uses.first())
      .map(|(_, span)| *span)
  };
  // Each name, with where it's exported: the entry file's span, and each module's place.
  struct Exported {
    name: String,
    in_program: Option<syntax::TextRange>,
    /// Each module's name, and where in it, as said.
    places: Vec<(String, String)>,
  }
  let mut by_name: Vec<Exported> = Vec::new();
  // The structs an export of any of the files takes, by their own names.
  let taken: Vec<String> = std::iter::once(program)
    .chain(own.iter().map(|m| &m.syntax))
    .flat_map(|root| root.stmts())
    .filter_map(|stmt| match stmt {
      ast::Stmt::FunctionDef(def) if def.export().is_some() => Some(hir::taken_types(&def)),
      _ => None,
    })
    .flatten()
    .collect();
  for (name, span, _) in exported_names(program, &taken) {
    if !by_name.iter().any(|e| e.name == name) {
      by_name.push(Exported {
        name,
        in_program: Some(span),
        places: Vec::new(),
      });
    }
  }
  for m in &own {
    for (name, span, note) in exported_names(&m.syntax, &taken) {
      let at = match note {
        Some(note) => format!("{}, {}", place(m, span), note),
        None => place(m, span),
      };
      match by_name.iter_mut().find(|e| e.name == name) {
        Some(e) => {
          if !e.places.iter().any(|(module, _)| *module == m.name) {
            e.places.push((m.name.clone(), at));
          }
        }
        None => by_name.push(Exported {
          name,
          in_program: None,
          places: vec![(m.name.clone(), at)],
        }),
      }
    }
  }
  let mut out = Vec::new();
  for Exported {
    name,
    in_program,
    places,
  } in by_name
  {
    if places.len() + usize::from(in_program.is_some()) < 2 {
      continue;
    }
    let span = in_program.or_else(|| use_of(&places[1].0));
    let elsewhere: Vec<String> = places.into_iter().map(|(_, at)| at).collect();
    let Some(span) = span else {
      continue;
    };
    out.push(
      Diagnostic::error(
        "ffi::export",
        format!("`{}` is exported by more than one file", name),
        span,
      )
      .with_primary_label(format!("also exported at {}", elsewhere.join(" and ")))
      .with_help(
        "C has one function or type of each name in a library: rename one of them".to_string(),
      ),
    );
  }
  out
}

/// An error for each `extern` block the program has, and at the `use` of each module of
/// its own that has one, when compiling to JavaScript: a browser can't call C
/// (docs/design/ffi.md).
fn foreign_in_javascript(
  program: &Root,
  modules: &[LoadedModule],
  backend: duckstruct_std::Backend,
) -> Vec<diagnostics::Diagnostic> {
  use diagnostics::Diagnostic;
  if backend != duckstruct_std::Backend::Js {
    return Vec::new();
  }
  let help = "JavaScript output runs in the browser, which can't call C: build with LLVM (`backend = \"llvm\"` under `[target]` in duckstruct.toml)";
  // Each `extern` block's head, and each `export f`'s `export` (with whether it's one).
  let blocks = |root: &Root| -> Vec<(syntax::TextRange, bool)> {
    root
      .stmts()
      .filter_map(|stmt| match stmt {
        ast::Stmt::Extern(block) if !block.is_js() => {
          let start = block.span().start();
          let end = block
            .abi()
            .map_or(block.span().end(), |(_, span)| span.end());
          Some((syntax::TextRange::new(start, end), false))
        }
        ast::Stmt::FunctionDef(def) => def.export().map(|span| (span, true)),
        ast::Stmt::ExportType(export) => Some((export.span(), true)),
        _ => None,
      })
      .collect()
  };
  let mut out: Vec<Diagnostic> = blocks(program)
    .into_iter()
    .map(|(span, export)| {
      let message = if export {
        "C can't call JavaScript: a function is exported to C natively"
      } else {
        "C functions can't be called from JavaScript"
      };
      Diagnostic::error("ffi::native_only", message.to_string(), span)
        .with_primary_label("this needs a native build".to_string())
        .with_help(help.to_string())
    })
    .collect();
  let uses: Vec<(String, syntax::TextRange)> = program
    .stmts()
    .filter_map(|stmt| match stmt {
      ast::Stmt::Use(u) => Some((u.path()?.segments().join("::"), u.span())),
      _ => None,
    })
    .collect();
  for m in modules {
    if duckstruct_std::is_stdlib_module(&m.name) || blocks(&m.syntax).is_empty() {
      continue;
    }
    let at = uses
      .iter()
      .find(|(path, _)| *path == m.name || path.starts_with(&format!("{}::", m.name)))
      .or(uses.first());
    let Some((_, span)) = at else {
      continue;
    };
    out.push(
      Diagnostic::error(
        "ffi::native_only",
        format!(
          "`{}` calls C functions, which can't be called from JavaScript",
          m.name
        ),
        *span,
      )
      .with_primary_label(format!("`{}` needs a native build", m.name))
      .with_help(help.to_string()),
    );
  }
  out
}

/// An error for each standard library module the program uses, itself or through a
/// module of its own, that can't be compiled for `backend`. JavaScript output runs in the
/// browser (docs/design/targets.md), where there are no files, sockets or environment.
fn native_only_uses(
  program: &Root,
  modules: &[LoadedModule],
  backend: duckstruct_std::Backend,
) -> Vec<diagnostics::Diagnostic> {
  use diagnostics::Diagnostic;
  let unsupported = |name: &str| duckstruct_std::module_supports(name, backend) == Some(false);
  let mut uses: Vec<(String, _)> = program
    .stmts()
    .filter_map(|stmt| match stmt {
      ast::Stmt::Use(u) => {
        let first = u.path()?.segments().first()?.clone();
        Some((first, u.span()))
      }
      _ => None,
    })
    .collect();
  // `Duck::from_row` uses `sqlite` without a `use`.
  if let Some(span) = method_path(program, &["from_row"]) {
    if !uses.iter().any(|(name, _)| name == "sqlite") {
      uses.push(("sqlite".to_string(), span));
    }
  }
  let refuse = |name: &str, span, through: Option<&str>| {
    if backend == duckstruct_std::Backend::Llvm {
      let which = match through {
        None => format!("`{}`", name),
        Some(m) => format!("`{}`, which `{}` uses,", name, m),
      };
      return browser_only(format!("{} is only in a page", which), span)
        .with_primary_label(format!("`{}` needs JavaScript output", name));
    }
    let message = match through {
      None => format!("`{}` can't be compiled to JavaScript", name),
      Some(m) => format!(
        "`{}`, which `{}` uses, can't be compiled to JavaScript",
        name, m
      ),
    };
    Diagnostic::error("module::native_only", message, span)
      .with_primary_label(format!("`{}` needs a native build", name))
      .with_help(match name {
        // A browser has workers, but a program's code would have to be split for them.
        "thread" => "JavaScript output runs in the browser, and `thread` isn't built for it: build with LLVM (`backend = \"llvm\"` under `[target]` in duckstruct.toml)",
        "term" => "JavaScript output runs in the browser, which has no terminal: build with LLVM (`backend = \"llvm\"` under `[target]` in duckstruct.toml)",
        _ => "JavaScript output runs in the browser, which has no files, sockets or environment: build with LLVM (`backend = \"llvm\"` under `[target]` in duckstruct.toml)",
      })
  };
  let mut out: Vec<Diagnostic> = uses
    .iter()
    .filter(|(name, _)| unsupported(name))
    .map(|(name, span)| refuse(name, *span, None))
    .collect();
  // One the program reaches only through a module of its own: shown at the `use` of a
  // module of its own (which one can't be told from here, so the first).
  let direct: HashSet<&str> = uses.iter().map(|(n, _)| n.as_str()).collect();
  let through = uses
    .iter()
    .find(|(n, _)| !duckstruct_std::is_stdlib_module(n));
  if let Some((own, span)) = through {
    // Those the program's own modules name: `file` rather than the `net` that `file`
    // uses itself, which would make no sense to whoever wrote `use file`.
    let named: HashSet<String> = modules
      .iter()
      .filter(|m| !duckstruct_std::is_stdlib_module(&m.name))
      .flat_map(|m| {
        m.syntax.stmts().filter_map(|stmt| match stmt {
          ast::Stmt::Use(u) => u.path()?.segments().first().cloned(),
          _ => None,
        })
      })
      .collect();
    let reached = |m: &&LoadedModule| unsupported(&m.name) && !direct.contains(m.name.as_str());
    let named_ones: Vec<&LoadedModule> = modules
      .iter()
      .filter(reached)
      .filter(|m| named.contains(&m.name))
      .collect();
    let shown = if named_ones.is_empty() {
      modules.iter().filter(reached).collect()
    } else {
      named_ones
    };
    for m in shown {
      out.push(refuse(&m.name, *span, Some(own)));
    }
  }
  out
}

/// The error `message`, at `span`, for what only a page has, in a program built natively.
fn browser_only(message: String, span: syntax::TextRange) -> diagnostics::Diagnostic {
  diagnostics::Diagnostic::error("module::browser_only", message, span).with_help(
    "a native program has no page: compile to JavaScript (`backend = \"js\"` under `[target]` in duckstruct.toml)",
  )
}

/// An error for each `extern "js"` block of the program, or of a module of its own, when it's
/// built natively.
fn js_in_native(
  program: &Root,
  modules: &[LoadedModule],
  backend: duckstruct_std::Backend,
) -> Vec<diagnostics::Diagnostic> {
  if backend != duckstruct_std::Backend::Llvm {
    return Vec::new();
  }
  let block = |root: &Root| {
    root.stmts().find_map(|stmt| match stmt {
      ast::Stmt::Extern(block) if block.is_js() => block.abi().map(|(_, span)| span),
      _ => None,
    })
  };
  let own = block(program).map(|span| {
    browser_only("JavaScript can't be used natively".to_string(), span)
      .with_primary_label("this needs JavaScript output".to_string())
  });
  let of_modules = modules.iter().filter_map(|m| {
    if duckstruct_std::is_stdlib_module(&m.name) || block(&m.syntax).is_none() {
      return None;
    }
    let used = program.stmts().find_map(|stmt| match stmt {
      ast::Stmt::Use(u) => {
        let path = u.path()?.segments().join("::");
        let is_it = path == m.name || path.starts_with(&format!("{}::", m.name));
        is_it.then(|| u.span())
      }
      _ => None,
    })?;
    let message = format!("`{}` uses JavaScript, which can't be used natively", m.name);
    Some(
      browser_only(message, used)
        .with_primary_label(format!("`{}` needs JavaScript output", m.name)),
    )
  });
  own.into_iter().chain(of_modules).collect()
}

/// Whether the module `module` declares `item` in an `extern` block: a C function or type,
/// which only its module can use (docs/design/ffi.md).
fn declares_foreign(modules: &[LoadedModule], module: &str, item: &str) -> bool {
  modules
    .iter()
    .filter(|m| m.name == module)
    .flat_map(|m| m.syntax.stmts())
    .any(|stmt| match stmt {
      ast::Stmt::Extern(block) if !block.is_js() => {
        block
          .functions()
          .any(|f| f.function().name().is_some_and(|n| n.text() == item))
          || block
            .types()
            .any(|t| t.name().is_some_and(|n| n.text() == item))
      }
      _ => false,
    })
}

/// An import that can't be linked, as an error in the program; `None` for one in a module.
fn link_problem_diagnostic(problem: &hir::LinkProblem) -> Option<diagnostics::Diagnostic> {
  use diagnostics::Diagnostic;
  match problem {
    hir::LinkProblem::Private { at, .. }
    | hir::LinkProblem::NotFound { at, .. }
    | hir::LinkProblem::Unconvertible { at, .. }
      if at.module.is_some() =>
    {
      None
    }
    hir::LinkProblem::Private { module, item, at } => Some(
      Diagnostic::error(
        "module::private",
        format!("`{}` is private to `{}`", item, module),
        at.span,
      )
      .with_primary_label(format!("`{}` isn't `pub`", item))
      .with_help(format!("declare it `pub` in `{}` to use it here", module)),
    ),
    hir::LinkProblem::NotFound { module, item, at } => Some(
      Diagnostic::error(
        "module::not_found",
        format!("`{}` has no `{}`", module, item),
        at.span,
      )
      .with_primary_label(format!("`{}` isn't in `{}`", item, module)),
    ),
    hir::LinkProblem::Unconvertible {
      ty,
      conversion,
      reason,
      at,
    } => {
      let json = "JSON holds numbers, strings, booleans, `Json` values, and arrays, `Option`s, `Set`s, unions, structs and enums of them, and maps from strings to them";
      let (code, message, note) = match conversion {
        hir::Conversion::ToJson => (
          "type::json_encode",
          format!("`{}` can't be written as JSON", ty),
          json,
        ),
        hir::Conversion::FromJson => (
          "type::json_decode",
          format!("`{}` can't be read from JSON", ty),
          json,
        ),
        hir::Conversion::FromRow => (
          "type::from_row",
          format!("`{}` can't be read from a row", ty),
          "a row is read into a struct whose fields are each a `number`, `string`, `boolean` or `bytes`, or an `Option` of one",
        ),
        hir::Conversion::Table => (
          "type::table",
          format!("`{}` can't be kept in a table", ty),
          "a table is made of a struct whose fields are each a number type other than `u64`, a `string` or a `boolean`, or an `Option` of one",
        ),
      };
      Some(
        Diagnostic::error(code, message, at.span)
          .with_primary_label(reason.clone())
          .with_note(note.to_string()),
      )
    }
  }
}

/// The sources of `modules`, by module name: what a program's errors can point into.
pub fn source_files(modules: &[LoadedModule]) -> diagnostics::SourceFiles {
  modules
    .iter()
    .map(|m| (m.name.clone(), m.file.clone()))
    .collect()
}

/// Load a module and all its dependencies. Returns the entry's HIR (with uses) and
/// dependency modules in topological order. The entry is NOT typechecked here.
/// Detects circular dependencies. `project_root` is used to resolve `use root::...` paths.
///
/// When `entry_source_override` is set (e.g. LSP unsaved buffer), the entry module is parsed
/// from that string; dependency modules are still read from disk.
pub fn load_module_tree(
  entry_path: &Path,
  project_root: Option<&Path>,
  entry_source_override: Option<&str>,
) -> Result<(hir::Database, Vec<LoadedModule>), String> {
  let source = match entry_source_override {
    Some(s) => s.to_string(),
    None => std::fs::read_to_string(entry_path)
      .map_err(|e| format!("Failed to read {}: {}", entry_path.display(), e))?,
  };
  let parse = parse(&source);
  if !parse.errors.is_empty() {
    let b = bundle_from_parse_errors(&parse.errors);
    return Err(emit_human_string(
      &source,
      &b,
      &HumanEmitConfig::from_env(entry_path.to_string_lossy().as_ref()),
    ));
  }
  let ast = Root::cast(parse.syntax()).ok_or_else(|| "Failed to build AST".to_string())?;
  let (_, modules) = load_modules(entry_path, project_root, &ast, duckstruct_std::Backend::Js)?;
  Ok((hir::lower(ast), modules))
}

/// A module a file uses that can't be loaded: it's missing, or it has mistakes of its own.
#[derive(Debug)]
pub struct LoadError {
  /// The module, as the file's `use` writes it.
  pub module: String,
  /// What's wrong, rendered as the CLI shows it.
  pub message: String,
}

impl std::fmt::Display for LoadError {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    f.write_str(&self.message)
  }
}

impl From<LoadError> for String {
  fn from(e: LoadError) -> String {
    e.message
  }
}

/// The modules the program at `entry_path` (whose syntax is `entry`) uses, and those they
/// use, each loaded and checked on its own, in the order to link them (each after the
/// modules it uses); and what the paths the program's `use`s write name.
pub fn load_modules(
  entry_path: &Path,
  project_root: Option<&Path>,
  entry: &Root,
  backend: duckstruct_std::Backend,
) -> Result<(hir::Imports, Vec<LoadedModule>), LoadError> {
  let Loaded {
    imports,
    mut modules,
    own_checks,
    failed,
  } = parse_modules(entry_path, project_root, entry, backend, With::default());
  for check in own_checks {
    let (dep, rest) = modules[..=check.module]
      .split_last()
      .expect("the module itself");
    let (tycheck, warnings) = check.run(dep, rest)?;
    let dep = &mut modules[check.module];
    dep.tycheck = Some(tycheck);
    eprint!("{warnings}");
    dep.warnings = warnings;
  }
  match failed {
    Some(e) => Err(e),
    None => Ok((imports, modules)),
  }
}

/// Told of the program once it's linked with its modules, before it's checked.
pub(crate) type OnLinked<'a> = &'a dyn Fn(&hir::Database);

/// [`load_modules`], and the program checked with them by `check`, which finds out which of the
/// modules may have mistakes too: only those are then checked on their own, on several threads. It's
/// given modules with mistakes, when what it makes of them is dropped: the first
/// module with any, in the order they're loaded, is the error. The modules have their
/// warnings, but not what their own checks worked out ([`LoadedModule::tycheck`]).
/// (See docs/design/modules-at-once.md.)
pub(crate) fn load_modules_and_check(
  entry_path: &Path,
  project_root: Option<&Path>,
  entry: &Root,
  backend: duckstruct_std::Backend,
  with: With,
  check: impl FnOnce(&hir::Imports, &[LoadedModule], OnLinked) -> TyCheck,
) -> Result<(Vec<LoadedModule>, TyCheck), LoadError> {
  // As many as there are processors: this thread checks the program. (One, or a place
  // without threads, leaves everything to this one.)
  let processors = std::thread::available_parallelism().map_or(1, |n| n.get());
  let loaded = parse_modules(entry_path, project_root, entry, backend, with);
  check_loaded(loaded, processors - 1, check)
}

fn check_loaded(
  mut loaded: Loaded,
  helpers: usize,
  check: impl FnOnce(&hir::Imports, &[LoadedModule], OnLinked) -> TyCheck,
) -> Result<(Vec<LoadedModule>, TyCheck), LoadError> {
  for check in &loaded.own_checks {
    loaded.modules[check.module].unchecked = true;
  }
  let shared = SharedModules::new(&loaded.own_checks, &loaded.modules);
  let (checked, suspects) = check_for_suspects(&loaded, &shared, helpers, check);
  let Loaded {
    mut modules,
    mut own_checks,
    failed,
    ..
  } = loaded;

  let is_suspect = |check: &OwnCheck| suspects.contains(&modules[check.module].name);
  // `DS_CHECK_MODULES` checks each of them anyway, to compare.
  let all = std::env::var_os("DS_CHECK_MODULES").is_some();
  own_checks.retain(|check| all || is_suspect(check));
  let missed: Vec<bool> = own_checks.iter().map(|check| !is_suspect(check)).collect();
  let checks = OwnChecks::new(own_checks);
  std::thread::scope(|threads| {
    for _ in 0..helpers.min(checks.all.len().saturating_sub(1)) {
      // (One that can't be started is done without: this one does what's left.)
      let _ = helper(threads, || checks.work(&shared));
    }
    checks.work(&shared);
  });
  let results = checks.done();
  for ((module, result), missed) in results.iter().zip(missed) {
    let found = result.as_ref().map_or_else(|e| &e.message, |w| w);
    assert!(
      !missed || found.is_empty(),
      "the check of the program missed what's wrong in `{}`:\n{found}",
      modules[*module].name
    );
  }
  // (Those of the modules before one with mistakes are given too, and in this order.)
  for (module, warnings) in results {
    let warnings = warnings?;
    eprint!("{warnings}");
    modules[module].warnings = warnings;
  }
  match (failed, checked) {
    (Some(e), _) => Err(e),
    (None, Some(checked)) => Ok((modules, checked)),
    (None, None) => unreachable!("the program is checked unless something failed"),
  }
}

/// What `check` makes of the program that `loaded` is for, if everything it uses could be loaded, and
/// the names of its own modules that may have mistakes or warnings: the others have none.
fn check_for_suspects(
  loaded: &Loaded,
  shared: &SharedModules,
  helpers: usize,
  check: impl FnOnce(&hir::Imports, &[LoadedModule], OnLinked) -> TyCheck,
) -> (Option<TyCheck>, FxHashSet<String>) {
  let Loaded {
    imports,
    modules,
    own_checks,
    failed,
  } = loaded;
  let (checked, mut suspects) = std::thread::scope(|threads| {
    // What the program doesn't reach of its modules is known once it's linked, and is checked while it
    // is. (Where no thread can be started, it's done after.)
    let (tell, told) = std::sync::mpsc::channel::<hir::Unreached>();
    let rest = (helpers > 0 && !own_checks.is_empty()).then(|| {
      helper(threads, move || {
        let unreached = told.recv().ok()?;
        Some(unreached_suspects(own_checks, shared, &unreached))
      })
    });
    let rest = rest.and_then(Result::ok);
    let checked = failed.is_none().then(|| {
      check(imports, modules, &|linked| {
        // (Nobody's waiting for it if this is to do it.)
        let _ = tell.send(unreached_in(own_checks, modules, Some(linked)));
      })
    });
    if checked.is_none() {
      let _ = tell.send(unreached_in(own_checks, modules, None));
    }
    drop(tell);
    let suspects = match rest.map(|rest| rest.join().expect("a check that ends")) {
      Some(Some(suspects)) => suspects,
      _ => {
        let linked = checked.as_ref().map(|checked| &*checked.hir_db);
        let unreached = unreached_in(own_checks, modules, linked);
        unreached_suspects(own_checks, shared, &unreached)
      }
    };
    (checked, suspects)
  });
  if let Some(checked) = &checked {
    suspects.extend(checked_suspects(own_checks, modules, checked));
  }
  for check in own_checks {
    let module = &modules[check.module];
    if check.has_wrong_library()
      || !whole_use_clashes(&module.syntax).is_empty()
      || !std_paths_without_use(&module.syntax).0.is_empty()
    {
      suspects.insert(module.name.clone());
    }
  }
  (checked, suspects)
}

/// Starts a thread that does `work`. Types are nested as deep on any thread, so its stack is a main
/// thread's.
fn helper<'scope, T: Send + 'scope>(
  threads: &'scope std::thread::Scope<'scope, '_>,
  work: impl FnOnce() -> T + Send + 'scope,
) -> std::io::Result<std::thread::ScopedJoinHandle<'scope, T>> {
  std::thread::Builder::new()
    .stack_size(8 << 20)
    .spawn_scoped(threads, work)
}

/// The statements of the modules of `own_checks` that a check of the program, `linked` with them,
/// leaves out: all of them where there's no program.
fn unreached_in(
  own_checks: &[OwnCheck],
  modules: &[LoadedModule],
  linked: Option<&hir::Database>,
) -> hir::Unreached {
  let mut unreached = hir::Unreached::default();
  for module in own_checks.iter().map(|check| &modules[check.module]) {
    let its = match linked {
      Some(linked) => linked.unreached().get(&module.name).cloned(),
      None => Some((0..module.syntax.stmts().count()).collect()),
    };
    if let Some(its) = its.filter(|its| !its.is_empty()) {
      unreached.insert(module.name.clone(), its);
    }
  }
  unreached
}

/// The names of the modules of `own_checks` that may have mistakes, or warnings, in their statements
/// `unreached`.
fn unreached_suspects(
  own_checks: &[OwnCheck],
  shared: &SharedModules,
  unreached: &hir::Unreached,
) -> FxHashSet<String> {
  if unreached.is_empty() {
    return FxHashSet::default();
  }
  let modules = shared.here(0..shared.0.len());
  let (mut hir, _) = hir::link_unreached(to_link(&modules), unreached);
  hir.keep_reached();
  let own = own_checks.iter().map(|c| modules[c.module].name.clone());
  let files = tycheck::places::Files::default();
  let checked = infer(hir, &modules, files, OWN_BACKEND, false, own.collect());
  checked_suspects(own_checks, &modules, &checked)
}

/// The names of the modules of `own_checks` that `checked`, a check they were linked in, found may have
/// mistakes or warnings.
fn checked_suspects(
  own_checks: &[OwnCheck],
  modules: &[LoadedModule],
  checked: &TyCheck,
) -> FxHashSet<String> {
  let built_ins = built_ins(modules);
  let suspects = own_checks.iter().filter_map(|check| {
    let name = &modules[check.module].name;
    // (One that's loaded after a module isn't there for the module by itself.)
    let is_later = |built_in: &str| built_ins.get(built_in).is_some_and(|at| *at > check.module);
    let is_suspect =
      checked.suspects.contains(name) || checked.hir_db.unresolved(name).any(is_later);
    is_suspect.then(|| name.clone())
  });
  suspects.collect()
}

/// The built-ins that the standard library's modules among `modules` have for themselves, each with
/// which of them has it.
fn built_ins(modules: &[LoadedModule]) -> HashMap<String, usize> {
  let mut all = HashMap::new();
  for (at, module) in modules.iter().enumerate() {
    for (name, _) in duckstruct_std::module_external_signatures(&module.name) {
      all.entry(name).or_insert(at);
    }
  }
  all
}

/// The files that a project builds to: each one's path in the folder it's built to, and what's in it.
pub(crate) type Files = Vec<(String, Vec<u8>)>;

/// Builds the project in a folder, given where packages are.
pub(crate) type BuildArtifact<'a> =
  dyn Fn(&Path, &crate::deps::Graph) -> Result<Files, String> + 'a;

/// What a program's modules are loaded with, when it's not only what its project says.
#[derive(Default, Clone, Copy)]
pub(crate) struct With<'a> {
  /// Where its packages are, when it's built for another project to use.
  pub graph: Option<&'a crate::deps::Graph>,
  /// Builds the project in a folder, for a program that uses what it builds to. Without it, only
  /// what that declares is known.
  pub build: Option<&'a BuildArtifact<'a>>,
  /// Whether to leave out the modules' own warnings.
  pub quiet: bool,
}

/// The modules a program uses, parsed.
struct Loaded {
  /// What the paths the program's `use`s write name.
  imports: hir::Imports,
  modules: Vec<LoadedModule>,
  /// What's left to do of those loaded.
  own_checks: Vec<OwnCheck>,
  /// Why one couldn't be loaded, and none after it was. The mistakes of those loaded before
  /// come first.
  failed: Option<LoadError>,
}

/// Loads the modules the program at `entry_path` uses, without checking them.
fn parse_modules(
  entry_path: &Path,
  project_root: Option<&Path>,
  entry: &Root,
  backend: duckstruct_std::Backend,
  with: With,
) -> Loaded {
  // The project's dependencies, as they are on this machine (fetched first, by a build). A
  // problem with them is the problem of a `use` that isn't of a file.
  let graph = match with.graph {
    Some(graph) => Some(Ok(graph.clone())),
    None => project_root.map(crate::deps::graph),
  };
  let mut loader = Loader {
    backend,
    project_root,
    with,
    graph,
    base: project_root
      .map(Path::to_path_buf)
      .unwrap_or_else(|| entry_path.parent().unwrap_or(Path::new(".")).to_path_buf()),
    loading: HashSet::new(),
    names: HashMap::new(),
    modules: Vec::new(),
    own_checks: Vec::new(),
  };
  let mut imports = hir::Imports::default();
  let mut failed = None;
  for module in collect_use_deps(entry) {
    let before = loader.own_checks.len();
    let loaded = loader.load(entry_path, &module);
    for check in &mut loader.own_checks[before..] {
      check.used_as.clone_from(&module);
    }
    match loaded {
      Ok(name) => {
        imports.insert(module, name);
      }
      Err(message) => {
        failed = Some(LoadError { module, message });
        break;
      }
    }
  }
  if let Err(message) = loader.read_browser(entry) {
    failed.get_or_insert(LoadError {
      module: BROWSER.to_string(),
      message,
    });
  }
  Loaded {
    imports,
    modules: loader.modules,
    own_checks: loader.own_checks,
    failed,
  }
}

/// What a module is checked for by itself, whatever the program is compiled for: that's for the
/// program's check to say something about.
const OWN_BACKEND: duckstruct_std::Backend = duckstruct_std::Backend::Js;

/// The check of one of the program's own modules by itself (linked with the modules loaded
/// before it, which include those it uses), for its own mistakes: reported once, there.
struct OwnCheck {
  /// Which of the modules it is.
  module: usize,
  /// The `use` of the program's that it was loaded for: its own, or one of a module that uses it.
  used_as: String,
  /// Errors for the C libraries it names that its package doesn't describe, or what's
  /// wrong with how that does.
  unknown_libraries: Result<Vec<diagnostics::Diagnostic>, String>,
  /// Whether to leave out its warnings.
  quiet: bool,
}

impl OwnCheck {
  /// Whether something's wrong with the C libraries it names.
  fn has_wrong_library(&self) -> bool {
    !matches!(&self.unknown_libraries, Ok(unknown) if unknown.is_empty())
  }

  /// Checks `module`, given those loaded before it: what that worked out, and its warnings, for
  /// whoever asks to print, or its mistakes.
  fn run(
    &self,
    module: &LoadedModule,
    before: &[LoadedModule],
  ) -> Result<(TyCheck, String), LoadError> {
    let failed = |message: String| LoadError {
      module: self.used_as.clone(),
      message,
    };
    let (path, source) = (&module.file.path, &module.file.source);
    let unknown = self.unknown_libraries.as_ref();
    let unknown = unknown.map_err(|e| failed(e.clone()))?;
    let program = Linked {
      program: module.syntax.clone(),
      imports: &module.imports,
      tests: hir::Tests::LeftOut,
      on_linked: &|_| {},
    };
    let looks_into = FxHashSet::default();
    let mut tycheck = check_linked_module(program, path, before, OWN_BACKEND, false, looks_into);
    for d in unknown {
      tycheck.diagnostics.push(d.clone());
    }
    if tycheck.diagnostics.has_errors() {
      return Err(failed(emit_human_string(
        source,
        &tycheck.diagnostics.bundle,
        &HumanEmitConfig::from_env(path).with_files(source_files(before)),
      )));
    }
    let warnings = match self.quiet {
      true => String::new(),
      false => crate::rendered_warnings(source, path, &tycheck, Default::default()),
    };
    Ok((tycheck, warnings))
  }
}

/// [`OwnCheck`]s for several threads to do between them.
struct OwnChecks {
  all: Vec<OwnCheck>,
  /// The next to do.
  next: AtomicUsize,
  /// Whether one was found with mistakes. Those that aren't started yet then come after it, and
  /// needn't be checked.
  failed: AtomicBool,
  /// What each came to: its warnings, or its mistakes.
  results: Mutex<Vec<Option<Result<String, LoadError>>>>,
}

/// What checks need of the modules, up to the last to check. A syntax tree is one thread's, but
/// what it's made from is shared: each thread makes trees of its own.
struct SharedModules(Vec<SharedModule>);

struct SharedModule {
  name: String,
  file: diagnostics::SourceFile,
  syntax: rowan::GreenNode,
  imports: hir::Imports,
}

impl SharedModules {
  fn new(own_checks: &[OwnCheck], modules: &[LoadedModule]) -> Self {
    let needed = own_checks.last().map_or(0, |last| last.module + 1);
    let shared = modules[..needed].iter().map(|m| SharedModule {
      name: m.name.clone(),
      file: m.file.clone(),
      syntax: m.syntax.syntax().green().into_owned(),
      imports: m.imports.clone(),
    });
    Self(shared.collect())
  }

  /// Those `at`, for this thread.
  fn here(&self, at: std::ops::Range<usize>) -> Vec<LoadedModule> {
    let here = self.0[at].iter().map(|m| {
      let syntax = syntax::SyntaxNode::new_root(m.syntax.clone());
      LoadedModule {
        name: m.name.clone(),
        tycheck: None,
        file: m.file.clone(),
        syntax: Root::cast(syntax).expect("a file's syntax"),
        imports: m.imports.clone(),
        warnings: String::new(),
        unchecked: false,
      }
    });
    here.collect()
  }
}

impl OwnChecks {
  fn new(all: Vec<OwnCheck>) -> Self {
    Self {
      next: AtomicUsize::new(0),
      failed: AtomicBool::new(false),
      results: Mutex::new(all.iter().map(|_| None).collect()),
      all,
    }
  }

  fn has_failed(&self) -> bool {
    self.failed.load(Ordering::Relaxed)
  }

  /// Does those that are left, one after another, until there are none.
  fn work(&self, shared: &SharedModules) {
    let mut modules: Vec<LoadedModule> = Vec::new();
    // (Not asked again once one is taken: it can come before the one that failed.)
    while !self.has_failed() {
      let i = self.next.fetch_add(1, Ordering::Relaxed);
      let Some(check) = self.all.get(i) else {
        return;
      };
      // They're in the order the modules were loaded, so there are only more to make.
      modules.extend(shared.here(modules.len()..check.module + 1));
      let (module, before) = modules.split_last().expect("the module itself");
      let result = check.run(module, before).map(|(_, warnings)| warnings);
      if result.is_err() {
        self.failed.store(true, Ordering::Relaxed);
      }
      let mut results = self.results.lock().unwrap_or_else(PoisonError::into_inner);
      results[i] = Some(result);
    }
  }

  /// Each module's warnings, or its mistakes, once they're all done: up to the first with mistakes.
  fn done(self) -> Vec<(usize, Result<String, LoadError>)> {
    let results = self.results.into_inner();
    let results = results.unwrap_or_else(PoisonError::into_inner);
    // (Those that weren't done come after one with mistakes.)
    let done = self.all.iter().zip(results);
    done
      .map_while(|(check, result)| Some((check.module, result?)))
      .collect()
  }
}

/// The file at `file_path` (whose syntax is `root`) checked linked with the modules it
/// uses, as `ds check` and the language server see it: the checker, and the modules'
/// sources, which its errors can point into.
pub fn check_file(
  root: Root,
  file_path: &Path,
  project_root: Option<&Path>,
  backend: duckstruct_std::Backend,
) -> Result<(TyCheck, diagnostics::SourceFiles), LoadError> {
  check_file_with(root, file_path, project_root, backend, With::default())
}

/// [`check_file`], loading its modules `with` more than its project says.
pub(crate) fn check_file_with(
  root: Root,
  file_path: &Path,
  project_root: Option<&Path>,
  backend: duckstruct_std::Backend,
  with: With,
) -> Result<(TyCheck, diagnostics::SourceFiles), LoadError> {
  let label = file_path.to_string_lossy();
  let check = |imports: &hir::Imports, modules: &[LoadedModule], on_linked: OnLinked| {
    check_linked_and_tell(
      root.clone(),
      &label,
      (imports, modules),
      backend,
      hir::Tests::Checked,
      on_linked,
    )
  };
  let (modules, mut tycheck) =
    load_modules_and_check(file_path, project_root, &root, backend, with, check)?;
  // A mistake in `[libraries]` is a build's to say.
  let unknown = match backend {
    duckstruct_std::Backend::Llvm => {
      crate::libraries::unknown(&root, project_root).unwrap_or_default()
    }
    duckstruct_std::Backend::Js => {
      crate::packages::unknown(&root, project_root).unwrap_or_default()
    }
  };
  for d in unknown {
    tycheck.diagnostics.push(d);
  }
  Ok((tycheck, source_files(&modules)))
}

/// Loads modules, each once however many files use it, by whatever path.
struct Loader<'a> {
  /// What the program is compiled for, as a standard library module can be different for each.
  backend: duckstruct_std::Backend,
  project_root: Option<&'a Path>,
  with: With<'a>,
  /// The project's dependencies, or what's wrong with them.
  graph: Option<Result<crate::deps::Graph, String>>,
  /// What a module that needs a name of its own is named from: the project root, or the
  /// entry file's directory.
  base: PathBuf,
  /// The modules being loaded, for finding a cycle.
  loading: HashSet<PathBuf>,
  /// Each loaded module's file (`std::name` for the standard library's), and its name in
  /// the linked program.
  names: HashMap<PathBuf, String>,
  modules: Vec<LoadedModule>,
  /// The checks of the program's own modules by themselves, to do once they're all loaded.
  own_checks: Vec<OwnCheck>,
}

/// The module that's read last, and only as far as the program needs.
const BROWSER: &str = "browser";

impl Loader<'_> {
  /// Reads what the program (whose first file is `entry`) can use of `browser`, if it does.
  fn read_browser(&mut self, entry: &Root) -> Result<(), String> {
    let Some(at) = self.modules.iter().position(|m| m.name == BROWSER) else {
      return Ok(());
    };
    let entry = entry.syntax().text().to_string();
    let files = self.modules.iter().map(|m| m.file.source.as_str());
    let words = files
      .chain([entry.as_str()])
      .flat_map(duckstruct_std::words);
    let browser = duckstruct_std::load_browser_for(&words.collect())?;
    let module = &mut self.modules[at];
    module.syntax = browser.syntax;
    module.file.source = browser.source.into_owned();
    Ok(())
  }

  /// Loads the modules the file at `current_path` (whose syntax is `ast`) uses, returning
  /// what its paths name.
  fn load_uses(&mut self, current_path: &Path, ast: &Root) -> Result<hir::Imports, String> {
    let mut imports = hir::Imports::default();
    for mod_name in collect_use_deps(ast) {
      let name = self.load(current_path, &mod_name)?;
      imports.insert(mod_name, name);
    }
    Ok(imports)
  }

  /// The module `mod_name` names in the file at `current_path`, loaded if it isn't yet:
  /// its name in the linked program.
  fn load(&mut self, current_path: &Path, mod_name: &str) -> Result<String, String> {
    if duckstruct_std::is_stdlib_module(mod_name) {
      let synthetic_path = PathBuf::from(format!("std::{}", mod_name));
      if let Some(name) = self.names.get(&synthetic_path) {
        return Ok(name.clone());
      }
      // (What a program needs of `browser` is known once all of the program is read.)
      let stdlib_module = match mod_name == BROWSER {
        true => duckstruct_std::load_browser_for(&HashSet::new())?,
        false => duckstruct_std::load_stdlib_module(mod_name, self.backend)?,
      };
      // The stdlib modules it uses come first, as a file's do. (Their paths are their
      // names, so it needs no imports of its own.)
      for dep in &stdlib_module.uses {
        self.load(current_path, dep)?;
      }
      self.modules.push(LoadedModule {
        syntax: stdlib_module.syntax,
        imports: hir::Imports::default(),
        file: diagnostics::SourceFile {
          path: format!("std::{}", stdlib_module.name),
          source: stdlib_module.source.into_owned(),
          uri: None,
        },
        name: stdlib_module.name.clone(),
        tycheck: None,
        warnings: String::new(),
        unchecked: false,
      });
      self
        .names
        .insert(synthetic_path, stdlib_module.name.clone());
      return Ok(stdlib_module.name);
    }

    let graph = match &self.graph {
      Some(Ok(graph)) => Some(graph),
      Some(Err(problem)) => {
        let beside = resolve_module_path(current_path, mod_name, self.project_root)?;
        if !beside.is_file() {
          return Err(problem.clone());
        }
        None
      }
      None => None,
    };
    let artifact = graph.and_then(|graph| {
      let project = graph.artifact(graph.package_of(current_path)?, mod_name)?;
      Some((project.to_path_buf(), graph.clone()))
    });
    if let Some((project, graph)) = artifact {
      return self.load_artifact(mod_name, &project, &graph);
    }
    let dep_path = resolve_use(current_path, mod_name, self.project_root, graph)?;
    let canonical = dep_path.canonicalize().unwrap_or_else(|_| dep_path.clone());
    if self.loading.contains(&canonical) {
      return Err(format!(
        "Circular dependency involving module `{}`",
        mod_name
      ));
    }
    if let Some(name) = self.names.get(&canonical) {
      return Ok(name.clone());
    }

    self.loading.insert(canonical.clone());
    let dep_source = std::fs::read_to_string(&dep_path)
      .map_err(|e| format!("Failed to read {}: {}", dep_path.display(), e))?;
    let dep_parse = parse(&dep_source);
    if !dep_parse.errors.is_empty() {
      let b = bundle_from_parse_errors(&dep_parse.errors);
      return Err(emit_human_string(
        &dep_source,
        &b,
        &HumanEmitConfig::from_env(dep_path.to_string_lossy().as_ref()),
      ));
    }
    let dep_ast = Root::cast(dep_parse.syntax())
      .ok_or_else(|| format!("Failed to build AST for {}", dep_path.display()))?;

    let imports = self.load_uses(&dep_path, &dep_ast)?;

    // The C libraries it names are its package's, which a native build links, and so are the
    // JavaScript packages.
    let package = match &self.graph {
      Some(Ok(graph)) => graph.package_of(&dep_path),
      _ => None,
    }
    .or(self.project_root);
    let unknown_libraries = match self.backend {
      duckstruct_std::Backend::Llvm => crate::libraries::unknown(&dep_ast, package),
      duckstruct_std::Backend::Js => crate::packages::unknown(&dep_ast, package),
    };
    self.own_checks.push(OwnCheck {
      module: self.modules.len(),
      used_as: String::new(),
      unknown_libraries,
      quiet: self.with.quiet,
    });

    let name = self.name_for(mod_name, &canonical);
    let absolute = std::path::absolute(&dep_path).unwrap_or_else(|_| dep_path.clone());
    self.modules.push(LoadedModule {
      name: name.clone(),
      tycheck: None,
      syntax: dep_ast,
      imports,
      warnings: String::new(),
      unchecked: false,
      file: diagnostics::SourceFile {
        path: dep_path.to_string_lossy().into_owned(),
        source: dep_source,
        uri: Some(format!("file://{}", absolute.display())),
      },
    });
    self.names.insert(canonical.clone(), name.clone());
    self.loading.remove(&canonical);
    Ok(name)
  }

  /// The module `mod_name`, which is what `project` builds to: its name in the linked program.
  fn load_artifact(
    &mut self,
    mod_name: &str,
    project: &Path,
    graph: &crate::deps::Graph,
  ) -> Result<String, String> {
    // (A project's own modules can be used too, so this isn't by its entry.)
    let key = project.join("artifact::js");
    if let Some(name) = self.names.get(&key) {
      return Ok(name.clone());
    }
    let files = self
      .with
      .build
      .map(|build| build(project, graph))
      .transpose()?;
    let source = crate::artifact::module(files.as_deref());
    let syntax = Root::cast(parse(&source).syntax())
      .ok_or_else(|| format!("Failed to build AST for `{mod_name}`"))?;
    let imports = self.load_uses(project, &syntax)?;
    let name = self.name_for(mod_name, &key);
    self.modules.push(LoadedModule {
      name: name.clone(),
      tycheck: None,
      syntax,
      imports,
      warnings: String::new(),
      unchecked: false,
      file: diagnostics::SourceFile {
        path: format!("artifact::{mod_name}"),
        source,
        uri: None,
      },
    });
    self.names.insert(key, name.clone());
    Ok(name)
  }

  /// A name for the module in the file `path`, first used as `written`: that, unless
  /// another module has it already; then its path from the base (`geometry::shapes`).
  fn name_for(&self, written: &str, path: &Path) -> String {
    let taken = |name: &str| self.names.values().any(|n| n == name);
    if !taken(written) {
      return written.to_string();
    }
    // (`main.ds` alone is in "".)
    let base = match self.base.as_os_str().is_empty() {
      true => Path::new("."),
      false => &self.base,
    };
    let base = base.canonicalize().unwrap_or_else(|_| self.base.clone());
    let relative = path.strip_prefix(&base).unwrap_or(path).with_extension("");
    let mut name = relative
      .components()
      .filter_map(|c| match c {
        std::path::Component::Normal(part) => Some(part.to_string_lossy().into_owned()),
        _ => None,
      })
      .collect::<Vec<_>>()
      .join("::");
    while taken(&name) {
      name.push('_');
    }
    name
  }
}

#[cfg(test)]
mod tests {
  use super::*;
  use std::fs;

  /// Each module keeps its path and source, so a program's errors can show its lines: a
  /// file by its path and URI, a standard library module by name (it has no file).
  #[test]
  fn modules_keep_their_source_for_errors() {
    let dir = tempfile::tempdir().expect("temp dir");
    let main_ds = dir.path().join("main.ds");
    fs::write(
      &main_ds,
      "use helper::{ one }\nuse math::{ pi }\nprint(one + pi)\n",
    )
    .expect("write main.ds");
    fs::write(dir.path().join("helper.ds"), "pub let one = 1\n").expect("write helper.ds");

    let (_, deps) = load_module_tree(&main_ds, None, None).expect("modules load");
    let files = source_files(&deps);
    let helper = &files["helper"];
    assert_eq!(helper.source, "pub let one = 1\n");
    assert!(helper.path.ends_with("helper.ds"), "{}", helper.path);
    let uri = helper.uri.as_deref().expect("a file has a URI");
    assert!(
      uri.starts_with("file:///") && uri.ends_with("/helper.ds"),
      "{uri}"
    );
    let math = &files["math"];
    assert_eq!(math.path, "std::math");
    assert!(math.source.contains("pub let pi"));
    assert_eq!(math.uri, None);
  }

  /// Importing pub items from another file in the same directory.
  #[test]
  fn test_import_pub_items_from_file() {
    let dir = tempfile::tempdir().expect("temp dir");
    let root = dir.path();
    let main_ds = root.join("main.ds");
    let helper_ds = root.join("helper.ds");

    fs::write(
      &main_ds,
      r#"
use helper::{ONE};
let x = ONE;
x
"#,
    )
    .expect("write main.ds");
    fs::write(
      &helper_ds,
      r#"
pub let ONE = 1;
"#,
    )
    .expect("write helper.ds");

    let result = load_module_tree(&main_ds, None, None);
    assert!(
      result.is_ok(),
      "load_module_tree failed: {:?}",
      result.err()
    );
    let (_entry_hir, deps) = result.unwrap();
    assert_eq!(deps.len(), 1, "expected one dependency");
    assert_eq!(deps[0].name, "helper");
    let dep = &deps[0];
    let def = dep
      .tycheck
      .as_ref()
      .expect("checked on its own")
      .ty_db
      .definition("ONE")
      .expect("helper should define ONE");
    let is_pub = match def {
      tycheck::typed_hir::TypedStmt::VariableDef { pub_vis, .. } => *pub_vis,
      _ => false,
    };
    assert!(is_pub, "ONE should be public");
  }

  /// Importing from a file that lives in a subdirectory (e.g. subdir/helper.ds).
  #[test]
  fn test_import_from_file_in_directory() {
    let dir = tempfile::tempdir().expect("temp dir");
    let root = dir.path();
    let main_ds = root.join("main.ds");
    let subdir = root.join("subdir");
    let helper_ds = subdir.join("helper.ds");

    fs::create_dir_all(&subdir).expect("create subdir");
    fs::write(
      &main_ds,
      r#"
use subdir::helper::{TWO};
let x = TWO;
x
"#,
    )
    .expect("write main.ds");
    fs::write(
      &helper_ds,
      r#"
pub let TWO = 2;
"#,
    )
    .expect("write subdir/helper.ds");

    let result = load_module_tree(&main_ds, None, None);
    assert!(
      result.is_ok(),
      "load_module_tree failed: {:?}",
      result.err()
    );
    let (_entry_hir, deps) = result.unwrap();
    assert_eq!(deps.len(), 1, "expected one dependency");
    assert_eq!(deps[0].name, "subdir::helper");
    let dep = &deps[0];
    let def = dep
      .tycheck
      .as_ref()
      .expect("checked on its own")
      .ty_db
      .definition("TWO")
      .expect("subdir/helper should define TWO");
    let is_pub = match def {
      tycheck::typed_hir::TypedStmt::VariableDef { pub_vis, .. } => *pub_vis,
      _ => false,
    };
    assert!(is_pub, "TWO should be public");
  }

  /// No conflict between a module name and an exported item of the same name.
  /// `use foo::{foo}` imports the item `foo` from module `foo`; the syntax
  /// disambiguates (module path before `::`, items inside `{}`).
  #[test]
  fn test_no_conflict_module_name_and_exported_item_same_name() {
    let dir = tempfile::tempdir().expect("temp dir");
    let root = dir.path();
    let main_ds = root.join("main.ds");
    let foo_ds = root.join("foo.ds");

    fs::write(
      &main_ds,
      r#"
use foo::{foo};
let x = foo;
x
"#,
    )
    .expect("write main.ds");
    fs::write(
      &foo_ds,
      r#"
pub let foo = 42;
"#,
    )
    .expect("write foo.ds");

    let result = load_module_tree(&main_ds, None, None);
    assert!(
      result.is_ok(),
      "load_module_tree failed: {:?}",
      result.err()
    );
    let (_entry_hir, deps) = result.unwrap();
    assert_eq!(deps.len(), 1, "expected one dependency");
    assert_eq!(deps[0].name, "foo");
    let dep = &deps[0];
    let def = dep
      .tycheck
      .as_ref()
      .expect("checked on its own")
      .ty_db
      .definition("foo")
      .expect("foo module should define foo");
    let is_pub = match def {
      tycheck::typed_hir::TypedStmt::VariableDef { pub_vis, .. } => *pub_vis,
      _ => false,
    };
    assert!(is_pub, "foo should be public");
  }

  /// `use root::lib::util::{X}` resolves from project root when project_root is Some.
  #[test]
  fn test_use_root_resolves_from_project_root() {
    let dir = tempfile::tempdir().expect("temp dir");
    let root = dir.path();
    let main_ds = root.join("src").join("main.ds");
    let lib_util_ds = root.join("lib").join("util.ds");
    fs::create_dir_all(main_ds.parent().unwrap()).expect("create src");
    fs::create_dir_all(lib_util_ds.parent().unwrap()).expect("create lib");

    fs::write(
      &main_ds,
      r#"
use root::lib::util::{THREE};
let x = THREE;
x
"#,
    )
    .expect("write main.ds");
    fs::write(
      &lib_util_ds,
      r#"
pub let THREE = 3;
"#,
    )
    .expect("write lib/util.ds");

    let result = load_module_tree(&main_ds, Some(root), None);
    assert!(
      result.is_ok(),
      "load_module_tree failed: {:?}",
      result.err()
    );
    let (_entry_hir, deps) = result.unwrap();
    assert_eq!(deps.len(), 1, "expected one dependency");
    assert_eq!(deps[0].name, "root::lib::util");
    let dep = &deps[0];
    let def = dep
      .tycheck
      .as_ref()
      .expect("checked on its own")
      .ty_db
      .definition("THREE")
      .expect("lib::util should define THREE");
    let is_pub = match def {
      tycheck::typed_hir::TypedStmt::VariableDef { pub_vis, .. } => *pub_vis,
      _ => false,
    };
    assert!(is_pub, "THREE should be public");
  }

  /// `use file::{read}` loads the stdlib file module, not a file.ds from disk.
  #[test]
  fn test_use_file_loads_stdlib_module() {
    let dir = tempfile::tempdir().expect("temp dir");
    let root = dir.path();
    let main_ds = root.join("main.ds");
    fs::write(
      &main_ds,
      r#"
use file::{read};
read(0)
"#,
    )
    .expect("write main.ds");

    let result = load_module_tree(&main_ds, None, None);
    assert!(
      result.is_ok(),
      "load_module_tree failed: {:?}",
      result.err()
    );
    let (_entry_hir, deps) = result.unwrap();
    // `file`, and those `file` uses: `time` (`File::lock` waits with `sleep`), `path`
    // (`glob` and the temporary files) and `net` (`Fd`, for `File.fd` and `File::from_fd`).
    let mut names: Vec<&str> = deps.iter().map(|d| d.name.as_str()).collect();
    names.sort();
    assert_eq!(names, ["file", "net", "path", "time"]);
    let file = deps.iter().find(|d| d.name == "file").expect("file");
    assert_eq!(file.file.path, "std::file");
    // Nothing of its own to report: it's only checked as part of a program.
    assert!(file.tycheck.is_none());
  }

  /// `pub struct` is exported and visible as `TypedStmt::StructDef` with `pub_vis`.
  #[test]
  fn test_pub_struct_export_is_public() {
    let dir = tempfile::tempdir().expect("temp dir");
    let root = dir.path();
    let main_ds = root.join("main.ds");
    let helper_ds = root.join("helper.ds");

    fs::write(&helper_ds, "pub struct Foo {}\n").expect("write helper.ds");
    fs::write(
      &main_ds,
      r#"
use helper::{Foo};
1
"#,
    )
    .expect("write main.ds");

    let result = load_module_tree(&main_ds, None, None);
    assert!(
      result.is_ok(),
      "load_module_tree failed: {:?}",
      result.err()
    );
    let (_entry_hir, deps) = result.unwrap();
    let dep = deps
      .iter()
      .find(|d| d.name == "helper")
      .expect("helper dep");
    let def = dep
      .tycheck
      .as_ref()
      .expect("checked on its own")
      .ty_db
      .definition("Foo")
      .expect("helper should define Foo");
    let is_pub = match def {
      tycheck::typed_hir::TypedStmt::StructDef { pub_vis, .. } => *pub_vis,
      _ => false,
    };
    assert!(is_pub, "Foo struct should be public");
  }

  /// `use root::...` without a project root (no manifest) returns an error.
  #[test]
  fn test_use_root_without_manifest_errors() {
    let dir = tempfile::tempdir().expect("temp dir");
    let root = dir.path();
    let main_ds = root.join("main.ds");
    fs::write(
      &main_ds,
      r#"
use root::foo::{bar};
let x = bar;
x
"#,
    )
    .expect("write main.ds");

    let result = load_module_tree(&main_ds, None, None);
    let err = match &result {
      Err(e) => e.clone(),
      Ok(_) => panic!("expected load_module_tree to fail with root:: and no manifest"),
    };
    assert!(
      err.contains("root::"),
      "error should mention root::: {}",
      err
    );
    assert!(
      err.contains("manifest"),
      "error should mention manifest: {}",
      err
    );
  }
}

#[cfg(test)]
mod linked_tests {
  use super::*;
  use std::fs;

  /// `main` checked with `modules` (path, source) linked in, from a temporary project:
  /// its diagnostics, rendered without colors.
  pub(crate) fn check(main: &str, modules: &[(&str, &str)]) -> (TyCheck, String) {
    check_for(main, modules, duckstruct_std::Backend::Js)
  }

  /// [`check`], for `backend`.
  pub(crate) fn check_for(
    main: &str,
    modules: &[(&str, &str)],
    backend: duckstruct_std::Backend,
  ) -> (TyCheck, String) {
    let dir = tempfile::tempdir().expect("temp dir");
    let root = dir.path();
    fs::write(
      root.join("duckstruct.toml"),
      "entrypoint = \"src/main.ds\"\n",
    )
    .unwrap();
    fs::create_dir_all(root.join("src")).unwrap();
    for (path, source) in modules {
      let path = root.join(path);
      fs::create_dir_all(path.parent().unwrap()).unwrap();
      fs::write(path, source).unwrap();
    }
    let main_path = root.join("src/main.ds");
    fs::write(&main_path, main).unwrap();
    let parsed = parse(main);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let program = Root::cast(parsed.syntax()).unwrap();
    let (imports, deps) =
      load_modules(&main_path, Some(root), &program, backend).expect("modules load");
    let tycheck = check_linked(
      program,
      "main.ds",
      &imports,
      &deps,
      backend,
      hir::Tests::LeftOut,
    );
    let mut files = source_files(&deps);
    // Paths relative to the project, so the output doesn't depend on the temporary dir.
    for f in files.values_mut() {
      if let Some(rel) = f.path.strip_prefix(&format!("{}/", root.display())) {
        f.path = rel.to_string();
      }
    }
    let config = HumanEmitConfig {
      colors: false,
      file_label: "src/main.ds".to_string(),
      summary: false,
      files,
    };
    let out = emit_human_string(main, &tycheck.diagnostics.bundle, &config);
    (tycheck, out)
  }

  /// The type of the program's last statement.
  fn last_value(tycheck: &TyCheck) -> String {
    tycheck
      .ty_db
      .definition_expr("")
      .map(|e| e.ty().to_string())
      .unwrap_or_default()
  }

  const SHAPES: &str =
    "f square(x) = x * x\npub f ring(outer, inner) = square(outer) - square(inner)\n";

  #[test]
  fn calls_into_a_module_are_worked_out_when_compiling() {
    let (tycheck, out) = check(
      "use root::lib::shapes::{ ring }\nring(3, 2)\n",
      &[("lib/shapes.ds", SHAPES)],
    );
    assert_eq!(out, "");
    assert_eq!(last_value(&tycheck), "5");
  }

  #[test]
  fn a_mistake_in_a_modules_code_is_reported_at_the_call() {
    let (_, out) = check(
      "use root::lib::shapes::{ ring }\nprint(ring(\"a\", 2))\n",
      &[("lib/shapes.ds", SHAPES)],
    );
    insta::assert_snapshot!(out);
  }

  /// Where a function given to a `Shared` waits: once each, at the `sync` where it's in the
  /// program's own code.
  #[test]
  fn waiting_in_a_function_given_to_a_shared_is_reported_at_the_sync() {
    let slow = "use time::{ sleep }\nf slow(n: i32): Task<i32> = { sleep(1).await; n }\n";
    let (_, own) = check_for(
      &format!("use thread::{{ shared }}\n{slow}print(shared(1).read(f(v) = sync slow(v)))\n"),
      &[],
      duckstruct_std::Backend::Llvm,
    );
    let (_, called) = check_for(
      "use thread::{ shared }\nuse root::lib::slow::{ go }\nprint(shared(1).change(f(v) = (go(v), v)))\n",
      &[(
        "lib/slow.ds",
        &format!("{slow}pub f go(n: i32): i32 = sync slow(n)\n"),
      )],
      duckstruct_std::Backend::Llvm,
    );
    insta::assert_snapshot!(format!("{own}\n{called}"));
    // Also in one that's given to a function whose calls go by its types.
    let over = "f over(n: i32, by: f(i32): i32): i32 = by(n)\n";
    let given = "print(shared(1).read(f(v) = over(v, f(x) = sync slow(x))))\n";
    let (_, given) = check_for(
      &format!("use thread::{{ shared }}\n{slow}{over}{given}"),
      &[],
      duckstruct_std::Backend::Llvm,
    );
    assert!(
      given.contains("a function given to a `Shared`'s `read` can't wait"),
      "{}",
      given
    );
    // And in one that's inside what's given, which has the call followed.
    let over = "f over(n: i32, p: { by: f(i32): i32 }): i32 = p.by(n)\n";
    let held = "print(shared(1).read(f(v) = over(v, { by: f(x) = sync slow(x) })))\n";
    let (_, held) = check_for(
      &format!("use thread::{{ shared }}\n{slow}{over}{held}"),
      &[],
      duckstruct_std::Backend::Llvm,
    );
    assert!(
      held.contains("a function given to a `Shared`'s `read` can't wait"),
      "{}",
      held
    );
  }

  /// A function that never gives anything isn't what it's written to give, also where it's called above its
  /// definition.
  #[test]
  fn one_that_never_returns_isnt_as_its_written() {
    let name = "f name(n: i32): string = if n > 1 { \"a\" } else { quit(n) }\n";
    let quit = "f quit(n: i32): i32 = os::exit(n)\n";
    let run = "f go(n: i32) = name(n)\n";
    for defined in [format!("{quit}{name}"), format!("{name}{quit}")] {
      let code = format!("use os\n{defined}{run}");
      let (t, out) = check_for(&code, &[], duckstruct_std::Backend::Llvm);
      assert!(t.diagnostics.bundle.items.is_empty(), "{}", out);
    }
    // One that does is, and what's wrong is said once.
    let wrong = format!("use os\n{name}f quit(n: i32): i32 = n\n{run}");
    let (t, out) = check_for(&wrong, &[], duckstruct_std::Backend::Llvm);
    assert_eq!(t.diagnostics.bundle.items.len(), 1, "{}", out);
    assert!(out.contains("`name` returns the wrong type"), "{}", out);
  }

  #[test]
  fn imports_of_private_and_missing_items_are_errors() {
    let (_, out) = check(
      "use root::lib::shapes::{ square, cube }\nprint(1)\n",
      &[("lib/shapes.ds", SHAPES)],
    );
    insta::assert_snapshot!(out);
  }

  #[test]
  fn a_modules_types_traits_and_impls_work_in_the_program() {
    let shapes = "
pub enum Shape { Circle { r: number }, Square { side: number } }
pub trait Area { f area(self): number; }
impl Area for Shape {
  f area(self) = match self {
    Shape::Circle { r } => r * r * 3,
    Shape::Square { side } => side * side,
  }
}
pub trait Double { f double(self); }
impl Double for number { f double(self) = self * 2 }
";
    // A `match` over an enum isn't worked out when compiling (in one file either).
    let (tycheck, out) = check(
      "use root::lib::shapes::{ Shape, Area }\nlet s: Shape = Shape::Circle { r: 2 }\ns.area()\n",
      &[("lib/shapes.ds", shapes)],
    );
    assert_eq!(out, "");
    assert_eq!(last_value(&tycheck), "number");
    // A method of a number, from an impl in the module, is.
    let (tycheck, out) = check(
      "use root::lib::shapes::{ Double }\n(4).double()\n",
      &[("lib/shapes.ds", shapes)],
    );
    assert_eq!(out, "");
    assert_eq!(last_value(&tycheck), "8");
  }

  /// A module's trait method that reads a field of `self` and then passes `self` to a
  /// function of the struct. A mistake in a module's code no call of the program's reaches
  /// isn't reported in the program's check, and the JavaScript backend writes every impl's
  /// methods, so a wrong one panicked there; `time`'s `DateTime` methods were written so.
  #[test]
  fn a_modules_method_can_pass_self_on_after_reading_its_fields() {
    let calendar = "
pub struct Date { year: number, month: number }
f pad(n: number, width: number): string = {
  let s = \"\" + n
  if s.length() < width { \"0\" + s } else { s }
}
f render(d: Date, fmt: string): string = {
  let parts = for c in fmt.chars() |[]| |acc| acc.push(if c == \"m\" { pad(d.month, 2) } else { c })
  parts.join(\"\")
}
pub trait Calendar { f to_iso(self); }
impl Calendar for Date { f to_iso(self) = pad(self.year, 4) + render(self, \"-m\") }
";
    let modules = [("lib/calendar.ds", calendar)];
    // Never calling the method.
    let (tycheck, out) = check(
      "use root::lib::calendar::{ Date }\nprint(Date { year: 7, month: 3 }.year)\n",
      &modules,
    );
    assert_eq!(out, "");
    codegen::js::JsGenerator::new(&tycheck).generate_js();
    // Calling it.
    let (tycheck, out) = check(
      "use root::lib::calendar::{ Date, Calendar }\nDate { year: 7, month: 3 }.to_iso()\n",
      &modules,
    );
    assert_eq!(out, "");
    assert_eq!(last_value(&tycheck), "'07-03'");
  }

  #[test]
  fn messages_call_a_modules_items_by_their_own_names() {
    let shapes = "pub struct Circle { r: number }\n";
    let (_, out) = check(
      "use root::lib::shapes::{ Circle }\nprint(Circle { r: \"a\" })\n",
      &[("lib/shapes.ds", shapes)],
    );
    assert!(out.contains("`Circle`"), "{out}");
    assert!(!out.contains("root/lib/shapes"), "{out}");
  }

  /// A program's own `Result` beside the prelude's that a module gives: messages tell them
  /// apart, and one function's `?`s can't be on both.
  #[test]
  fn messages_tell_the_programs_result_from_the_preludes() {
    let program = "use json::{ parse }\nenum Result { Ok(number), Err(string) }\nf own(n: number): Result = if n > 0 { Result::Ok(n) } else { Result::Err(\"a\") }\n";
    let case = |code: &str| check(&format!("{program}{code}\n"), &[]).1;
    let out = case("f g(s: string) = {\n  let a = own(1)?\n  parse(s)?\n}\nlet r = g(\"1\")");
    assert!(
      out.contains("one function can't use `?` on two kinds of `Result`"),
      "{out}"
    );
    let out = case("f g(s: string) = match parse(s) { Result::Ok(value) => 1 }\nprint(g(\"1\"))");
    assert!(
      out.contains("`match` doesn't cover `prelude::Result::Ok"),
      "{out}"
    );
    assert!(!out.contains("__ds_prelude"), "{out}");
  }

  /// `use module`: its items as `module::item` (by the last part of a longer path), what's
  /// private still private, and a renamed item only by its new name.
  #[test]
  fn a_whole_module_and_renamed_items() {
    let units = "pub f double(x: number): number = x * 2\nf secret(): number = 1\n";
    let (t, out) = check(
      "use root::lib::units\nuse root::lib::units::{ double as twice }\nprint(units::double(1) + twice(2))\n",
      &[("lib/units.ds", units)],
    );
    assert!(t.diagnostics.bundle.items.is_empty(), "{out}");
    let (_, out) = check(
      "use root::lib::units\nuse root::lib::units::{ double as twice }\nprint(units::secret())\nprint(double(1))\n",
      &[("lib/units.ds", units)],
    );
    assert!(
      out.contains("`secret` is private to `root::lib::units`"),
      "{out}"
    );
    assert!(out.contains("cannot find function `double`"), "{out}");
  }

  /// A file reaches a module's items by its path only with a `use` of its own, though the program has
  /// the module for another file's.
  #[test]
  fn a_path_into_a_module_that_only_another_file_uses_is_an_error() {
    let c = (
      "src/c.ds",
      "pub f x(): number = 1\npub struct P { n: number }\n",
    );
    let a = ("src/a.ds", "use c\npub f a(): number = c::x()\n");
    // (`use`d by its items, a module's others are had by its path.)
    let named = "use c::{ P }\npub f b(): number = c::x()\n";
    for b in ["use c\npub f b(): number = c::x()\n", named] {
      let program = "use a\nuse b\nprint(a::a() + b::b())\n";
      let (t, out) = check(program, &[a, ("src/b.ds", b), c]);
      assert!(t.diagnostics.bundle.items.is_empty(), "{}", out);
    }
    let program = "use a\nprint(a::a() + c::x())\nf g(p: c::P) = p.n\n";
    let (_, out) = check(program, &[a, c]);
    assert!(out.contains("cannot find function `c::x`"), "{}", out);
    assert!(out.contains("cannot find module `c`"), "{}", out);
  }

  /// A file's own function may be called as a module it uses is: after `::` the name is the module's, in a
  /// module as in the program. An enum's variants are still the enum's.
  #[test]
  fn a_function_called_as_a_module_does_not_hide_it() {
    let note = (
      "src/note.ds",
      "pub f marked(t: string): string = \"*\" + t\npub f Loud(t: string): string = t\n",
    );
    let own = "use note\npub f note(t: string): string = t + \"!\"\npub f both(t: string): string = note::marked(note(t))\n";
    let (t, out) = check("use own\nown::both(\"a\")\n", &[note, ("src/own.ds", own)]);
    assert!(t.diagnostics.bundle.items.is_empty(), "{}", out);
    assert_eq!(last_value(&t), "'*a!'");
    let (t, out) = check(&format!("{}both(\"a\")\n", own), &[note]);
    assert!(t.diagnostics.bundle.items.is_empty(), "{}", out);
    assert_eq!(last_value(&t), "'*a!'");
    let an_enum = "use note\npub enum note { Loud, Quiet }\npub f is_loud(n: note): boolean = n is note::Loud\npub f loud(): boolean = is_loud(note::Loud)\n";
    let (t, out) = check("use own\nown::loud()\n", &[note, ("src/own.ds", an_enum)]);
    assert!(t.diagnostics.bundle.items.is_empty(), "{}", out);
    assert_eq!(last_value(&t), "true");
  }

  /// So does one in a module of the program's, though the program uses it.
  #[test]
  fn a_module_says_to_use_a_standard_module_it_does_not() {
    let dir = tempfile::tempdir().expect("temp dir");
    let main_path = dir.path().join("main.ds");
    fs::write(&main_path, "use math\nuse b\nprint(math::pi + b::b())\n").unwrap();
    fs::write(dir.path().join("b.ds"), "pub f b(): number = math::pi\n").unwrap();
    let Err(out) = load_module_tree(&main_path, None, None) else {
      panic!("a module with a mistake doesn't load");
    };
    assert!(out.contains("`math` isn't `use`d here"), "{out}");
    assert!(!out.contains("cannot find"), "{out}");
  }

  /// A path into a standard library module the program doesn't `use` says so, once for each
  /// module, and nothing else at that path.
  #[test]
  fn a_path_into_a_module_not_used_says_to_use_it() {
    let (_, out) = check(
      "print(math::pi)\nprint(math::e)\nprint(base64::encode(\"hi\"))\n",
      &[],
    );
    assert_eq!(out.matches("error[").count(), 2, "{out}");
    assert!(
      out.contains("error[module::not_used]: `math` isn't `use`d here"),
      "{out}"
    );
    assert!(out.contains("add `use base64`"), "{out}");
    // A program's own item of that name is what it means.
    let (t, out) = check(
      "enum math { pi }\nprint(math::pi)\nuse base64\nprint(base64::encode(\"hi\"))\n",
      &[],
    );
    assert!(t.diagnostics.bundle.items.is_empty(), "{out}");
  }

  #[test]
  fn a_mistake_in_a_function_the_program_passes_in_is_the_programs() {
    let apply = "pub f apply(g, x) = g(x)\n";
    let (_, out) = check(
      "use root::lib::apply::{ apply }\nprint(apply(f(s) = s * 2, \"a\"))\n",
      &[("lib/apply.ds", apply)],
    );
    // Reported in the program, where the function is written; not as the module's.
    assert!(out.contains("--> src/main.ds:2:"), "{out}");
    assert!(!out.contains("lib/apply.ds"), "{out}");
  }

  #[test]
  fn a_modules_own_warnings_are_its_own_checks() {
    // `unused` is never used: the module's own check warns about it, once.
    let module = "pub f one() {\n  let unused = 2\n  1\n}\n";
    let (tycheck, _) = check(
      "use root::lib::one::{ one }\nprint(one())\n",
      &[("lib/one.ds", module)],
    );
    assert!(
      tycheck.diagnostics.items().is_empty(),
      "{:?}",
      tycheck.diagnostics.items()
    );
  }

  const DOUBLE: &str =
    "pub trait Double { f double(self); }\nimpl Double for number { f double(self) = self * 2 }\n";

  #[test]
  fn base64_encodes_strings_and_bytes_and_nothing_else() {
    let (t, out) = check(
      "use base64::{ encode, decode }\nprint(encode(\"hi\") + encode(b\"hi\", url = true, padding = false))\nprint(decode(\"aGk=\"))\nprint(decode(b\"aGk\", url = true))\n",
      &[],
    );
    assert!(t.diagnostics.bundle.items.is_empty(), "{out}");
    let (_, out) = check(
      "use base64::{ encode }\nprint(encode(5))\nprint(encode([1, 2]))\n",
      &[],
    );
    assert_eq!(out.matches("expected `string | bytes`").count(), 2, "{out}");
  }

  #[test]
  fn dates_take_what_they_say() {
    let (t, out) = check(
      "use time::{ now, monotonic, DateTime, TimeError }\nlet d = DateTime::local(now())\nlet y: i32 = d.year\nlet ms: f64 = d.ms\nlet text: string = d.format(\"%Y\") + d.to_iso()\nlet m: f64 = monotonic()\nlet r: Result<DateTime, TimeError> = DateTime::parse(\"2026-12-16\")\nprint(y + d.to_utc().offset + d.in_offset(60).offset)\nprint(ms + m)\nprint(text)\nprint(r)\nprint(DateTime::of(2026, 1, 2, hour = 3))\n",
      &[],
    );
    assert!(t.diagnostics.bundle.items.is_empty(), "{out}");
    // A standard library type's function is named as it's called.
    let (_, out) = check(
      "use time::{ DateTime }\nprint(DateTime::utc(\"now\"))\nprint(DateTime::at(0, 1.5))\n",
      &[],
    );
    assert!(out.contains("`DateTime::utc`'s `ms` parameter"), "{out}");
    assert!(out.contains("`DateTime::at`'s `offset` parameter"), "{out}");
  }

  /// Nothing of a hidden value is known but its type, where the same value as it's written is.
  #[test]
  fn what_is_hidden_is_not_known() {
    let known = |value: &str| {
      let main =
        format!("use bench::{{ hidden }}\nf double(n) = n * 2\nlet x = {value}\nprint(x)\n");
      let (t, out) = check(&main, &[]);
      assert!(t.diagnostics.bundle.items.is_empty(), "{out}");
      let made = t.ty_db.definition_expr("x").expect("x is defined").ty();
      made.has_value()
    };
    for value in [
      "2",
      "double(2)",
      "\"a b\".split(\" \")",
      "[3, 1, 2].sort()",
      "(1, true)",
    ] {
      assert!(known(value), "{value}");
      assert!(!known(&format!("hidden({value})")), "hidden({value})");
    }
    for value in [
      "double(hidden(2))",
      "hidden(\"a b\").split(\" \")",
      "hidden([3, 1, 2]).sort()",
      "hidden([3, 1, 2]).length()",
      "hidden({ a: 1 }).a",
    ] {
      assert!(!known(value), "{value}");
    }
  }

  /// Which variant a hidden enum is isn't known either: every case of a `match` may be the one.
  #[test]
  fn a_hidden_variant_may_be_any() {
    let main = |value: &str| {
      format!(
        "use bench::{{ hidden }}\nprint(match {value} {{ Option::Some(n) => n, Option::None => 0 }})\n"
      )
    };
    let (_, out) = check(&main("Option::Some(3)"), &[]);
    assert!(out.contains("unreachable"), "{out}");
    for value in ["hidden(Option::Some(3))", "hidden([Option::Some(3)])[0]"] {
      let (_, out) = check(&main(value), &[]);
      assert_eq!(out, "", "{value}");
    }
  }

  /// A benchmark the compiler works out ahead of time has a warning, where its body is written.
  #[test]
  fn a_benchmark_of_known_work_is_warned_about() {
    let warned = |body: &str| {
      let main = format!(
        "use bench::{{ case, group, hidden }}\nuse time::{{ sleep }}\nf fib(n) = if n < 2 {{ n }} else {{ fib(n - 1) + fib(n - 2) }}\nlet xs = [3, 1, 2]\nlet unknown = hidden(4)\ngroup(\"g\", f() {{ case(\"a\", {body}) }})\n"
      );
      let (t, out) = check(&main, &[]);
      let codes: Vec<_> = t
        .diagnostics
        .bundle
        .items
        .iter()
        .map(|d| d.code.as_str())
        .collect();
      assert!(codes.iter().all(|c| *c == "bench::known"), "{body}: {out}");
      codes.len()
    };
    for body in [
      "f() = 1",
      "f() { [3, 1, 2].sort() }",
      "f() = xs.sort()",
      "f() { let n = 2\n n * 3 }",
    ] {
      assert_eq!(warned(body), 1, "{body}");
    }
    for body in [
      "f() = hidden(xs).sort()",
      "f() = unknown * 2",
      "f() = (1, unknown)",
      "f() { print(1) }",
      "f() { print(1)\n 2 }",
      "f() { sleep(1).await }",
      "f() {}",
    ] {
      assert_eq!(warned(body), 0, "{body}");
    }
  }

  #[test]
  fn random_takes_what_it_says() {
    let (t, out) = check(
      "use random::{ bytes, uuid, int, float, choice, shuffle }\nlet n: i32 = int(1, 7)\nlet x: f64 = float()\nlet s: string = uuid()\nprint(n + bytes(4).length())\nprint(x)\nprint(s)\nprint(choice([\"a\"]))\nprint(shuffle([1, 2]))\n",
      &[],
    );
    assert!(t.diagnostics.bundle.items.is_empty(), "{out}");
    let (_, out) = check(
      "use random::{ bytes, int, choice, shuffle }\nprint(int(1.5, 2))\nprint(bytes(\"4\").length())\nprint(choice(5))\nprint(shuffle(\"abc\"))\n",
      &[],
    );
    assert_eq!(out.matches("this argument doesn't fit").count(), 4, "{out}");
  }

  #[test]
  fn a_regex_literal_needs_no_use() {
    // The literal links the `regex` module, and its type's methods come with it.
    let (t, out) = check(
      "let words = re\"\\w+\".find_all(\"a b\")\nprint(words.length())\n",
      &[],
    );
    assert!(t.diagnostics.bundle.items.is_empty(), "{out}");
    // Naming its type is an import, as for any module's.
    let (t, out) = check(
      "use regex::{ Regex }\nf count(r: Regex, s: string) = r.find_all(s).length()\nprint(count(re\"x\", \"xax\"))\n",
      &[],
    );
    assert!(t.diagnostics.bundle.items.is_empty(), "{out}");
  }

  #[test]
  fn a_regex_literal_that_doesnt_compile_is_reported_where_it_breaks() {
    let (_, out) = check("let r = re\"ab(c[d-a]\"\nprint(r.is_match(\"x\"))\n", &[]);
    insta::assert_snapshot!(out);
  }

  #[test]
  fn regex_compile_is_a_function_of_the_type() {
    let (_, out) = check(
      "use regex::{ Regex }\nmatch Regex::compile(\"a+\") {\n  Result::Ok(value) => print(value.is_match(\"caat\")),\n  Result::Err(error) => print(error.message()),\n}\n",
      &[],
    );
    assert!(!out.contains("error"), "{out}");
    // Only a standard library type has one.
    let (_, out) = check(
      "struct Regex { x: number }\nprint(Regex::compile(\"a\"))\n",
      &[],
    );
    assert!(out.contains("error"), "{out}");
  }

  #[test]
  fn a_trait_method_needs_its_trait_in_scope() {
    let (_, out) = check(
      "print((4).double())\n",
      &[
        ("lib/double.ds", DOUBLE),
        ("lib/uses.ds", "use root::lib::double::{ Double }\n"),
      ],
    );
    // Linked only through another module: `Double` isn't imported here.
    let (_, out_linked) = check(
      "use root::lib::uses::{ x }\nprint((4).double() + x)\n",
      &[
        ("lib/double.ds", DOUBLE),
        (
          "lib/uses.ds",
          "use root::lib::double::{ Double }\npub let x = 1\n",
        ),
      ],
    );
    // With no module giving it at all, it's simply missing.
    assert!(out.contains("type::unknown_field"), "{out}");
    insta::assert_snapshot!(out_linked);
  }

  #[test]
  fn an_imported_trait_brings_its_methods() {
    let (tycheck, out) = check(
      "use root::lib::double::{ Double }\n(4).double()\n",
      &[("lib/double.ds", DOUBLE)],
    );
    assert_eq!(out, "");
    assert_eq!(last_value(&tycheck), "8");
  }

  #[test]
  fn a_module_uses_its_own_traits_methods() {
    // `twice` calls `double` in its own module, where `Double` is in scope; the program
    // needn't import it.
    let module = format!("{DOUBLE}pub f twice(n: number) = n.double().double()\n");
    let (tycheck, out) = check(
      "use root::lib::double::{ twice }\ntwice(3)\n",
      &[("lib/double.ds", &module)],
    );
    assert_eq!(out, "");
    assert_eq!(last_value(&tycheck), "12");
  }

  #[test]
  fn an_impl_in_another_module_counts_where_its_trait_is_imported() {
    let more = "use root::lib::double::{ Double }\npub trait Half { f half(self); }\nimpl Double for string { f double(self) = self + self }\n";
    let (tycheck, out) = check(
      "use root::lib::double::{ Double }\nuse root::lib::more::{ Half }\n\"ab\".double()\n",
      &[("lib/double.ds", DOUBLE), ("lib/more.ds", more)],
    );
    assert_eq!(out, "");
    assert_eq!(last_value(&tycheck), "'abab'");
  }

  #[test]
  fn methods_of_the_same_name_from_two_traits_in_scope_clash() {
    let twice = "use root::lib::double::{ Double }\npub trait Twice { f double(self); }\nimpl Twice for number { f double(self) = self * 3 }\n";
    let (_, out) = check(
      "use root::lib::double::{ Double }\nuse root::lib::twice::{ Twice }\nprint((4).double())\n",
      &[("lib/double.ds", DOUBLE), ("lib/twice.ds", twice)],
    );
    insta::assert_snapshot!(out);
    // With only one of them imported (`Double` is linked, through `twice`), there's no
    // clash.
    let (tycheck, out) = check(
      "use root::lib::twice::{ Twice }\n(4).double()\n",
      &[("lib/double.ds", DOUBLE), ("lib/twice.ds", twice)],
    );
    assert_eq!(out, "");
    assert_eq!(last_value(&tycheck), "12");
  }

  #[test]
  fn an_enums_methods_need_their_trait_in_scope() {
    let shapes = "pub enum Shape { Circle { r: number }, Square { side: number } }\npub trait Area { f area(self): number; }\nimpl Area for Shape {\n  f area(self) = match self {\n    Shape::Circle { r } => r * r * 3,\n    Shape::Square { side } => side * side,\n  }\n}\n";
    let (_, out) = check(
      "use root::lib::shapes::{ Shape }\nf area_of(s: Shape) = s.area()\nprint(area_of(Shape::Circle { r: 1 }))\n",
      &[("lib/shapes.ds", shapes)],
    );
    assert!(out.contains("type::trait_not_in_scope"), "{out}");
    assert!(out.contains("use root::lib::shapes::{ Area }"), "{out}");
  }

  #[test]
  fn a_module_can_use_another_module() {
    let units = "pub let cm_per_inch = 2.54\n";
    let shapes = "use root::lib::units::{ cm_per_inch }\npub f inches(cm) = cm / cm_per_inch\n";
    let (tycheck, out) = check(
      "use root::lib::shapes::{ inches }\ninches(25.4)\n",
      &[("lib/units.ds", units), ("lib/shapes.ds", shapes)],
    );
    assert_eq!(out, "");
    assert_eq!(last_value(&tycheck), "10");
  }

  #[test]
  fn a_modules_own_mistakes_are_reported_against_it() {
    let dir = tempfile::tempdir().expect("temp dir");
    let main_path = dir.path().join("main.ds");
    fs::write(&main_path, "use broken::{ two }\nprint(two)\n").unwrap();
    fs::write(
      dir.path().join("broken.ds"),
      "pub let two = 1 + \"a\" * 2\n",
    )
    .unwrap();
    let Err(e) = load_module_tree(&main_path, None, None) else {
      panic!("a module with a mistake doesn't load");
    };
    assert!(e.contains("broken.ds:1:"), "{e}");
  }

  #[test]
  fn standard_library_modules_link_too() {
    let (tycheck, out) = check("use math::{ pi }\npi * 2\n", &[]);
    assert_eq!(out, "");
    assert_eq!(last_value(&tycheck), "6.283185307179586");
    let (_, out) = check_for(
      "use file::{ read }\nlet text = read(\"notes.txt\").await\nprint(text)\n",
      &[],
      duckstruct_std::Backend::Llvm,
    );
    assert_eq!(out, "");
  }

  /// `sqlite` gives its error type without importing it, checks what's passed as a
  /// parameter, keeps a `Db`'s handle to itself, and needs a native build.
  #[test]
  fn sqlite_checks_its_callers() {
    let llvm = duckstruct_std::Backend::Llvm;
    let program = |rest: &str| {
      format!(
        "use sqlite::{{ open }}\nf go(): Result<number, SqliteError> = {{\n  let db = open(\"a.db\")?\n  {}\n}}\n",
        rest
      )
    };
    let good = "db.run(\"select ?, ?, ?\", [1, \"a\", Option::None])?.changes";
    let (_, out) = check_for(&program(good), &[], llvm);
    assert_eq!(out, "");
    let (_, out) = check_for(
      &program("db.run(\"select ?\", [{ a: 1 }])?.changes"),
      &[],
      llvm,
    );
    assert!(out.contains("error[type::argument]"), "{}", out);
    let (_, out) = check_for(&program("db.handle"), &[], llvm);
    assert!(out.contains("error["), "{}", out);
    let (_, out) = check(&program(good), &[]);
    assert!(out.contains("module::native_only"), "{}", out);
  }

  /// A module's struct can be built with nothing but its defaults elsewhere, and they can
  /// use what's private to it.
  #[test]
  fn defaults_use_their_own_modules_items() {
    let main = "use pond::{ Pond }\nlet depth = \"mine\"\nlet n: number = Pond {}.depth\n";
    let pond = "let depth = 3\npub struct Pond { depth: number = depth }\n";
    let (_, out) = check(main, &[("src/pond.ds", pond)]);
    assert_eq!(out, "");
  }

  /// So do a function's and a method's, called by an imported name or a path, with names
  /// and without.
  #[test]
  fn parameter_defaults_use_their_own_modules_items() {
    let pond = "let depth = 3\npub f dig(to: number = depth, by = twice(depth)): number = to + by\nf twice(n) = n * 2\npub struct Pond { at: number }\npub trait Dig { f dug(self, to: number = depth): number }\nimpl Dig for Pond { f dug(self, to) = self.at + to }\n";
    let files = [("src/pond.ds", pond)];
    let main = "use pond::{ dig, Pond, Dig }\nlet depth = \"mine\"\nlet a: number = dig() + dig(by=1) + pond::dig(to=1)\nlet b: number = Pond { at: 1 }.dug() + Pond { at: 1 }.dug(to=2)\n";
    let (_, out) = check(main, &files);
    assert_eq!(out, "");
    let (_, out) = check("use pond::{ dig }\ndig(of=1)\n", &files);
    assert!(out.contains("`dig` has no parameter `of`"), "{}", out);
  }

  /// `Duck::from_row(row)` is written for a struct whose fields are what columns hold,
  /// wherever it's declared, and brings in `sqlite` without a `use`.
  #[test]
  fn from_row_reads_structs_of_columns() {
    let llvm = duckstruct_std::Backend::Llvm;
    let main = "use ducks::{ Duck }\nuse sqlite::{ Row }\nf name(row: Row): Result<string, SqliteError> = {\n  let d = Duck::from_row(row)?\n  d.name\n}\n";
    let ducks = "pub struct Duck { id: number, name: string, nick: Option<string> }\n";
    let (_, out) = check_for(main, &[("src/ducks.ds", ducks)], llvm);
    assert_eq!(out, "");
    // Its result is checked as the struct's.
    let wrong = main.replace("d.name", "d.id");
    let (_, out) = check_for(&wrong, &[("src/ducks.ds", ducks)], llvm);
    assert!(out.contains("error["), "{}", out);
    // Without a `use`, natively, and not for JavaScript.
    let bare = "struct N { n: number }\nlet read = N::from_row\n";
    let (_, out) = check_for(bare, &[], llvm);
    assert_eq!(out, "");
    let (_, out) = check(bare, &[]);
    assert!(out.contains("module::native_only"), "{}", out);
    assert!(out.contains("N::from_row"), "{}", out);
  }

  /// `Duck::to_table(ducks)` and `Duck::from_table(table)` are written for a struct wherever it's
  /// declared, and bring in `dataframe` without a `use`.
  #[test]
  fn structs_go_in_tables_and_come_back() {
    let main = "use ducks::{ Duck }\nuse dataframe::{ DataFrame }\nf name(table: DataFrame): Result<string, DataFrameError> = Duck::from_table(table)?[0].name\n";
    let main = main.replace("{ DataFrame }", "{ DataFrame, DataFrameError }");
    let ducks = "pub struct Duck { id: i32, name: string, nick: Option<string> }\n";
    let (_, out) = check(&main, &[("src/ducks.ds", ducks)]);
    assert_eq!(out, "");
    // Its result is checked as the struct's.
    let wrong = main.replace("[0].name", "[0].id");
    let (_, out) = check(&wrong, &[("src/ducks.ds", ducks)]);
    assert!(out.contains("error["), "{}", out);
    let bare = "struct N { n: number }\nlet t = N::to_table([N { n: 1 }])\nprint(t)\n";
    let (_, out) = check(bare, &[]);
    assert_eq!(out, "");
    let cases = [
      ("struct T { n: u64 }", "no column holds field `n` of `T`"),
      ("struct T { n: [f64] }", "no column holds field `n` of `T`"),
      (
        "struct T { n: Option<Option<f64>> }",
        "no column holds field `n` of `T`",
      ),
      (
        "struct T { n: number | string }",
        "no column holds field `n` of `T`",
      ),
      ("enum T { A, B }", "`T` isn't a struct"),
      ("struct T<A> { a: A }", "`T` has type parameters"),
      ("struct T {}", "`T` has no fields to make columns of"),
    ];
    for (decl, why) in cases {
      for method in ["to_table", "from_table"] {
        let (_, out) = check(&format!("{decl}\nlet made = T::{method}\n"), &[]);
        let title = "error[type::table]: `T` can't be kept in a table";
        assert!(out.contains(title), "{}", out);
        assert!(out.contains(why), "{}", out);
        assert_eq!(out.matches("error[").count(), 1, "{}", out);
      }
    }
  }

  #[test]
  fn from_row_says_why_a_type_cant_be_read() {
    let cases = [
      (
        "struct T { id: number, at: { x: number } }",
        "field `at` of `T` isn't a type a column holds",
      ),
      (
        "struct T { tags: [string] }",
        "field `tags` of `T` isn't a type a column holds",
      ),
      (
        "struct T { n: Option<Option<number>> }",
        "field `n` of `T` isn't a type a column holds",
      ),
      (
        "struct T { n: number | string }",
        "field `n` of `T` isn't a type a column holds",
      ),
      ("enum T { A, B }", "`T` isn't a struct"),
      ("struct T<A> { a: A }", "`T` has type parameters"),
    ];
    for (decl, why) in cases {
      let main = format!("{}\nlet read = T::from_row\n", decl);
      let (_, out) = check_for(&main, &[], duckstruct_std::Backend::Llvm);
      assert!(
        out.contains("error[type::from_row]: `T` can't be read from a row"),
        "{}",
        out
      );
      assert!(out.contains(why), "{}", out);
      assert_eq!(out.matches("error[").count(), 1, "{}", out);
    }
  }

  /// Nothing goes on during a `sync` call in JavaScript, so it can't be given a task that's
  /// already running. One made in its arguments is fine, and natively both are.
  #[test]
  fn sync_cannot_be_given_a_running_task_on_javascript() {
    let start = "use time::{ sleep }\nf later(n: number) = { sleep(1).await; n }\n\
      struct Held { job: Task<number> }\nf opens(h: Held) = h.job.await\n\
      f waits(t: Task<number>) = t.await\nf sum(ts: [Task<number>]) = { let [a] = ts.await; a }\n\
      let t = later(1)\nlet h = Held { job: later(2) }\n";
    for refused in [
      "sync waits(t)",
      "sync sum([t])",
      "sync sum([later(1), t])",
      "sync opens(h)",
      "sync opens(Held { job: t })",
      "sync waits(h.job)",
      "sync waits(if t.await == 1 { t } else { later(1) })",
    ] {
      let program = format!("{start}print({refused})\n");
      let (_, out) = check(&program, &[]);
      assert!(
        out.contains("error[type::sync]: `sync` can't wait for a task that's already running"),
        "{refused}: {out}"
      );
      assert_eq!(out.matches("error[").count(), 1, "{refused}: {out}");
      let (_, out) = check_for(&program, &[], duckstruct_std::Backend::Llvm);
      assert!(!out.contains("error["), "{refused}: {out}");
    }
    for fine in [
      "sync waits(later(1))",
      "sync sum([later(1)])",
      "sync opens(Held { job: later(1) })",
      "sync waits(later(t.await))",
      "sync later(h.job.await)",
    ] {
      let (_, out) = check(&format!("{start}print({fine})\n"), &[]);
      assert!(!out.contains("error["), "{fine}: {out}");
    }
    // In a function, it's the one it was given.
    let inside = format!("{start}f g(x: Task<number>) = sync waits(x)\nprint(g(t))\n");
    let (_, out) = check(&inside, &[]);
    assert_eq!(out.matches("error[type::sync]").count(), 1, "{out}");
  }

  /// `http`'s `after`: a function of the request and the response, giving a response in any
  /// of a handler's shapes. Anything else is an error where it's given.
  #[test]
  fn http_after_takes_what_it_says() {
    let llvm = duckstruct_std::Backend::Llvm;
    let (t, out) = check_for(
      r#"use http::{ Server, Request, Response, text }
use time::{ monotonic, sleep }
use file::{ read }
f plain(req: Request, res: Response): Response = res.set_header("x-a", "1")
f waits(req: Request, res: Response): Task<Response> = { await sleep(1); res }
f fails(req: Request, res: Response) = { let t = read("x").await?; res.with_header("x-t", t) }
f timed(req: Request, res: Response): Response = { let ms: f64 = monotonic() - req.received; res }
let s = Server {}.get("/", f(req: Request) = text(200, "hi")).after(plain).after(waits).after(fails).after(timed)
let r: Result<Response, Error> = s.handler()(Request { method: "GET", target: "/", path: "/", query: [], headers: [], body: b"", params: [], remote: "t" }).await
print(r)
"#,
      &[],
      llvm,
    );
    assert!(t.diagnostics.bundle.items.is_empty(), "{out}");
    let (_, out) = check_for(
      r#"use http::{ Server, Request, Response, text }
let a = Server {}.after(f(req: Request) = text(200, "one parameter"))
let b = Server {}.after(f(req: Request, res: Response) = "not a response")
"#,
      &[],
      llvm,
    );
    assert_eq!(out.matches("error[").count(), 2, "{out}");
    assert!(out.contains("`after`'s `finish` parameter"), "{out}");
  }

  /// `url` and `mime`: what each function and method takes and gives, on both backends.
  #[test]
  fn url_and_mime_take_what_they_say() {
    let program = r#"use url::{ parse, join, encode, decode, parse_query, encode_query, Url, UrlError }
use mime
f parts(u: Url): string = u.scheme + u.user + u.password + u.host + u.path + u.query + u.fragment + u.to_string()
f joined(base: Url, link: string): Result<string, UrlError> = { let u = join(base, link)?; parts(u) }
let u: Result<Url, UrlError> = parse("https://example.com/a?b=1")
let port: Option<number> = match u { Result::Ok(value) => value.port, Result::Err(error) => Option::None }
let pairs: [Pair] = parse_query("a=1") + (match u { Result::Ok(value) => value.query_pairs(), Result::Err(error) => [] })
let text: string = encode("a b") + decode("a%20b") + encode_query(pairs)
let t: Option<string> = mime::type_of("a.png")
let m: Result<mime::MediaType, mime::MimeError> = mime::parse("text/html; charset=utf-8")
let ms: Result<[mime::MediaType], mime::MimeError> = mime::parse_list("text/html, */*")
let charset: Option<string> = match m { Result::Ok(value) => value.param("charset"), Result::Err(error) => Option::None }
let kind: string = match m { Result::Ok(value) => value.kind + value.to_string(), Result::Err(error) => error.message() }
print(port)
print(text)
print(t)
print(ms)
print(charset)
print(kind)
print(match u { Result::Ok(value) => joined(value, "../c"), Result::Err(error) => Result::Err(error) })
"#;
    for backend in [duckstruct_std::Backend::Js, duckstruct_std::Backend::Llvm] {
      let (t, out) = check_for(program, &[], backend);
      assert!(t.diagnostics.bundle.items.is_empty(), "{backend:?}: {out}");
    }
    let (_, out) = check(
      "use url::{ parse, encode_query }\nuse mime\nprint(parse(5))\nprint(encode_query([\"a=1\"]))\nprint(mime::type_of(b\"a.png\"))\n",
      &[],
    );
    assert_eq!(out.matches("error[").count(), 3, "{out}");
  }

  /// `http`'s `Pair` is `url`'s: what one gives, the other takes.
  #[test]
  fn http_and_url_share_pair() {
    let (t, out) = check_for(
      r#"use http::{ Pair, Request }
use url::{ encode_query, parse_query }
let mine: [Pair] = parse_query("a=1&b=2")
let req = Request { method: "GET", target: "/", path: "/", query: mine, headers: [], body: b"", params: [], remote: "t" }
print(encode_query(req.query) + encode_query([Pair { name: "c", value: "3" }]))
"#,
      &[],
      duckstruct_std::Backend::Llvm,
    );
    assert!(t.diagnostics.bundle.items.is_empty(), "{out}");
  }

  /// `file`'s open files: what `open` and each method take and give.
  #[test]
  fn open_files_take_what_they_say() {
    let llvm = duckstruct_std::Backend::Llvm;
    let (t, out) = check_for(
      r#"use file::{ open, File, OpenMode, SeekFrom }
f use_it(h: File): Task<Result<number, FileError>> = {
  let some: Option<bytes> = h.read(10).await?
  let line: Option<string> = h.read_line().await?
  let rest: bytes = h.read_to_end().await?
  let written: number = h.write(b"x").await? + h.write_text("y").await? + h.write_at(0, b"z").await?
  let at: bytes = h.read_at(0, 5).await?
  let moved: number = h.seek(0 - 1, SeekFrom::End).await? + h.position().await? + h.size().await?
  let done: boolean = h.truncate(0).await? && h.sync_to_disk().await? && h.lock().await?
  let got: boolean = h.try_lock(shared=true).await? && h.unlock().await?
  let closed: boolean = h.close()
  print(some)
  print(line)
  print(rest.length() + at.length())
  print(done && got && closed)
  written + moved
}
let opened: Result<File, FileError> = open("data.bin", mode=OpenMode::Update, permissions="600").await
match opened {
  Result::Ok(value) => print(use_it(value).await),
  Result::Err(error) => print(error.message()),
}
"#,
      &[],
      llvm,
    );
    assert!(t.diagnostics.bundle.items.is_empty(), "{out}");
    let (_, out) = check_for(
      r#"use file::{ open, OpenMode, SeekFrom }
let a = open("x", mode="r")
let b = open("x", mode=OpenMode::Read).await
match b {
  Result::Ok(value) => {
    let _ = value.write("text")
    let _ = value.seek(1, from=OpenMode::Read)
  },
  Result::Err(error) => print(error.message()),
}
"#,
      &[],
      llvm,
    );
    assert_eq!(out.matches("error[").count(), 3, "{out}");
    assert!(!out.contains("std::file"), "{out}");
  }

  /// `os`'s `cwd` and `chdir` give a `FileError`, which a program that uses `os` and not
  /// `file` has too.
  #[test]
  fn cwd_and_chdir_take_what_they_say() {
    let llvm = duckstruct_std::Backend::Llvm;
    let (t, out) = check_for(
      r#"use os::{ cwd, chdir }
let here: Result<string, FileError> = cwd()
let there: Result<string, FileError> = chdir("/tmp")
print(match there { Result::Ok(value) => value, Result::Err(error) => error.message() })
print(here)
"#,
      &[],
      llvm,
    );
    assert!(t.diagnostics.bundle.items.is_empty(), "{out}");
    let (_, out) = check_for("use os::{ chdir }\nprint(chdir(5))\n", &[], llvm);
    assert!(out.contains("`chdir`'s `path` parameter"), "{out}");
    assert_eq!(out.matches("error[").count(), 1, "{out}");
  }

  /// `os`'s signals: a handler is a function of a `Signal`, and gives anything or a task of
  /// it; `until_signal` gives the task's value or the signal. A wrong argument is an error
  /// where it's given, not in `os`.
  #[test]
  fn signals_take_what_they_say() {
    let llvm = duckstruct_std::Backend::Llvm;
    let (t, out) = check_for(
      r#"use os::{ on_signal, ignore_signal, reset_signal, until_signal, exit_by, spawn, Signal }
use time::{ sleep }
f later(n: number) = { await sleep(n); n }
on_signal(Signal::Int, f(s: Signal) = print("int"))
on_signal(Signal::Term, f(s: Signal) = { await sleep(1); 2 })
on_signal(Signal::Hup, f(s) = s == Signal::Hup)
ignore_signal(Signal::Usr1)
reset_signal(Signal::Usr1)
let r: Result<number, Signal> = await until_signal([Signal::Int], later(1))
print(r)
match spawn("sleep", ["1"]) {
  Result::Ok(value) => { let b: boolean = value.signal(Signal::Term); print(b) },
  Result::Err(error) => print(error.message()),
}
let ended: boolean = match r { Result::Ok(value) => exit_by(Signal::Int), Result::Err(error) => false }
"#,
      &[],
      llvm,
    );
    assert!(t.diagnostics.bundle.items.is_empty(), "{out}");
    let (_, out) = check_for(
      r#"use os::{ on_signal, until_signal, Signal }
on_signal("INT", f(s: Signal) = 1)
on_signal(Signal::Int, 5)
let r = until_signal([2], 3)
"#,
      &[],
      llvm,
    );
    assert_eq!(out.matches("error[type::argument]").count(), 4, "{out}");
    assert_eq!(out.matches("error[").count(), 4, "{out}");
    for wanted in [
      "expected `Signal`",
      "expected `f(Signal): _`",
      "expected `[Signal]`",
    ] {
      assert!(out.contains(wanted), "{wanted}: {out}");
    }
  }

  /// `os`'s `eprint`, `stdout()` and `stderr()` take what `print` takes: anything but bytes,
  /// which is an error where they're called, not in `os`.
  #[test]
  fn os_writers_take_what_print_takes() {
    let llvm = duckstruct_std::Backend::Llvm;
    let (_, out) = check_for(
      "use os::{ eprint, stdout, stderr }\n\
       struct P { x: number }\n\
       eprint(\"a\")\neprint(1)\neprint(true)\neprint(P { x: 1 })\neprint([\"a\": 1])\n\
       stdout().write(\"> \")\nstdout().print(2)\nstderr().write([1, 2])\n\
       stderr().print(if 1 > 0 { \"a\" } else { 3 })\n",
      &[],
      llvm,
    );
    assert!(!out.contains("error["), "{out}");
    let (_, out) = check_for(
      "use os::{ eprint, stdout, stderr }\n\
       eprint(b\"a\")\nstdout().write(b\"b\")\nstderr().print(b\"c\")\nprint(\"fine\")\n",
      &[],
      llvm,
    );
    assert_eq!(out.matches("error[type::print_bytes]").count(), 3, "{out}");
    assert_eq!(out.matches("error[").count(), 3, "{out}");
    for at in ["src/main.ds:2:", "src/main.ds:3:", "src/main.ds:4:"] {
      assert!(out.contains(at), "{at}: {out}");
    }
    assert!(
      out.contains("`eprint`, `print` and `write` don't write bytes"),
      "{out}"
    );
  }

  /// A channel says what it carries where it's kept (docs/design/channels.md): a `let`
  /// without a type is an error, and one of another type is refused where it's passed.
  #[test]
  fn channels_say_what_they_carry() {
    let (_, out) = check("use task::{ channel }\nlet ch = channel()\n", &[]);
    assert!(
      out.contains("error[type::channel]: `ch` doesn't say what its channel carries"),
      "{}",
      out
    );
    assert!(
      out.contains("`let ch: Channel<string> = channel()`"),
      "{}",
      out
    );
    let fine = "use task::{ channel }\nstruct Job { events: Channel<string> }\n\
      let ch: Channel<number> = channel()\nlet job = Job { events: channel() }\n\
      f take(given: Channel<string>) = given.length()\nlet n = take(channel())\n\
      let sent = ch.send(1)\n";
    let (_, out) = check(fine, &[]);
    assert!(!out.contains("error"), "{}", out);
    let wrong = "use task::{ channel }\nf take(given: Channel<string>) = given.length()\n\
      let ch: Channel<number> = channel()\nlet n = take(ch)\nlet sent = ch.send(\"a\")\n";
    let (_, out) = check(wrong, &[]);
    assert!(out.contains("error[type::argument]"), "{}", out);
    assert!(out.contains("Channel<number>"), "{}", out);
  }

  /// A group's block has to say what its group's errors are: one whose parameter is learned
  /// from its uses gets help writing it.
  #[test]
  fn a_group_block_says_its_parameter() {
    let main = "use task::{ group, Group }\nuse time::{ sleep }\n\
      struct Problem { why: string }\n\
      f work(): Task<Result<string, Problem>> = { sleep(1).await; Result::Ok(\"w\") }\n\
      let unsaid = group(f(g) { g.start(work()); 1 })\n\
      let said = group(f(g: Group<Problem>) { g.start(work()); 1 })\n";
    let (_, out) = check(main, &[]);
    assert!(out.contains("error[type::argument]"), "{}", out);
    assert!(
      out.contains("help: say what `g` is, as its uses don't: `f(g: Group<...>) ...`"),
      "{}",
      out
    );
    assert_eq!(out.matches("error[").count(), 1, "{}", out);
  }

  /// JavaScript runs in the browser: a module that needs the system is an error there,
  /// where the program uses it, or at its `use` of the module of its own that does.
  #[test]
  fn native_only_modules_are_refused_on_javascript() {
    let (_, out) = check(
      "use file::{ read }\nlet text = read(\"notes.txt\").await\n",
      &[],
    );
    assert!(
      out.contains("error[module::native_only]: `file` can't be compiled to JavaScript"),
      "{}",
      out
    );
    let store = (
      "src/store.ds",
      "use file::{ read }\npub f load() = read(\"notes.txt\")\n",
    );
    let (_, out) = check("use store::{ load }\nlet text = load().await\n", &[store]);
    assert!(
      out.contains("`file`, which `store` uses, can't be compiled to JavaScript"),
      "{}",
      out
    );
    let (_, out) = check_for(
      "use store::{ load }\nlet text = load().await\n",
      &[store],
      duckstruct_std::Backend::Llvm,
    );
    assert_eq!(out, "");
    let (_, out) = check("use math::{ pi }\nuse json::{ parse }\nprint(pi)\n", &[]);
    assert!(!out.contains("native_only"), "{}", out);
  }

  /// `simd`'s vectors are what operators take two of, of one type, whatever a program calls it. What they don't take is
  /// said of the type, never of what `simd` has in it.
  #[test]
  fn operators_take_two_vectors_of_one_type() {
    let check = |rest: &str| {
      let main = format!(
        "use simd::{{ f32x4, f32x8 as V, f64x2 }}\nlet v = f32x4::splat(1)\nlet w = V::splat(2)\n{rest}\n"
      );
      check_for(&main, &[], duckstruct_std::Backend::Llvm).1
    };
    let fine = "let a: f32x4 = v + v * f32x4::splat(3) - -v / v\nlet b: V = w + w\n\
      let c: boolean = v == v && w != w\nlet d: f32 = v.sum() + w.at(1)\nlet e: [f32] = v.store([1, 2, 3, 4], 0)\n\
      let x: f64 = f64x2::load([1, 2], 0).sum() + 0.1f64";
    assert_eq!(check(fine), "");

    let two = "help: make a vector of the number: `f32x4::splat(...)`";
    for (wrong, said) in [
      (
        "let a = v + w",
        "cannot add an `f32x8` to an `f32x4`|`+` takes two vectors of one type",
      ),
      (
        "let a = v * 2",
        &format!("cannot multiply an `f32x4` by a `number`|{two}"),
      ),
      (
        "let a = 2 / v",
        &format!("cannot divide a `number` by an `f32x4`|{two}"),
      ),
      ("let a = v % v", "cannot take the remainder of an `f32x4`"),
      (
        "impl Rem for f32x4 { f rem(self, other) = other }",
        "cannot implement `Rem` for `f32x4`|`f32x4` is a built-in type",
      ),
      ("let a = v < v", "an `f32x4`"),
      ("let a = !v", "cannot apply `!` to an `f32x4`"),
      ("let a = v && true", "expected `boolean`, found `f32x4`"),
      ("let a = \"${v}\"", "cannot put an `f32x4` in a string"),
      ("let a = if v { 1 } else { 2 }", "`f32x4`"),
      ("let a: V = v", "`f32x4`"),
      ("let a = f32x4 { numbers: [1, 2, 3, 4] }", "opaque"),
      ("let a = v.numbers", "opaque"),
      (
        "let a = f32x4::load([1f64, 2, 3, 4], 0)",
        "error[type::argument]",
      ),
      ("let a = f32x4::splat(\"1\")", "error[type::argument]"),
      ("let a = [v: 1]", "an `f32x4` can't be a map's key"),
      (
        "struct S { v: V }\nlet a = S::decode(\"{}\")",
        "`S` can't be read from JSON",
      ),
    ] {
      let out = check(wrong);
      assert_eq!(out.matches("error[").count(), 1, "{wrong}:\n{out}");
      for said in said.split('|') {
        assert!(out.contains(said), "{wrong}, not {said}:\n{out}");
      }
    }
  }

  /// Vectors of integers have operators that others don't, and none of `/`. Comparing gives masks, which have their own.
  #[test]
  fn operators_of_integers_and_masks() {
    let check = |rest: &str| {
      let main = format!(
        "use simd::{{ f32x4, f32x8, f64x4, i32x4, i32x8, u8x16, u32x4, mask4 }}\nlet v = i32x4::splat(1)\nlet u = u32x4::splat(1)\nlet x = f32x4::splat(1)\n\
         let m = v.less(v)\n{rest}\n"
      );
      check_for(&main, &[], duckstruct_std::Backend::Llvm).1
    };
    let fine = "let a: i32x4 = (v + v * v - -v) & ~v | v ^ v << 3 >> 1u8\nlet b: mask4 = m & ~m | m ^ x.same(x)\n\
      let c: i32x4 = m.choose(v, v)\nlet d: f32x4 = m.choose(x, v as f32x4)\nlet e: i32 = m.count() + v.sum()\n\
      let g: boolean = m.any() || m.all() || m.at(0) || m == m\nlet h: i32x8 = v.join(v)\nlet i: i32x4 = h.high()\n\
      let j: [u8] = u8x16::splat(1).store([0, 0], 0)\nlet k: bytes = u8x16::splat(1).store(b\"a\", 0)\n\
      let l: u8x16 = u8x16::load(b\"a\", 0).max(u8x16::load([1, 2], 0))\nlet n: f64x4 = x as f64x4\n\
      let o: [i32] = v.to_array()\nlet p: u32x4 = v.abs().wrapping_mul(v) as u32x4\n\
      f pick(m, a, b) = m.choose(a, b)\nlet q: f32x4 = pick(m, x, x)\nlet r: i32x4 = pick(m, v, v)";
    assert_eq!(check(fine), "");

    for (wrong, said) in [
      (
        "let a = v / v",
        "cannot divide an `i32x4` by an `i32x4`|no processor divides several integers at once|convert them to floats",
      ),
      ("let a = v < v", "`<` has one answer|`a.less(b)`"),
      ("let a = v & 1", "make a vector of the number: `i32x4::splat(...)`"),
      ("let a = x & x", "`&` takes vectors of integers"),
      ("let a = v & m", "cannot apply `&` to an `i32x4` and a `mask4`"),
      ("let a = x << 1", "`<<` takes a vector of integers, and one amount"),
      ("let a = v << v", "`<<` takes a vector of integers, and one amount"),
      ("let a = v << 32", "cannot shift by 32"),
      ("let a = u >> 1.5", "`>>` needs integers"),
      ("let a = -u", "cannot negate a `u32x4`"),
      ("let a = ~x", "cannot flip the bits of an `f32x4`"),
      ("let a = -m", "cannot negate a `mask4`"),
      ("let a = m + m", "cannot add a `mask4` to a `mask4`"),
      ("let a = !m", "cannot apply `!` to a `mask4`|`~` gives a mask"),
      ("let a = if m { 1 } else { 2 }", "expected `boolean`, found `mask4`"),
      (
        "let a = m & f32x8::splat(1).less(f32x8::splat(2))",
        "`&` takes two masks of one type",
      ),
      ("let a = m.choose(v, x)", "`b` parameter|expected `i32x4`, found `f32x4`"),
      ("let a = m.choose(1, 2)", "`a` parameter|found `number`"),
      (
        "let a = m.choose(f32x8::splat(1), f32x8::splat(1))",
        "`a` parameter|found `f32x8`",
      ),
      (
        "let a = v as f32x8",
        "cannot convert an `i32x4` to `f32x8`|one has 4 numbers and the other 8|`a.join(b)`",
      ),
      (
        "let a = f32x8::splat(1) as i32x4",
        "cannot convert an `f32x8` to `i32x4`|`low()` and `high()`",
      ),
      ("let a = 1 as f32x4", "cannot convert a `number` to `f32x4`|`f32x4::splat(...)`"),
      ("let a = v as f32", "cannot convert an `i32x4` to `f32`|`as f32x4`"),
      ("let a = v as mask4", "cannot convert to `mask4` with `as`"),
      ("let a = i32x4::of([1, 2, 3])", "`i32x4::of` takes 4 numbers, not 3"),
      ("let a = u8x16::load(\"a\", 0)", "expected `[u8] | bytes`, found `string`"),
      ("let a = u8x16::load([1.5], 0)", "expected `[u8]`"),
      ("let a = i32x4::load(b\"a\", 0)", "expected `[i32]`, found `bytes`"),
      ("let a = u8x16::splat(1).store(\"a\", 0)", "expected `[u8] | bytes`, found `string`"),
      ("let a = v.sqrt()", "error["),
      ("let a = [m: 1]", "a `mask4` can't be a map's key"),
      (
        "impl Add for mask4 { f add(self, other) = other }",
        "cannot implement `Add` for `mask4`",
      ),
    ] {
      let out = check(wrong);
      assert_eq!(out.matches("error[").count(), 1, "{wrong}:\n{out}");
      for said in said.split('|') {
        assert!(out.contains(said), "{wrong}, not {said}:\n{out}");
      }
    }
  }

  /// What `dot4`, `dot2`, `lookup`, `interleave` and `swizzle` take and give.
  #[test]
  fn products_and_places_of_vectors() {
    let check = |rest: &str| {
      let main = format!(
        "use os::{{ args }}\nuse simd::{{ f32x4, i8x16, i8x64, i16x8, i32x4, i32x16, u8x16, u8x32, u8x64 }}\nlet x = u8x16::splat(1)\n\
         let y = i8x16::splat(1)\nlet w = i16x8::splat(1)\nlet v = f32x4::splat(1)\nlet n = args().length() as i32\n{rest}\n"
      );
      check_for(&main, &[], duckstruct_std::Backend::Llvm).1
    };
    let fine = "let a: i32x4 = x.dot4(y) + w.dot2(w)\nlet b: i8x16 = y.lookup(x)\nlet c: i8x64 = y.lookup(u8x64::splat(1))\n\
      let d: u8x32 = x.lookup(x.interleave(x))\nlet e: f32x4 = v.swizzle([3, 3, 0, 1])\nlet back = [3, 2, 1, 0]\n\
      let g: f32x4 = v.swizzle(back)\nf turned(a) = a.swizzle([1, 0, 3, 2])\nlet h: i32x4 = turned(turned(a))\n\
      let i: i32x16 = u8x64::splat(1).dot4(c)\nf both(a, b) = a.interleave(b)\nlet j: u8x32 = both(x, x)";
    assert_eq!(check(fine), "");
    let known = "`swizzle` needs places that are known when the program is compiled";
    for (wrong, said) in [
      ("let a = x.dot4(x)", "expected `i8x16`, found `u8x16`"),
      ("let a = y.dot4(x)", "error["),
      ("let a = v.dot2(v)", "error["),
      (
        "let a = x.dot4(i8x64::splat(1))",
        "expected `i8x16`, found `i8x64`",
      ),
      ("let a = y.lookup(y)", "found `i8x16`"),
      ("let a = y.lookup(3)", "found `number`"),
      ("let a = u8x32::splat(1).lookup(x)", "error["),
      ("let a = x.interleave(y)", "expected `u8x16`, found `i8x16`"),
      (
        "let a = u8x64::splat(1).interleave(u8x64::splat(1))",
        "error[",
      ),
      (
        "let a = v.swizzle([1, 2, 3])",
        "`swizzle` takes 4 places, not 3|this array's length is 3",
      ),
      (
        "let a = v.swizzle([1, 2, 3, 4])",
        "`swizzle` has no place 4: they go from 0 to 3|one of these is 4",
      ),
      (
        "let a = v.swizzle([1, -2, 3, 0])",
        "`swizzle` has no place -2",
      ),
      (
        "let a = v.swizzle([1, n, 3, 0])",
        &format!("{known}|write them out"),
      ),
      ("let a = v.swizzle(for i in 0..4 { i + n })", known),
      (
        "let a = x.swizzle(for i in 0..16 { i + n })",
        &format!("{known}|`lookup` takes a vector of places"),
      ),
      ("let a = v.swizzle([1, 2, 3, 0.5])", "error[type::argument]"),
      ("let a = v.swizzle(\"1230\")", "error[type::argument]"),
    ] {
      let out = check(wrong);
      assert_eq!(out.matches("error[").count(), 1, "{wrong}:\n{out}");
      for said in said.split('|') {
        assert!(out.contains(said), "{wrong}, not {said}:\n{out}");
      }
    }
  }

  /// A parameter that says no type may be a vector, if all that's called on it is what one has.
  #[test]
  fn a_parameter_without_a_type_may_be_a_vector() {
    let check = |main: &str| check_for(main, &[], duckstruct_std::Backend::Llvm).1;
    let mean = "f mean(v, count) { let sum = v.sum(); ((v + v).sum() + sum) / count }\n";
    let used = "use simd::{ f32x4, f64x2 }\nprint(mean(f32x4::splat(1), 4f32))\nprint(mean(f64x2::splat(1), 2))\n";
    assert_eq!(check(&format!("{mean}{used}")), "");
    // One that isn't, by its other methods or as there are no vectors, is an object as before.
    let other = "use simd::{ f32x4 }\nf mean(v) { let sum = v.mean(); v + v }\nprint(f32x4::splat(1).sum())\n";
    assert!(
      check(other).contains("error[type::operand]"),
      "{}",
      check(other)
    );
    assert!(
      check(mean).contains("error[type::operand]"),
      "{}",
      check(mean)
    );
  }

  /// C functions can't be called from JavaScript: an `extern` block is an error there, in
  /// the program, or at its `use` of the module of its own that has one
  /// (docs/design/ffi.md).
  #[test]
  fn extern_blocks_are_refused_on_javascript() {
    let main = "extern \"c\" {\n  f strlen(s: string): u64\n}\nprint(strlen(\"a\"))\n";
    let (_, out) = check(main, &[]);
    assert!(
      out.contains("error[ffi::native_only]: C functions can't be called from JavaScript"),
      "{}",
      out
    );
    assert_eq!(out.matches("error[").count(), 1, "{}", out);
    let text = (
      "src/text.ds",
      "extern \"c\" {\n  f strlen(s: string): u64\n}\npub f size(s: string): u64 = strlen(s)\n",
    );
    let main = "use text::{ size }\nprint(size(\"a\"))\n";
    let (_, out) = check(main, &[text]);
    assert!(
      out.contains(
        "error[ffi::native_only]: `text` calls C functions, which can't be called from JavaScript"
      ),
      "{}",
      out
    );
    let (_, out) = check_for(main, &[text], duckstruct_std::Backend::Llvm);
    assert_eq!(out, "");
  }

  /// And the other way: what a page has, natively (docs/design/browser.md).
  #[test]
  fn the_browser_is_refused_natively() {
    let native = duckstruct_std::Backend::Llvm;
    let main = "use browser::{ document }\nprint(document.title)\n";
    assert_eq!(check(main, &[]).1, "");
    let (_, out) = check_for(main, &[], native);
    assert!(out.contains("error[module::browser_only]"), "{}", out);
    assert_eq!(out.matches("error[").count(), 1, "{}", out);
    let page = (
      "src/page.ds",
      "use browser::{ document }\npub f title() = document.title\n",
    );
    let main = "use page::{ title }\nprint(title())\n";
    assert_eq!(check(main, &[page]).1, "");
    let (_, out) = check_for(main, &[page], native);
    assert!(out.contains("error[module::browser_only]"), "{}", out);
    let main = "extern \"js\" {\n  f isNaN(x: f64): boolean\n}\nprint(isNaN(1.5))\n";
    assert_eq!(check(main, &[]).1, "");
    let (_, out) = check_for(main, &[], native);
    assert!(out.contains("error[module::browser_only]"), "{}", out);
  }

  /// `export f` (docs/design/ffi.md, phase 4): refused on JavaScript, which C can't call.
  /// A module the program uses exports too (phase 4c), each name C sees once across the
  /// files.
  #[test]
  fn exports_are_native_and_named_once() {
    let (_, out) = check(
      "struct Db { path: string }\nexport type duck_db = Db\n",
      &[],
    );
    assert!(
      out.contains("error[ffi::native_only]: C can't call JavaScript"),
      "{}",
      out
    );
    let main = "export f duck_one(): i32 = 1\n";
    let (_, out) = check(main, &[]);
    assert!(
      out.contains(
        "error[ffi::native_only]: C can't call JavaScript: a function is exported to C natively"
      ),
      "{}",
      out
    );
    let (_, out) = check_for(main, &[], duckstruct_std::Backend::Llvm);
    assert_eq!(out, "");
    let more = (
      "src/more.ds",
      "pub f two(): i32 = 2\nexport f duck_three(): i32 = 3\nstruct Db { path: string }\nexport type duck_db = Db\n",
    );
    let uses_more = "use more\nexport f duck_one(): i32 = more::two() - 1\n";
    let (_, out) = check_for(uses_more, &[more], duckstruct_std::Backend::Llvm);
    assert_eq!(out, "");
    let (_, out) = check(uses_more, &[more]);
    assert!(
      out.contains("error[ffi::native_only]: C can't call JavaScript"),
      "{}",
      out
    );
    // The entry file's is where it's said; else, the `use` of the module.
    let (_, out) = check_for(
      "use more\nexport f duck_db_free(): i32 = more::two()\n",
      &[more],
      duckstruct_std::Backend::Llvm,
    );
    assert!(
      out.contains("error[ffi::export]: `duck_db_free` is exported by more than one file")
        && out.contains("more.ds:4:13, the `_free` of `duck_db`"),
      "{}",
      out
    );
    // A type an export takes has no `_free`: the export can be called that.
    let (_, out) = check_for(
      "use more::{ Db }\nexport f duck_db_free(db: take Option<Db>) {}\n",
      &[(
        "src/more.ds",
        "pub struct Db { path: string }\nexport type duck_db = Db\n",
      )],
      duckstruct_std::Backend::Llvm,
    );
    assert_eq!(out, "");
    let other = ("src/other.ds", "export f duck_three(): i32 = 3\n");
    let (_, out) = check_for(
      "use more\nuse other\nprint(more::two())\n",
      &[more, other],
      duckstruct_std::Backend::Llvm,
    );
    assert!(
      out.contains("error[ffi::export]: `duck_three` is exported by more than one file")
        && out.contains("more.ds:2:10")
        && out.contains("other.ds:1:10"),
      "{}",
      out
    );
  }

  /// A C function is its module's alone: it can't be `pub`, so another module reaches it
  /// only through one of the module's own functions.
  #[test]
  fn c_functions_are_private_to_their_module() {
    let text = (
      "src/text.ds",
      "extern \"c\" {\n  f strlen(s: string): u64\n}\npub f size(s: string): u64 = strlen(s)\n",
    );
    let (_, out) = check_for(
      "use text::{ strlen }\nprint(strlen(\"a\"))\n",
      &[text],
      duckstruct_std::Backend::Llvm,
    );
    assert!(out.contains("error[module::private]"), "{}", out);
    assert!(
      out.contains(
        "help: what an `extern` block declares can't be `pub`: give `text` a `pub` function or type that uses `strlen`"
      ),
      "{}",
      out
    );
  }

  /// A module's own `opaque struct` (docs/design/ffi.md): the program can pass one around
  /// and call its methods, but not make one or read its fields; nor can it use the
  /// module's C type.
  #[test]
  fn a_modules_opaque_struct_is_its_own() {
    let scratch = (
      "src/scratch.ds",
      "extern \"c\" {\n  type CFile\n  f tmpfile(): CFile\n}\npub opaque struct Scratch { file: CFile }\npub f open(): Scratch = Scratch { file: tmpfile() }\n",
    );
    let native = duckstruct_std::Backend::Llvm;
    let (_, out) = check_for(
      "use scratch::{ open }\nlet s = open()\n",
      &[scratch],
      native,
    );
    assert_eq!(out, "");
    let (_, out) = check_for(
      "use scratch::{ Scratch }\nlet a = Scratch { file: 1 }\n",
      &[scratch],
      native,
    );
    assert!(out.contains("a `Scratch` can't be made here"), "{}", out);
    let (_, out) = check_for(
      "use scratch::{ open }\nlet a = open().file\n",
      &[scratch],
      native,
    );
    assert!(
      out.contains("a `Scratch`'s fields can't be read here"),
      "{}",
      out
    );
    let (_, out) = check_for("use scratch::{ CFile }\nprint(1)\n", &[scratch], native);
    assert!(
      out.contains("help: what an `extern` block declares can't be `pub`"),
      "{}",
      out
    );
  }
}

#[cfg(test)]
mod own_check_tests {
  use super::*;
  use std::cell::Cell;
  use std::fs;

  const FINE: &str = "pub f fine(x: number): number = x\n";
  const MISTAKEN: &str = "pub f wrong(): number = \"a\" * 2\n";
  const WARNED: &str = "pub f sure(x: number): number = match 1 { 1 => x, _ => 2 }\n";

  /// What `main` with `modules` beside it comes to: the warnings of each, or the module that's
  /// blamed and what's said. It's the same however many threads there are to check them, and when each
  /// is checked by itself, one after another.
  fn outcome(main: &str, modules: &[(&str, &str)]) -> Result<Vec<String>, (String, String)> {
    let dir = tempfile::tempdir().expect("temp dir");
    for (name, source) in modules {
      fs::write(dir.path().join(format!("{name}.ds")), source).expect("write a module");
    }
    let entry = dir.path().join("main.ds");
    let root = Root::cast(parse(main).syntax()).expect("a program");
    let backend = duckstruct_std::Backend::Js;
    let shown = |result: Result<Vec<LoadedModule>, LoadError>| match result {
      Ok(modules) => Ok(modules.into_iter().map(|m| m.warnings).collect()),
      Err(e) => Err((e.module, e.message)),
    };
    let expected: Result<Vec<String>, _> =
      shown(load_modules(&entry, None, &root, backend).map(|(_, modules)| modules));
    for helpers in [0, 1, 2, 5] {
      let checked = Cell::new(false);
      let loaded = parse_modules(&entry, None, &root, backend, With::default());
      let is_loaded = loaded.failed.is_none();
      let result = check_loaded(loaded, helpers, |imports, modules, on_linked| {
        checked.set(true);
        let (tests, modules) = (hir::Tests::LeftOut, (imports, modules));
        check_linked_and_tell(root.clone(), "main.ds", modules, backend, tests, on_linked)
      });
      assert_eq!(
        shown(result.map(|(modules, _)| modules)),
        expected,
        "{helpers} helpers"
      );
      assert_eq!(checked.get(), is_loaded, "{helpers} helpers");
    }
    expected
  }

  #[test]
  fn the_first_module_with_mistakes_is_the_one_reported() {
    let modules = [
      ("a", FINE),
      ("b", MISTAKEN),
      ("c", "pub f other(): number = \"c\" * 3\n"),
      ("d", FINE),
    ];
    // (The program's own mistake isn't, as what it uses may be why.)
    let main = "use a\nuse b\nuse c\nuse d\nprint(\"x\" * 2)\n";
    let (module, message) = outcome(main, &modules).expect_err("b has a mistake");
    assert_eq!(module, "b");
    assert!(
      message.contains("b.ds") && !message.contains("c.ds"),
      "{message}"
    );
  }

  #[test]
  fn a_mistake_comes_before_a_later_module_that_cant_be_loaded() {
    let main = "use a\nuse b\nuse c\nprint(1)\n";
    let with_b = |b| [("a", FINE), ("b", b), ("c", "pub f (\n")];
    let (module, _) = outcome(main, &with_b(MISTAKEN)).expect_err("b has a mistake");
    assert_eq!(module, "b");
    let (module, message) = outcome(main, &with_b(FINE)).expect_err("c doesn't parse");
    assert_eq!(module, "c");
    assert!(message.contains("c.ds"), "{message}");
    // And one that isn't there.
    let (module, _) = outcome(main, &with_b(FINE)[..2]).expect_err("no c");
    assert_eq!(module, "c");
  }

  #[test]
  fn a_mistake_in_a_module_of_a_module_is_at_the_programs_use() {
    let outer = "use b\npub f outer(): number = b::wrong()\n";
    let modules = [("a", FINE), ("b", MISTAKEN), ("outer", outer)];
    let main = "use a\nuse outer\nprint(1)\n";
    let (module, message) = outcome(main, &modules).expect_err("b has a mistake");
    assert_eq!(module, "outer");
    assert!(message.contains("b.ds"), "{message}");
  }

  #[test]
  fn modules_keep_their_warnings() {
    let modules = [("a", FINE), ("b", WARNED), ("c", WARNED), ("d", FINE)];
    let warnings =
      outcome("use a\nuse b\nuse c\nuse d\nprint(1)\n", &modules).expect("no mistakes");
    let named: Vec<bool> = ["a", "b", "c", "d"]
      .iter()
      .zip(&warnings)
      .map(|(name, w)| w.contains(&format!("{name}.ds")))
      .collect();
    assert_eq!(named, [false, true, true, false], "{warnings:?}");
  }

  /// The modules that a check of `main` says may have mistakes, where they're all the program's own.
  fn suspects(main: &str, modules: &[(&str, &str)]) -> Vec<String> {
    let dir = tempfile::tempdir().expect("temp dir");
    for (name, source) in modules {
      fs::write(dir.path().join(format!("{name}.ds")), source).expect("write a module");
    }
    let root = Root::cast(parse(main).syntax()).expect("a program");
    let backend = duckstruct_std::Backend::Llvm;
    let entry = dir.path().join("main.ds");
    let mut loaded = parse_modules(&entry, None, &root, backend, With::default());
    for check in &loaded.own_checks {
      loaded.modules[check.module].unchecked = true;
    }
    let shared = SharedModules::new(&loaded.own_checks, &loaded.modules);
    let (_, suspects) = check_for_suspects(&loaded, &shared, 1, |imports, modules, on_linked| {
      let (tests, modules) = (hir::Tests::LeftOut, (imports, modules));
      check_linked_and_tell(root.clone(), "main.ds", modules, backend, tests, on_linked)
    });
    let mut suspects: Vec<String> = suspects.into_iter().collect();
    suspects.sort();
    suspects
  }

  /// What only a module by itself would be told of: something in the program, or in a module that's
  /// loaded after it, makes it fine there.
  #[test]
  fn mistakes_that_the_rest_of_the_program_hides_are_found() {
    const POINT: &str = "pub struct Point { x: number }\n";
    for (a, b, main) in [
      // The program has a function of that name, a type, or a variant.
      ("pub f go(): number = other(1)\n", FINE, "f other(x) = x\nprint(a::go())\n"),
      ("pub f go(x: Other): number = 1\n", FINE, "struct Other { n: number }\nprint(1)\n"),
      ("pub f go() = Other::One\n", FINE, "enum Other { One }\nprint(1)\n"),
      // Its part of the prelude comes with a module that's used later.
      ("pub f go(e: NetError) = e.message()\n", "use net\npub f b() = 1\n", "print(1)\n"),
      ("pub f go(p: Ptr<i32>) = p\n", "extern \"C\" { f abs(n: i32): i32 }\npub f b() = abs(1)\n", "print(1)\n"),
      // As does a built-in.
      ("pub f go() = __io_read(1, 2)\n", "use file\npub f b() = 1\n", "print(1)\n"),
      // What makes its type text, or gives it an operator.
      (&format!("{POINT}pub f go(p: Point) = \"${{p}}\"\n"), "use a::{ Point }\nimpl ToString for Point { f to_string(self) = \"p\" }\npub f b() = 1\n", "print(1)\n"),
      (&format!("{POINT}pub f go(p: Point) = p + p\n"), "use a::{ Point }\nimpl Add for Point { f add(self, other) = 1 }\npub f b() = 1\n", "print(1)\n"),
      (&format!("{POINT}pub f go(p: Point) = p + p\nprint(go(Point {{ x: 1 }}))\n"), FINE, "use a::{ Point }\nimpl Add for Point { f add(self, other) = 1 }\nprint(1)\n"),
      ("pub f go(xs, n: number) = (xs * n).length()\n", "struct V { x: number }\nimpl Mul for V { f mul(self, other) = [1] }\npub f b() = 1\n", "print(1)\n"),
      // A function of its type, and a method that one of an impl calls.
      (&format!("{POINT}pub f go() = Point::of(1)\n"), "use a::{ Point }\nimpl Point {{ f of(x) = x }}\npub f b() = 1\n", "print(1)\n"),
      (&format!("{POINT}pub trait Area {{ f area(self): number }}\nimpl Area for Point {{ f area(self) = self.wide() }}\n"), "use a::{ Point }\npub trait Wide { f wide(self): number }\nimpl Wide for Point { f wide(self) = 1 }\n", "print(1)\n"),
    ] {
      let main = format!("use a\nuse b\n{main}");
      let (module, message) = outcome(&main, &[("a", a), ("b", b)]).expect_err(a);
      assert_eq!(module, "a", "{message}");
    }
  }

  /// Mistakes of every kind, in what the program runs and in what it doesn't.
  #[test]
  fn every_kind_of_mistake_is_found() {
    for mistake in [
      "f x() = \"a\" * 2",
      "f x(): number = \"a\"",
      "f x() = \"\\q\"",
      "f x() = b\"\\xz\"",
      "f x() = 300u8",
      "f x() { use json\n1 }",
      "f x() = re\"(\"",
      "f x() { struct A { n: number }\nstruct A { n: number }\n1 }",
      "f x() = json::parse(\"1\")",
      "f x() = fine::nothing()",
      "f x() = Held::decode(\"1\")\nstruct Held { f: f(number): number }\nuse json",
      "use fine::{ nothing }",
      "use fine::{ hidden }",
      "struct A { n: number, n: string }",
      "struct A { a: A }",
      "struct A { n: Nothing }",
      "trait A { f a(self): Nothing }",
      "trait A { f a(self): number }\nstruct B { n: number }\nimpl A for B {}",
      "struct B { n: number }\nimpl Nothing for B { f a(self) = 1 }",
      "struct B { n: number }\nimpl ToString for B { f to_string(self) = self.n }",
      "impl ToString for Nothing { f to_string(self) = \"\" }",
      "let x: string = 1",
      "f x() = fine::double(\"a\")",
      "extern \"js\" { type Node { name: Nothing } }",
      "f x(a: number = \"a\") = a",
      // And warnings.
      "f x(n: number) = match n { _ => 1, 2 => 2 }",
      "f x() = unsafe { 1 }",
      "Result::Err(1)",
      "f x() { Result::Err(1)\n2 }",
      // One the prelude's of that name seems to have told of.
      "struct Result { n: number }\nf x() = Result::Err(1)",
    ] {
      let fine = "pub f double(x: number) = x * 2\nf hidden() = 1\n";
      let own = format!("use fine\n{mistake}\npub f go() = 1\n");
      let modules = [("fine", fine), ("own", own.as_str())];
      let found = outcome("use fine\nuse own\nprint(own::go())\n", &modules);
      let is_found = match &found {
        Ok(warnings) => warnings[1].contains("own.ds"),
        Err((module, _)) => module == "own",
      };
      assert!(is_found, "{mistake}: {found:?}");
    }
  }

  /// A module with nothing wrong isn't checked by itself, whatever the rest of the program has.
  #[test]
  fn fine_modules_arent_suspects() {
    let a = "use net\npub struct Point { x: number, name: string }
pub f number(x: number): number = x
pub f save(p: Point, print: number) { let other = p.x; other + print }
impl Point { f save(self) = self.x\nf of(x) = Point { x: number(x), name: \"\" } }
f unused(e: NetError) = e.message()
impl ToString for Point { f to_string(self) = \"${self.x}\" }
f shown(p: Point) = \"${p}\"
let __unused = re\"a+\"
";
    let b = "use a::{ Point }\nuse file\npub f second(p: Point): string = \"${p} ${a_of(p)}\"
f a_of(p: Point) = p.save()
f never(path: string): Task<Result<string, FileError>> = file::read(path)
";
    let main = "use a::{ Point }\nuse b\nstruct Shape { p: Point }
f string(p) = b::second(p)\nf save(x) = x\nlet other = 1\nf p(x) = x\nprint(string(Point::of(1)))
";
    assert_eq!(suspects(main, &[("a", a), ("b", b)]), Vec::<String>::new());
    assert_eq!(suspects("use a\nprint(1)\n", &[("a", MISTAKEN)]), ["a"]);
    // (One that uses it is told of what's wrong in what it calls.)
    let calls = "use a::{ wrong }\npub f go() = wrong()\n";
    let modules = [("a", MISTAKEN), ("b", calls), ("c", FINE)];
    assert_eq!(
      suspects("use a\nuse b\nuse c\nprint(1)\n", &modules),
      ["a", "b"]
    );
  }

  /// What's wrong in a module isn't said to be somewhere in the program.
  #[test]
  fn a_modules_warnings_arent_the_programs() {
    let dir = tempfile::tempdir().expect("temp dir");
    let warned = "Result::Err(1)\npub f sure() = unsafe { 1 }\n";
    fs::write(dir.path().join("a.ds"), warned).expect("write a module");
    let main =
      "use a::{ sure }\nlet words = \"that are as long as what's in the module\"\nprint(sure())\n";
    let root = Root::cast(parse(main).syntax()).expect("a program");
    let entry = dir.path().join("main.ds");
    let backend = duckstruct_std::Backend::Js;
    let (checked, _) = check_file(root, &entry, None, backend).expect("nothing's wrong");
    let found = checked.diagnostics.items();
    assert!(found.is_empty(), "{found:?}");
  }
}
