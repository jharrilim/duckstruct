//! Module resolution and dependency loading for the Rust-like import system.
//! One file = one module; module name = filename without extension.
//! Standard library modules (e.g. `file`) are resolved from duckstruct_std, not the filesystem.

use std::collections::HashSet;
use std::path::{Path, PathBuf};

use ast::Root;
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

/// Collect module names that are used in the given AST.
/// For `use foo::bar` the module is `foo`; for `use subdir::helper::item` the module is `subdir::helper`.
pub fn collect_use_deps(ast: &Root) -> Vec<String> {
  let mut deps = Vec::new();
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
  deps
}

/// Result of loading a single module: name and type-checked state (includes HIR).
pub struct LoadedModule {
  pub name: String,
  pub tycheck: TyCheck,
  /// Its path and source, for errors in the program that point into it.
  pub file: diagnostics::SourceFile,
  /// Its syntax, for linking it into a program.
  pub syntax: Root,
}

/// `program` checked with `modules` (its dependencies, in the order they were loaded)
/// linked into it, for `backend`: one program, whose calls into modules are checked
/// through their bodies (see docs/design/modules.md).
pub fn check_linked(
  program: Root,
  modules: &[LoadedModule],
  backend: duckstruct_std::Backend,
) -> TyCheck {
  let linked = modules
    .iter()
    .map(|m| hir::Module {
      name: m.name.clone(),
      root: m.syntax.clone(),
    })
    .collect();
  let (hir, problems) = hir::link(program, linked);
  let prelude = duckstruct_std::globals_for_backend(backend);
  let mut externals = duckstruct_std::external_signatures_for_backend(backend);
  for m in modules {
    externals.extend(duckstruct_std::module_external_signatures(&m.name));
  }
  let mut tycheck = TyCheck::new(hir);
  tycheck.stdlib_exports = Some(duckstruct_std::stdlib_module_exporting);
  tycheck.infer_with_modules(
    None,
    (!prelude.is_empty()).then_some(prelude.as_slice()),
    (!externals.is_empty()).then_some(externals.as_slice()),
    Some(duckstruct_std::PRIMITIVE_METHODS),
  );
  // A module's own imports are its own check's to report.
  for problem in problems {
    if let Some(d) = link_problem_diagnostic(&problem) {
      tycheck.diagnostics.push(d);
    }
  }
  tycheck
}

/// An import that can't be linked, as an error in the program; `None` for one in a module.
fn link_problem_diagnostic(problem: &hir::LinkProblem) -> Option<diagnostics::Diagnostic> {
  use diagnostics::Diagnostic;
  match problem {
    hir::LinkProblem::Private { at, .. } | hir::LinkProblem::NotFound { at, .. }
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
/// dependency modules in topological order. The entry is NOT typechecked here;
/// the caller should typecheck it with a module map from deps.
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

  let mut loading = HashSet::new();
  let mut loaded_paths: HashSet<PathBuf> = HashSet::new();
  let mut dep_order: Vec<LoadedModule> = Vec::new();

  load_deps_recurse(
    entry_path,
    &ast,
    project_root,
    &mut loading,
    &mut loaded_paths,
    &mut dep_order,
  )?;

  let entry_hir = hir::lower(ast);
  Ok((entry_hir, dep_order))
}

fn load_deps_recurse(
  current_path: &Path,
  ast: &Root,
  project_root: Option<&Path>,
  loading: &mut HashSet<PathBuf>,
  loaded_paths: &mut HashSet<PathBuf>,
  dep_order: &mut Vec<LoadedModule>,
) -> Result<(), String> {
  let deps = collect_use_deps(ast);
  for mod_name in deps {
    if duckstruct_std::is_stdlib_module(&mod_name) {
      let synthetic_path = PathBuf::from(format!("std::{}", mod_name));
      if loading.contains(&synthetic_path) {
        return Err(format!(
          "Circular dependency involving module `{}`",
          mod_name
        ));
      }
      if loaded_paths.contains(&synthetic_path) {
        continue;
      }
      loading.insert(synthetic_path.clone());
      let stdlib_module = duckstruct_std::load_stdlib_module(&mod_name)?;
      let syntax = Root::cast(parse(stdlib_module.source).syntax())
        .ok_or_else(|| format!("Failed to build AST for stdlib module `{}`", mod_name))?;
      dep_order.push(LoadedModule {
        syntax,
        file: diagnostics::SourceFile {
          path: format!("std::{}", stdlib_module.name),
          source: stdlib_module.source.to_string(),
          uri: None,
        },
        name: stdlib_module.name,
        tycheck: stdlib_module.tycheck,
      });
      loaded_paths.insert(synthetic_path.clone());
      loading.remove(&synthetic_path);
      continue;
    }

    let dep_path = resolve_module_path(current_path, &mod_name, project_root)?;
    let canonical = dep_path.canonicalize().unwrap_or_else(|_| dep_path.clone());

    if loading.contains(&canonical) {
      return Err(format!(
        "Circular dependency involving module `{}`",
        mod_name
      ));
    }
    if loaded_paths.contains(&canonical) {
      continue;
    }

    loading.insert(canonical.clone());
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

    load_deps_recurse(
      &dep_path,
      &dep_ast,
      project_root,
      loading,
      loaded_paths,
      dep_order,
    )?;

    let dep_hir = hir::lower(dep_ast.clone());
    let mut dep_tycheck = TyCheck::new(dep_hir);
    dep_tycheck.stdlib_exports = Some(duckstruct_std::stdlib_module_exporting);
    dep_tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    if dep_tycheck.diagnostics.has_errors() {
      return Err(emit_human_string(
        &dep_source,
        &dep_tycheck.diagnostics.bundle,
        &HumanEmitConfig::from_env(dep_path.to_string_lossy().as_ref()),
      ));
    }
    crate::print_warnings(&dep_source, &dep_path.to_string_lossy(), &dep_tycheck);

    let absolute = std::path::absolute(&dep_path).unwrap_or_else(|_| dep_path.clone());
    dep_order.push(LoadedModule {
      name: mod_name,
      tycheck: dep_tycheck,
      syntax: dep_ast,
      file: diagnostics::SourceFile {
        path: dep_path.to_string_lossy().into_owned(),
        source: dep_source,
        uri: Some(format!("file://{}", absolute.display())),
      },
    });
    loaded_paths.insert(canonical.clone());
    loading.remove(&canonical);
  }
  Ok(())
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
    assert_eq!(deps.len(), 1, "expected one dependency (file)");
    assert_eq!(deps[0].name, "file");
    let def = deps[0]
      .tycheck
      .ty_db
      .definition("read")
      .expect("file module should define read");
    let is_pub = match def {
      tycheck::typed_hir::TypedStmt::FunctionDef { pub_vis, .. } => *pub_vis,
      _ => false,
    };
    assert!(is_pub, "read should be public");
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
    let (_, deps) = load_module_tree(&main_path, Some(root), None).expect("modules load");
    let program = Root::cast(parse(main).syntax()).unwrap();
    let tycheck = check_linked(program, &deps, duckstruct_std::Backend::Js);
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

  #[test]
  fn standard_library_modules_link_too() {
    let (tycheck, out) = check("use math::{ pi }\npi * 2\n", &[]);
    assert_eq!(out, "");
    assert_eq!(last_value(&tycheck), "6.283185307179586");
    let (_, out) = check(
      "use file::{ read }\nlet text = read(\"notes.txt\").await\nprint(text)\n",
      &[],
    );
    assert_eq!(out, "");
  }
}
