pub mod manifest;
mod modules;
/// Loading a program's modules and checking it linked with them (docs/design/modules.md).
pub use modules::{check_linked, load_module_tree, source_files, LoadedModule};

pub mod ide;

use std::path::Path;

use diagnostics::{bundle_from_parse_errors, emit_human_string, HumanEmitConfig};
use parser::ParseError;
#[cfg(feature = "llvm")]
use std::process::Command;

use ast::Root;
use codegen::js::JsGenerator;
use hir::lower;
use parser::parse;
use tycheck::TyCheck;

#[cfg(feature = "llvm")]
use codegen::llvm::LlvmGenerator;

/// Link an object file to an executable using the system linker (clang or cc).
#[cfg(feature = "llvm")]
fn link_object_to_executable(obj_path: &Path, exe_path: &Path) -> Result<(), String> {
  for linker in ["clang", "cc"] {
    let status = match Command::new(linker)
      .arg(obj_path)
      .arg("-o")
      .arg(exe_path)
      .arg("-lc")
      .status()
    {
      Ok(s) => s,
      Err(_) => continue,
    };
    if status.success() {
      return Ok(());
    }
    return Err(format!(
      "Linker {} exited with code {:?}",
      linker,
      status.code()
    ));
  }
  Err("No linker found (tried clang, cc). Install clang or gcc to link executables.".to_string())
}

pub enum TargetLang {
  Javascript,
  Llvm,
}

fn format_parse_errors(source: &str, file_label: &str, errors: &[ParseError]) -> String {
  let b = bundle_from_parse_errors(errors);
  emit_human_string(source, &b, &HumanEmitConfig::from_env(file_label))
}

/// Print the warnings of a check that found no errors (to stderr, rendered like errors,
/// with a summary line), so a compile that succeeds still shows them.
pub(crate) fn print_warnings(source: &str, file_label: &str, tycheck: &TyCheck) {
  print_warnings_with(source, file_label, tycheck, Default::default())
}

/// [`print_warnings`] for a program whose warnings can point into `files`, its modules.
fn print_warnings_with(
  source: &str,
  file_label: &str,
  tycheck: &TyCheck,
  files: diagnostics::SourceFiles,
) {
  let bundle = &tycheck.diagnostics.bundle;
  if bundle
    .items
    .iter()
    .any(|d| d.severity == diagnostics::Severity::Warning)
  {
    eprint!(
      "{}",
      emit_human_string(
        source,
        bundle,
        &HumanEmitConfig::from_env(file_label).with_files(files)
      )
    );
  }
}

fn format_tycheck_errors(source: &str, file_label: &str, tycheck: &TyCheck) -> String {
  format_tycheck_errors_with(source, file_label, tycheck, Default::default())
}

/// [`format_tycheck_errors`] for a program whose errors can point into `files`, its
/// modules.
fn format_tycheck_errors_with(
  source: &str,
  file_label: &str,
  tycheck: &TyCheck,
  files: diagnostics::SourceFiles,
) -> String {
  emit_human_string(
    source,
    &tycheck.diagnostics.bundle,
    &HumanEmitConfig::from_env(file_label).with_files(files),
  )
}

/// Prepend the JS runtime block before the generated body. Empty runtime returns the body
/// unchanged so projects that never touch a routed primitive method don't ship dead code.
fn prepend_runtime(runtime: &str, body: &str) -> String {
  if runtime.is_empty() {
    body.to_string()
  } else if runtime.ends_with('\n') {
    format!("{}{}", runtime, body)
  } else {
    format!("{}\n{}", runtime, body)
  }
}

/// The JS for an entry module and the modules it uses (in dependency order): each
/// dependency under its own prefix, then the entry, with the runtime they need in front.
fn js_bundle(
  entry_tycheck: &TyCheck,
  entry_uses: &[(Vec<String>, Option<String>)],
  deps: &[modules::LoadedModule],
  ext_names: std::collections::HashSet<String>,
) -> String {
  let mut bundle = String::new();
  let mut combined_runtime_ids: std::collections::HashSet<&'static str> =
    std::collections::HashSet::new();
  for dep in deps {
    let pub_names: std::collections::HashSet<String> = dep
      .tycheck
      .ty_db
      .defs_iter()
      .into_iter()
      .filter_map(|(name, stmt)| {
        let pub_vis = match stmt {
          tycheck::typed_hir::TypedStmt::VariableDef { pub_vis, .. }
          | tycheck::typed_hir::TypedStmt::FunctionDef { pub_vis, .. }
          | tycheck::typed_hir::TypedStmt::StructDef { pub_vis, .. }
          | tycheck::typed_hir::TypedStmt::TraitDef { pub_vis, .. } => *pub_vis,
          _ => false,
        };
        if pub_vis {
          Some(name.clone())
        } else {
          None
        }
      })
      .collect();
    let prefix = format!("__{}__", dep.name.replace("::", "__"));
    let dep_generator = JsGenerator::new(&dep.tycheck).with_prefix(&prefix, pub_names);
    let dep_js = dep_generator.generate_js();
    combined_runtime_ids.extend(dep_generator.used_runtime_ids());
    if !dep_js.is_empty() {
      bundle.push_str(&dep_js);
      bundle.push('\n');
    }
  }

  let import_map: std::collections::HashMap<String, (String, String)> = entry_uses
    .iter()
    .filter(|(path, _)| path.len() >= 2)
    .map(|(path, alias)| {
      let bind = alias
        .as_deref()
        .unwrap_or_else(|| path.last().unwrap())
        .to_string();
      let mod_name = path[0..path.len() - 1].join("__");
      let export = path.last().unwrap().clone();
      (bind, (mod_name, export))
    })
    .collect();

  let entry_generator = JsGenerator::new(entry_tycheck)
    .with_import_map(import_map)
    .with_external_functions(ext_names);
  let entry_js = entry_generator.generate_js();
  combined_runtime_ids.extend(entry_generator.used_runtime_ids());
  bundle.push_str(&entry_js);

  let runtime = duckstruct_std::js_runtime_for_ids(&combined_runtime_ids);
  prepend_runtime(&runtime, &bundle)
}

impl From<manifest::Backend> for TargetLang {
  fn from(b: manifest::Backend) -> Self {
    match b {
      manifest::Backend::Js => TargetLang::Javascript,
      manifest::Backend::Llvm => TargetLang::Llvm,
    }
  }
}

/// JavaScript compiled from source in memory, by [`Compiler::compile_js_source`].
#[derive(Debug)]
pub struct JsBuild {
  pub js: String,
  /// The rendered warnings, when there were any.
  pub warnings: Option<String>,
}

pub struct Compiler {
  /// LLVM only: make programs report their allocations at exit. See
  /// `LlvmGenerator::with_memory_report`.
  memory_report: bool,
}

/// Resolve the target (backend) from the project manifest. Use when compiling with a project root.
pub fn target_from_manifest_dir(manifest_dir: &Path) -> Result<TargetLang, String> {
  let m = manifest::load_manifest(manifest_dir)?;
  Ok(m.backend().into())
}

/// Resolve the entry file path and optional project root from a path (file or directory).
/// When `path` is a directory, looks for `duckstruct.toml` and uses its `entrypoint`; returns error if no manifest.
/// When `path` is a file, uses it as entry and optionally the manifest dir as project root.
pub fn resolve_entry_and_project_root(
  path: &Path,
) -> Result<(std::path::PathBuf, Option<std::path::PathBuf>), String> {
  if path.is_dir() {
    let root = manifest::find_manifest_dir(path)
      .map_err(|e| format!("{}. When compiling a directory, a manifest is required.", e))?;
    let m = manifest::load_manifest(&root)?;
    let entry = root.join(&m.entrypoint);
    Ok((entry, Some(root)))
  } else {
    let root = manifest::find_manifest_dir(path).ok();
    Ok((path.to_path_buf(), root))
  }
}

impl Default for Compiler {
  fn default() -> Self {
    Self::new()
  }
}

impl Compiler {
  pub fn new() -> Self {
    Self {
      memory_report: false,
    }
  }

  /// LLVM only: make compiled programs count their allocations and print the counts to
  /// stderr when they exit (`ds-memory: live=... allocations=... bytes=...`). For tests
  /// and debugging memory use.
  pub fn with_memory_report(mut self, memory_report: bool) -> Self {
    self.memory_report = memory_report;
    self
  }

  pub fn compile_js(&self, source: &str) -> Result<String, String> {
    let parse = parse(source);
    if !parse.errors.is_empty() {
      return Err(format_parse_errors(source, "<input>", &parse.errors));
    }
    let ast = match Root::cast(parse.syntax()) {
      Some(ast) => ast,
      None => return Err("Failed to generate AST from source".to_string()),
    };
    let hir = lower(ast);
    let mut tycheck = TyCheck::new(hir);
    tycheck.stdlib_exports = Some(duckstruct_std::stdlib_module_exporting);
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    if tycheck.diagnostics.has_errors() {
      return Err(format_tycheck_errors(source, "<input>", &tycheck));
    }
    let generator = JsGenerator::new(&tycheck);
    let body = generator.generate_js();
    let runtime = duckstruct_std::js_runtime_for_ids(&generator.used_runtime_ids());
    Ok(prepend_runtime(&runtime, &body))
  }

  /// Compile one source file to JavaScript without touching the file system, as `ds
  /// compile` does for a file: with the standard library's globals and modules (`use
  /// file::...`). Any other module is an error, since there are no files to read. Errors
  /// and warnings are rendered with `config`, so a caller without a terminal can turn
  /// colors off.
  pub fn compile_js_source(
    &self,
    source: &str,
    config: &HumanEmitConfig,
  ) -> Result<JsBuild, String> {
    let parse = parse(source);
    if !parse.errors.is_empty() {
      let bundle = bundle_from_parse_errors(&parse.errors);
      return Err(emit_human_string(source, &bundle, config));
    }
    let ast =
      Root::cast(parse.syntax()).ok_or_else(|| "Failed to generate AST from source".to_string())?;
    let uses = modules::collect_use_deps(&ast);
    if let Some(other) = uses.iter().find(|m| !duckstruct_std::is_stdlib_module(m)) {
      return Err(format!(
        "Module `{}` can't be used here: only standard library modules (like `file`) are available",
        other
      ));
    }

    let backend = duckstruct_std::Backend::Js;
    let prelude = duckstruct_std::globals_for_backend(backend);
    let external_sigs = duckstruct_std::external_signatures_for_backend(backend);
    let ext_names: std::collections::HashSet<String> =
      duckstruct_std::external_functions_for_backend(backend)
        .into_iter()
        .map(|(n, _)| n)
        .collect();
    let prelude_ref = (!prelude.is_empty()).then_some(prelude.as_slice());
    let external_sigs_ref = (!external_sigs.is_empty()).then_some(external_sigs.as_slice());

    let (hir, deps) = if uses.is_empty() {
      (lower(ast), Vec::new())
    } else {
      modules::load_module_tree(Path::new(&config.file_label), None, Some(source))?
    };
    let entry_uses = hir.uses.clone();
    let module_map: std::collections::HashMap<String, &TyCheck> =
      deps.iter().map(|d| (d.name.clone(), &d.tycheck)).collect();
    let mut tycheck = TyCheck::new(hir);
    tycheck.stdlib_exports = Some(duckstruct_std::stdlib_module_exporting);
    tycheck.infer_with_modules(
      (!deps.is_empty()).then_some(&module_map),
      prelude_ref,
      external_sigs_ref,
      Some(duckstruct_std::PRIMITIVE_METHODS),
    );
    // Errors and warnings can point into the modules used (the standard library's).
    let config = &config.clone().with_files(modules::source_files(&deps));
    if tycheck.diagnostics.has_errors() {
      return Err(emit_human_string(
        source,
        &tycheck.diagnostics.bundle,
        config,
      ));
    }
    let warnings = tycheck
      .diagnostics
      .bundle
      .items
      .iter()
      .any(|d| d.severity == diagnostics::Severity::Warning)
      .then(|| emit_human_string(source, &tycheck.diagnostics.bundle, config));
    let js = js_bundle(&tycheck, &entry_uses, &deps, ext_names);
    Ok(JsBuild { js, warnings })
  }

  #[cfg(feature = "llvm")]
  pub fn compile_llvm(&self, source: &str) -> Result<String, String> {
    let parse = parse(source);
    if !parse.errors.is_empty() {
      return Err(format_parse_errors(source, "<input>", &parse.errors));
    }
    let ast = match Root::cast(parse.syntax()) {
      Some(ast) => ast,
      None => return Err("Failed to generate AST from source".to_string()),
    };
    let hir = lower(ast);
    let mut tycheck = TyCheck::new(hir);
    tycheck.stdlib_exports = Some(duckstruct_std::stdlib_module_exporting);
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    if tycheck.diagnostics.has_errors() {
      return Err(format_tycheck_errors(source, "<input>", &tycheck));
    }
    LlvmGenerator::new(&tycheck).generate_llvm()
  }

  /// Compile the file at `entry_path`. `project_root` is used to resolve `use root::...` imports;
  /// when `None`, any `root::` use is an error. When `project_root` is set, output goes to
  /// &lt;output_dir&gt;/js/index.js or &lt;output_dir&gt;/llvm/index.ll (output_dir from manifest `output` key, default "output").
  pub fn compile_file(
    &self,
    entry_path: std::path::PathBuf,
    project_root: Option<std::path::PathBuf>,
    target: TargetLang,
  ) -> Result<(), String> {
    #[cfg_attr(not(feature = "llvm"), allow(unused_variables))]
    let (output_path, link_executable, executable_name) = match &project_root {
      Some(root) => {
        let m = manifest::load_manifest(root)?;
        let output_dir = m.output.as_deref().unwrap_or(manifest::DEFAULT_OUTPUT_DIR);
        let exe_name = Some(m.executable_name().to_string());
        match target {
          TargetLang::Javascript => (
            root.join(output_dir).join("js").join("index.js"),
            false,
            None,
          ),
          TargetLang::Llvm => (
            root.join(output_dir).join("llvm").join("index.ll"),
            m.link_executable(),
            exe_name,
          ),
        }
      }
      None => match target {
        TargetLang::Javascript => (entry_path.with_extension("js"), false, None),
        TargetLang::Llvm => (entry_path.with_extension("ll"), false, None),
      },
    };
    if let Some(parent) = output_path.parent() {
      std::fs::create_dir_all(parent).map_err(|e| {
        format!(
          "Failed to create output directory {}: {}",
          parent.display(),
          e
        )
      })?;
    }
    let source = match std::fs::read_to_string(&entry_path) {
      Ok(source) => source,
      Err(e) => return Err(format!("Failed to read file: {}", e)),
    };
    let parse = parse(&source);
    if !parse.errors.is_empty() {
      return Err(format_parse_errors(
        &source,
        &entry_path.to_string_lossy(),
        &parse.errors,
      ));
    }
    let ast =
      Root::cast(parse.syntax()).ok_or_else(|| "Failed to generate AST from source".to_string())?;

    let std_backend = match target {
      TargetLang::Javascript => duckstruct_std::Backend::Js,
      TargetLang::Llvm => duckstruct_std::Backend::Llvm,
    };
    let prelude = duckstruct_std::globals_for_backend(std_backend);
    let prelude_ref = if prelude.is_empty() {
      None
    } else {
      Some(prelude.as_slice())
    };
    let global_external_sigs = duckstruct_std::external_signatures_for_backend(std_backend);
    let global_external_sigs_ref = if global_external_sigs.is_empty() {
      None
    } else {
      Some(global_external_sigs.as_slice())
    };
    let global_external_fns = duckstruct_std::external_functions_for_backend(std_backend);

    let (code, llvm_object_path) = if modules::collect_use_deps(&ast).is_empty() {
      match target {
        TargetLang::Javascript => {
          let hir = lower(ast.clone());
          let mut tycheck = TyCheck::new(hir);
          tycheck.stdlib_exports = Some(duckstruct_std::stdlib_module_exporting);
          tycheck.infer_with_modules(
            None,
            prelude_ref,
            global_external_sigs_ref,
            Some(duckstruct_std::PRIMITIVE_METHODS),
          );
          if tycheck.diagnostics.has_errors() {
            return Err(format_tycheck_errors(
              &source,
              &entry_path.to_string_lossy(),
              &tycheck,
            ));
          }
          print_warnings(&source, &entry_path.to_string_lossy(), &tycheck);
          let ext_names: std::collections::HashSet<String> =
            global_external_fns.iter().map(|(n, _)| n.clone()).collect();
          let generator = JsGenerator::new(&tycheck).with_external_functions(ext_names);
          let body = generator.generate_js();
          let runtime = duckstruct_std::js_runtime_for_ids(&generator.used_runtime_ids());
          (prepend_runtime(&runtime, &body), None::<std::path::PathBuf>)
        }
        TargetLang::Llvm => {
          #[cfg(not(feature = "llvm"))]
          return Err(
            "LLVM backend requires building with --features llvm and having LLVM installed"
              .to_string(),
          );
          #[cfg(feature = "llvm")]
          {
            let hir = lower(ast.clone());
            let mut tycheck = TyCheck::new(hir);
            tycheck.stdlib_exports = Some(duckstruct_std::stdlib_module_exporting);
            tycheck.infer_with_modules(
              None,
              prelude_ref,
              global_external_sigs_ref,
              Some(duckstruct_std::PRIMITIVE_METHODS),
            );
            if tycheck.diagnostics.has_errors() {
              return Err(format_tycheck_errors(
                &source,
                &entry_path.to_string_lossy(),
                &tycheck,
              ));
            }
            print_warnings(&source, &entry_path.to_string_lossy(), &tycheck);
            let external_fns_map: std::collections::HashMap<String, usize> =
              global_external_fns.into_iter().collect();
            let generator = LlvmGenerator::new(&tycheck)
              .with_external_functions(external_fns_map)
              .with_memory_report(self.memory_report);
            let obj_path = output_path.with_extension("o");
            generator.compile_to_files(&output_path, &obj_path)?;
            println!("{} => {}", entry_path.display(), output_path.display());
            println!("{} => {}", entry_path.display(), obj_path.display());
            if link_executable {
              let exe_path = output_path
                .parent()
                .unwrap()
                .join(executable_name.as_deref().unwrap_or("index"));
              link_object_to_executable(&obj_path, &exe_path)?;
              println!("{} => {}", entry_path.display(), exe_path.display());
            }
            (generator.generate_llvm()?, Some(obj_path))
          }
        }
      }
    } else {
      let (entry_hir, deps) =
        modules::load_module_tree(&entry_path, project_root.as_deref(), None)?;
      let entry_uses = entry_hir.uses.clone();
      let mut module_map: std::collections::HashMap<String, &TyCheck> =
        std::collections::HashMap::new();
      for dep in &deps {
        module_map.insert(dep.name.clone(), &dep.tycheck);
      }
      let mut entry_tycheck = TyCheck::new(entry_hir);
      entry_tycheck.stdlib_exports = Some(duckstruct_std::stdlib_module_exporting);
      entry_tycheck.infer_with_modules(
        Some(&module_map),
        prelude_ref,
        global_external_sigs_ref,
        Some(duckstruct_std::PRIMITIVE_METHODS),
      );
      if entry_tycheck.diagnostics.has_errors() {
        return Err(format_tycheck_errors_with(
          &source,
          &entry_path.to_string_lossy(),
          &entry_tycheck,
          modules::source_files(&deps),
        ));
      }
      print_warnings_with(
        &source,
        &entry_path.to_string_lossy(),
        &entry_tycheck,
        modules::source_files(&deps),
      );

      let all_deps_are_stdlib = deps
        .iter()
        .all(|d| duckstruct_std::is_stdlib_module(&d.name));

      match target {
        TargetLang::Javascript => {
          let ext_names: std::collections::HashSet<String> =
            global_external_fns.iter().map(|(n, _)| n.clone()).collect();
          (
            js_bundle(&entry_tycheck, &entry_uses, &deps, ext_names),
            None,
          )
        }
        TargetLang::Llvm => {
          if !all_deps_are_stdlib {
            return Err("LLVM backend does not support multi-module projects yet".to_string());
          }
          #[cfg(not(feature = "llvm"))]
          return Err("LLVM backend requires building with --features llvm".to_string());
          #[cfg(feature = "llvm")]
          {
            let mut external_fns: std::collections::HashMap<String, usize> =
              global_external_fns.into_iter().collect();
            for dep in &deps {
              for (name, stmt) in dep.tycheck.ty_db.defs_iter() {
                if let tycheck::typed_hir::TypedStmt::FunctionDef {
                  pub_vis: true,
                  value,
                  ..
                } = stmt
                {
                  let expr = dep.tycheck.ty_db.expr(value);
                  if let tycheck::typed_hir::TypedExpr::FunctionDef(
                    tycheck::typed_hir::FunctionDef { params, .. },
                  ) = expr
                  {
                    external_fns.insert(name.clone(), params.len());
                  }
                }
              }
            }
            let generator = LlvmGenerator::new(&entry_tycheck)
              .with_external_functions(external_fns)
              .with_memory_report(self.memory_report);
            let obj_path = output_path.with_extension("o");
            generator.compile_to_files(&output_path, &obj_path)?;
            println!("{} => {}", entry_path.display(), output_path.display());
            println!("{} => {}", entry_path.display(), obj_path.display());
            if link_executable {
              let exe_path = output_path
                .parent()
                .unwrap()
                .join(executable_name.as_deref().unwrap_or("index"));
              link_object_to_executable(&obj_path, &exe_path)?;
              println!("{} => {}", entry_path.display(), exe_path.display());
            }
            (generator.generate_llvm()?, Some(obj_path))
          }
        }
      }
    };

    if llvm_object_path.is_none() {
      if let Err(err) = std::fs::write(&output_path, code) {
        return Err(format!("Failed to write to file: {}", err));
      }
      println!("{} => {}", entry_path.display(), output_path.display());
    }
    Ok(())
  }

  pub fn eval(&self, source: &str) -> Result<String, String> {
    let parse = parse(source);
    if !parse.errors.is_empty() {
      return Err(format_parse_errors(source, "<eval>", &parse.errors));
    }
    let ast = match Root::cast(parse.syntax()) {
      Some(ast) => ast,
      None => return Err("Failed to generate AST from source".to_string()),
    };
    let hir = lower(ast);
    let mut tycheck = TyCheck::new(hir);
    tycheck.stdlib_exports = Some(duckstruct_std::stdlib_module_exporting);
    tycheck.infer_with_modules(None, None, None, Some(duckstruct_std::PRIMITIVE_METHODS));
    if tycheck.diagnostics.has_errors() {
      return Err(format_tycheck_errors(source, "<eval>", &tycheck));
    }
    if let Some(def) = tycheck.ty_db.definition("") {
      let val = tycheck.ty_db.expr(def.value());
      Ok(val.ty().to_string())
    } else {
      Err("No value to evaluate".to_string())
    }
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  /// Constant-fold path: receiver and arg are both compile-time known, so the call's `Ty`
  /// becomes an array type listing its elements, with full values and codegen emits a JS literal. The
  /// list runtime must NOT be prepended because nothing called into it.
  #[test]
  fn js_push_constant_emits_array_literal_without_runtime() {
    let out = Compiler::new()
      .compile_js("let a = [1]; let b = a.push(2);")
      .expect("compile ok");
    assert!(
      out.contains("[1, 2]"),
      "expected literal [1, 2] in output, got: {}",
      out
    );
    assert!(
      !out.contains("Duckstruct.Lib.Primitive.List"),
      "constant push must not invoke runtime, got: {}",
      out
    );
  }

  /// Non-constant path: `[x]` carries `Ty::Generic` so the partial-evaluated `Ty`
  /// (`Array(Some([Generic, Number(Some(1.0))]))`) can't be rendered as a literal. Codegen
  /// routes the call through `Duckstruct.Lib.Primitive.List.push` and the driver prepends
  /// the list runtime once, before any usage.
  #[test]
  fn js_push_nonconstant_routes_to_runtime_and_prepends_source() {
    // Force the call to live in a `let` value so codegen actually emits it (the block-body
    // codegen drops the trailing expression — pre-existing bug; using a `let` sidesteps it).
    let out = Compiler::new()
      .compile_js("f wrap(x) { let r = [x].push(1); r }; wrap(2)")
      .expect("compile ok");
    assert!(
      out.contains("Duckstruct.Lib.Primitive.List.push("),
      "expected runtime call, got: {}",
      out
    );
    assert!(
      out.contains("Duckstruct.Lib.Primitive.List = Duckstruct.Lib.Primitive.List ||"),
      "runtime preamble missing, got: {}",
      out
    );
    let preamble_idx = out
      .find("Duckstruct.Lib.Primitive.List = Duckstruct.Lib.Primitive.List ||")
      .unwrap();
    let call_idx = out.find("Duckstruct.Lib.Primitive.List.push(").unwrap();
    assert!(
      preamble_idx < call_idx,
      "runtime should be prepended before usage, got: {}",
      out
    );
  }

  /// Sanity: a program that never invokes a routed primitive method must not include any
  /// runtime preamble. The empty-runtime branch of `prepend_runtime` should leave the body
  /// untouched.
  #[test]
  fn js_no_primitive_routing_means_no_runtime() {
    let out = Compiler::new()
      .compile_js("let a = [1, 2]; let b = a.length();")
      .expect("compile ok");
    assert!(
      !out.contains("Duckstruct.Lib"),
      "no primitive method routed; runtime must be absent, got: {}",
      out
    );
  }

  #[test]
  fn js_prints_decimal_literals() {
    // `compile_file` brings in the std prelude, which is where `print` comes from.
    let dir = tempfile::tempdir().expect("temp dir");
    let main_ds = dir.path().join("main.ds");
    std::fs::write(&main_ds, "print(0.5)\nlet a = 0.1 + 0.2\nprint(a)\n").unwrap();
    Compiler::new()
      .compile_file(main_ds.clone(), None, TargetLang::Javascript)
      .expect("compile ok");
    let out = std::fs::read_to_string(main_ds.with_extension("js")).unwrap();
    assert!(out.contains("console.log(0.5);"), "got: {}", out);
    assert!(
      out.contains("console.log(0.30000000000000004);"),
      "got: {}",
      out
    );
  }

  #[test]
  fn js_compile_accepts_trait_and_impl_declarations() {
    let out = Compiler::new().compile_js(
      "trait Renderable { f render(x); }; struct Foo { }; impl Renderable for Foo { f render(x) { x } }; let v = 1; v",
    );
    assert!(out.is_ok(), "compile should succeed, got: {:?}", out.err());
  }

  #[test]
  fn js_compile_trait_method_call_dispatches() {
    let out = Compiler::new().compile_js(
      "trait Increment { f inc(value); }; impl Increment for number { f inc(value) { value + 1 } }; let x = 1.inc(); x",
    );
    assert!(
      out.is_ok(),
      "trait method dispatch compile should succeed, got: {:?}",
      out.err()
    );
  }

  fn plain() -> HumanEmitConfig {
    HumanEmitConfig {
      colors: false,
      file_label: "main.ds".to_string(),
      summary: true,
      files: Default::default(),
    }
  }

  /// In memory, a program gets the standard library's globals, as `ds compile` gives it.
  #[test]
  fn js_source_has_the_prelude() {
    let out = Compiler::new()
      .compile_js_source("print(\"hi\")", &plain())
      .expect("compile ok");
    assert!(out.js.contains("hi"), "{}", out.js);
    assert!(out.warnings.is_none(), "{:?}", out.warnings);
  }

  /// Standard library modules load without reading files.
  #[test]
  fn js_source_uses_stdlib_modules() {
    let out = Compiler::new()
      .compile_js_source(
        "use file::{ read }\nprint(read(\"a.txt\").await?)",
        &plain(),
      )
      .expect("compile ok");
    assert!(out.js.contains("readFile"), "{}", out.js);
  }

  /// A module that would have to be read from a file is refused, by name.
  #[test]
  fn js_source_refuses_file_modules() {
    let err = Compiler::new()
      .compile_js_source("use helper::{ ONE }\nprint(ONE)", &plain())
      .expect_err("helper isn't available");
    assert!(err.contains("`helper`"), "{}", err);
  }

  /// Warnings come back with the JS, rendered without colors when asked.
  #[test]
  fn js_source_returns_warnings_without_colors() {
    let out = Compiler::new()
      .compile_js_source("print(1 == \"a\")", &plain())
      .expect("compile ok");
    let warnings = out.warnings.expect("a warning");
    assert!(
      warnings.contains("warning[type::never_equal]"),
      "{}",
      warnings
    );
    assert!(warnings.contains("main.ds"), "{}", warnings);
    assert!(!warnings.contains('\x1b'), "{:?}", warnings);
  }

  /// Errors are rendered with the config too: no colors, the given file name.
  #[test]
  fn js_source_errors_without_colors() {
    let err = Compiler::new()
      .compile_js_source("let x = ;", &plain())
      .expect_err("a parse error");
    assert!(err.contains("main.ds"), "{}", err);
    assert!(!err.contains('\x1b'), "{:?}", err);
  }
}
