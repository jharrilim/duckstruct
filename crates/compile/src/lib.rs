mod cache;
#[cfg(feature = "llvm")]
mod link;
pub mod manifest;
pub use cache::run_dir;
mod modules;
/// Loading a program's modules and checking it linked with them (docs/design/modules.md).
pub use modules::{
  check_file, check_linked, load_module_tree, load_modules, source_files, LoadError, LoadedModule,
};

pub mod ide;

use std::path::Path;

use diagnostics::{bundle_from_parse_errors, emit_human_string, HumanEmitConfig};
use parser::ParseError;

use ast::Root;
use codegen::js::JsGenerator;
use hir::lower;
use parser::parse;
use tycheck::TyCheck;

#[cfg(feature = "llvm")]
use codegen::llvm::LlvmGenerator;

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

/// A linked program's JavaScript, with the runtime it needs in front. `externals` are the
/// built-ins JavaScript supplies (`print`), which aren't emitted.
fn js_program(tycheck: &TyCheck, externals: &[(String, usize)]) -> String {
  let names: std::collections::HashSet<String> = externals.iter().map(|(n, _)| n.clone()).collect();
  let generator = JsGenerator::new(tycheck).with_external_functions(names);
  let body = generator.generate_js();
  let runtime = duckstruct_std::js_runtime_for_ids(&generator.used_runtime_ids());
  prepend_runtime(&runtime, &body)
}

/// The built-ins an LLVM program calls: the global ones (`print`), and the `file` module's
/// `read` and `write`, which LLVM implements itself rather than compiling the module's code.
#[cfg(feature = "llvm")]
fn llvm_externals(
  global: Vec<(String, usize)>,
  modules: &[modules::LoadedModule],
) -> std::collections::HashMap<String, usize> {
  let mut externals: std::collections::HashMap<String, usize> = global.into_iter().collect();
  if modules.iter().any(|m| m.name == "file") {
    externals.insert("read".to_string(), 1);
    externals.insert("write".to_string(), 2);
  }
  // The leaves a linked standard library module calls (`math`'s `__sqrt`). `file`'s
  // aren't: LLVM implements its functions themselves.
  for m in modules.iter().filter(|m| m.name != "file") {
    for (name, ty) in duckstruct_std::module_external_signatures(&m.name) {
      if let tycheck::typed_hir::Ty::Function { params, .. } = ty {
        externals.insert(name, params.len());
      }
    }
  }
  externals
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

/// Where a compile writes a program, and how much it says.
struct Output {
  /// The JavaScript, or the LLVM IR, which the object file goes beside.
  path: std::path::PathBuf,
  /// LLVM only: the name of the executable to link, beside it.
  #[cfg_attr(not(feature = "llvm"), allow(dead_code))]
  executable: Option<String>,
  /// Whether to leave out what it wrote.
  quiet: bool,
  /// Whether the program is the file's tests.
  tests: bool,
}

pub struct Compiler {
  /// LLVM only: make programs report their allocations at exit. See
  /// `LlvmGenerator::with_memory_report`.
  memory_report: bool,
  /// The process ends once the compile does: see [`Compiler::exiting_after`].
  exiting_after: bool,
}

/// Something a compile builds, which is freed when the compile is done, unless the process
/// is about to end anyway ([`Compiler::exiting_after`]), when it's left for the end of the
/// process to take back.
struct Built<T> {
  value: Option<T>,
  free: bool,
}

impl<T> Built<T> {
  fn new(value: T, compiler: &Compiler) -> Self {
    Self {
      value: Some(value),
      free: !compiler.exiting_after,
    }
  }
}

impl<T> std::ops::Deref for Built<T> {
  type Target = T;

  fn deref(&self) -> &T {
    self.value.as_ref().expect("there until dropped")
  }
}

impl<T> Drop for Built<T> {
  fn drop(&mut self) {
    if !self.free {
      std::mem::forget(self.value.take());
    }
  }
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
      exiting_after: false,
    }
  }

  /// Says the process ends as soon as the compile does, as the `ds` command's does: what
  /// [`Compiler::compile_file`] builds then isn't freed, as freeing a checked program, every
  /// typed expression and type of it, takes as long as a tenth of checking it. Leave it off
  /// wherever the process goes on (tests, an editor's server).
  pub fn exiting_after(mut self, exiting_after: bool) -> Self {
    self.exiting_after = exiting_after;
    self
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
    tycheck.stdlib_modules = Some(duckstruct_std::is_stdlib_module);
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
    let (imports, deps) = modules::load_modules(Path::new(&config.file_label), None, &ast)?;
    let tycheck = modules::check_linked(
      ast,
      "main.ds",
      &imports,
      &deps,
      backend,
      hir::Tests::LeftOut,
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
    let js = js_program(
      &tycheck,
      &duckstruct_std::external_functions_for_backend(backend),
    );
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
    tycheck.stdlib_modules = Some(duckstruct_std::is_stdlib_module);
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
    let (path, link, name) = match &project_root {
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
    let output = Output {
      path,
      executable: link.then(|| name.unwrap_or_else(|| "index".to_string())),
      quiet: false,
      tests: false,
    };
    self
      .compile_to(entry_path, project_root, target, output)
      .map(|_| ())
  }

  /// Compiles a program to be run from `dir`, without saying what it wrote: gives the
  /// JavaScript file, or the native program.
  pub fn compile_to_run(
    &self,
    entry_path: std::path::PathBuf,
    project_root: Option<std::path::PathBuf>,
    target: TargetLang,
    dir: &Path,
  ) -> Result<std::path::PathBuf, String> {
    self.compile_in(entry_path, project_root, target, dir, false)
  }

  /// [`Compiler::compile_to_run`], for a file's tests rather than the program it is.
  pub fn compile_tests(
    &self,
    entry_path: std::path::PathBuf,
    project_root: Option<std::path::PathBuf>,
    target: TargetLang,
    dir: &Path,
  ) -> Result<std::path::PathBuf, String> {
    self.compile_in(entry_path, project_root, target, dir, true)
  }

  fn compile_in(
    &self,
    entry_path: std::path::PathBuf,
    project_root: Option<std::path::PathBuf>,
    target: TargetLang,
    dir: &Path,
    tests: bool,
  ) -> Result<std::path::PathBuf, String> {
    let output = Output {
      path: dir.join(match target {
        TargetLang::Javascript => "index.js",
        TargetLang::Llvm => "index.ll",
      }),
      executable: matches!(target, TargetLang::Llvm).then(|| "program".to_string()),
      quiet: true,
      tests,
    };
    self.compile_to(entry_path, project_root, target, output)
  }

  /// Compiles a program to `output`, giving what there is to run: its JavaScript, its
  /// executable if it was linked, or its object file.
  fn compile_to(
    &self,
    entry_path: std::path::PathBuf,
    project_root: Option<std::path::PathBuf>,
    target: TargetLang,
    output: Output,
  ) -> Result<std::path::PathBuf, String> {
    let output_path = output.path;
    let wrote = |path: &Path| {
      if !output.quiet {
        println!("{} => {}", entry_path.display(), path.display());
      }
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
    let mut source = match std::fs::read_to_string(&entry_path) {
      Ok(source) => source,
      Err(e) => return Err(format!("Failed to read file: {}", e)),
    };
    let mut parsed = parse(&source);
    if !parsed.errors.is_empty() {
      return Err(format_parse_errors(
        &source,
        &entry_path.to_string_lossy(),
        &parsed.errors,
      ));
    }
    let tests = if output.tests {
      source.push_str(hir::RUN_TESTS);
      parsed = parse(&source);
      hir::Tests::Run
    } else {
      hir::Tests::LeftOut
    };
    let ast = Root::cast(parsed.syntax())
      .ok_or_else(|| "Failed to generate AST from source".to_string())?;

    let std_backend = match target {
      TargetLang::Javascript => duckstruct_std::Backend::Js,
      TargetLang::Llvm => duckstruct_std::Backend::Llvm,
    };
    // The program, linked with the modules it uses (none, often) and checked as one.
    let (imports, deps) = modules::load_modules(&entry_path, project_root.as_deref(), &ast)?;
    let deps = Built::new(deps, self);
    let label = entry_path.to_string_lossy();
    let tycheck = Built::new(
      modules::check_linked(ast, &label, &imports, &deps, std_backend, tests),
      self,
    );
    if tycheck.diagnostics.has_errors() {
      return Err(format_tycheck_errors_with(
        &source,
        &label,
        &tycheck,
        modules::source_files(&deps),
      ));
    }
    print_warnings_with(&source, &label, &tycheck, modules::source_files(&deps));
    let global_external_fns = duckstruct_std::external_functions_for_backend(std_backend);

    match target {
      TargetLang::Javascript => {
        std::fs::write(&output_path, js_program(&tycheck, &global_external_fns))
          .map_err(|err| format!("Failed to write to file: {}", err))?;
        wrote(&output_path);
        Ok(output_path)
      }
      #[cfg(not(feature = "llvm"))]
      TargetLang::Llvm => Err(
        "LLVM backend requires building with --features llvm and having LLVM installed".to_string(),
      ),
      #[cfg(feature = "llvm")]
      TargetLang::Llvm => {
        let generator = LlvmGenerator::new(&tycheck)
          .with_external_functions(llvm_externals(global_external_fns, &deps))
          .with_memory_report(self.memory_report);
        let obj_path = output_path.with_extension("o");
        let needs = generator.compile_to_files(&output_path, &obj_path)?;
        wrote(&output_path);
        wrote(&obj_path);
        let Some(name) = output.executable else {
          return Ok(obj_path);
        };
        let exe_path = output_path.with_file_name(name);
        let modules: Vec<&str> = deps.iter().map(|m| m.name.as_str()).collect();
        link::link_executable(&obj_path, &exe_path, &modules, &needs)?;
        wrote(&exe_path);
        Ok(exe_path)
      }
    }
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
    tycheck.stdlib_modules = Some(duckstruct_std::is_stdlib_module);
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
  fn js_source_refuses_native_only_modules() {
    let err = Compiler::new()
      .compile_js_source(
        "use file::{ read }\nprint(read(\"a.txt\").await?)",
        &plain(),
      )
      .map(|_| ())
      .expect_err("`file` doesn't compile to JavaScript");
    assert!(err.contains("module::native_only"), "{}", err);
  }

  /// A standard library module's code is linked into the program, by its qualified names.
  #[test]
  fn js_source_links_stdlib_modules() {
    let out = Compiler::new()
      .compile_js_source("use math::{ pi }\nprint(pi * 2)", &plain())
      .expect("compile ok");
    assert!(out.js.contains("6.283185307179586"), "{}", out.js);
  }

  /// `sqrt` of a known number is worked out when compiling; of one known only when the
  /// program runs, it's JavaScript's `Math.sqrt`.
  #[test]
  fn js_sqrt_of_known_numbers_is_worked_out() {
    let out = Compiler::new()
      .compile_js_source(
        "use math::{ Math }\nprint((2).sqrt())\nf side(area: number) = area.sqrt()\n",
        &plain(),
      )
      .expect("compile ok");
    assert!(
      out.js.contains("console.log(1.4142135623730951)"),
      "{}",
      out.js
    );
    assert!(out.js.contains("return Math.sqrt(x);"), "{}", out.js);
    assert!(!out.js.contains("console.log(math$"), "{}", out.js);
  }

  /// The exact methods of known numbers are worked out when compiling; `exp`, `ln`,
  /// `log2`, `log10`, `pow` and trigonometry are left to the platform's own functions, when the program
  /// runs, as they can differ from platform to platform in the last digit.
  #[test]
  fn js_only_exact_math_of_known_numbers_is_worked_out() {
    let out = Compiler::new()
      .compile_js_source(
        "use math::{ Math }\nprint((-2.5).round())\nprint((7.5).floor())\nprint((-3).abs())\n\
         print((1).exp())\nprint((10).ln())\nprint((2).pow(0.5))\nprint((10).log2())\n\
         print((1).sin())\nprint((1).atan2(2))\n",
        &plain(),
      )
      .expect("compile ok");
    for folded in ["console.log(-3)", "console.log(7)", "console.log(3)"] {
      assert!(out.js.contains(folded), "{}", out.js);
    }
    for leaf in [
      "Math.exp(",
      "Math.log(",
      "Math.pow(",
      "Math.log2(",
      "Math.sin(",
      "Math.atan2(",
    ] {
      assert!(out.js.contains(leaf), "{}", out.js);
    }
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
