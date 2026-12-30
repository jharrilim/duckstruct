mod artifact;
mod cache;
pub mod deps;
mod fingerprint;
#[cfg(feature = "llvm")]
mod header;
mod libraries;
#[cfg(feature = "llvm")]
mod link;
pub mod manifest;
pub use cache::run_dir;
mod modules;
mod packages;
mod public;
mod workers;
pub mod workspace;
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

#[derive(Clone, Copy)]
pub enum TargetLang {
  Javascript,
  Llvm,
}

fn format_parse_errors(source: &str, file_label: &str, errors: &[ParseError]) -> String {
  let b = bundle_from_parse_errors(errors);
  emit_human_string(source, &b, &HumanEmitConfig::from_env(file_label))
}

/// Print the warnings of a check that found no errors (to stderr, rendered like errors,
/// with a summary line), so a compile that succeeds still shows them. Gives what it
/// printed, to give again when the build is reused.
pub(crate) fn print_warnings(source: &str, file_label: &str, tycheck: &TyCheck) -> String {
  print_warnings_with(source, file_label, tycheck, Default::default())
}

/// [`print_warnings`] for a program whose warnings can point into `files`, its modules.
fn print_warnings_with(
  source: &str,
  file_label: &str,
  tycheck: &TyCheck,
  files: diagnostics::SourceFiles,
) -> String {
  let rendered = rendered_warnings(source, file_label, tycheck, files);
  eprint!("{}", rendered);
  rendered
}

/// The warnings of a check that found no errors, rendered: empty without any.
fn rendered_warnings(
  source: &str,
  file_label: &str,
  tycheck: &TyCheck,
  files: diagnostics::SourceFiles,
) -> String {
  let bundle = &tycheck.diagnostics.bundle;
  if !bundle
    .items
    .iter()
    .any(|d| d.severity == diagnostics::Severity::Warning)
  {
    return String::new();
  }
  emit_human_string(
    source,
    bundle,
    &HumanEmitConfig::from_env(file_label).with_files(files),
  )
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

/// A standard library module's own mistakes, rendered, when the program checked without
/// errors but has a part whose type is an error in it: a mistake in a module the program
/// uses, which the program isn't told of (each module is the same in every program, so
/// its tests check it). Shown in place of a code generator's failure, for whoever is
/// changing the module. `None` when there's none.
///
/// A part can be an error with nothing wrong (one left by a check that was tried and
/// given up), and then every module is checked to find nothing. Whether a module has
/// mistakes is the same for every program this `ds` builds, so one found without is
/// remembered (`CheckedModules`), in `cache` too when there is one.
fn stdlib_mistakes(
  tycheck: &TyCheck,
  deps: &[modules::LoadedModule],
  backend: duckstruct_std::Backend,
  cache: Option<&Path>,
) -> Option<String> {
  if !tycheck
    .ty_db
    .exprs()
    .any(|e| matches!(e, tycheck::typed_hir::TypedExpr::Error))
  {
    return None;
  }
  let checked = CheckedModules::new(backend, cache);
  deps.iter().filter(|m| m.file.uri.is_none()).find_map(|m| {
    let name = m.file.path.strip_prefix("std::")?;
    // (`browser` is only declarations, and too many to check for this.)
    if name == "browser" || checked.without_mistakes(name) {
      return None;
    }
    let Some((source, mistaken)) = duckstruct_std::stdlib_module_mistakes(name, backend) else {
      checked.note_without_mistakes(name);
      return None;
    };
    Some(emit_human_string(
      source,
      &mistaken.diagnostics.bundle,
      &HumanEmitConfig::from_env(&m.file.path),
    ))
  })
}

/// The standard library modules this `ds` has checked on their own and found without
/// mistakes, for one backend: in this process, and in a directory of the cache named for
/// this `ds` (an empty file for each), which replaces those of any other `ds`.
struct CheckedModules {
  backend: &'static str,
  dir: Option<std::path::PathBuf>,
}

impl CheckedModules {
  fn new(backend: duckstruct_std::Backend, cache: Option<&Path>) -> Self {
    let dir = cache.and_then(|cache| {
      let key = fingerprint::key(&"std modules without mistakes")?;
      Some(cache.join("std-checked").join(format!("{:016x}", key)))
    });
    Self {
      backend: match backend {
        duckstruct_std::Backend::Js => "js",
        duckstruct_std::Backend::Llvm => "llvm",
      },
      dir,
    }
  }

  fn in_this_process() -> std::sync::MutexGuard<'static, std::collections::BTreeSet<String>> {
    static CHECKED: std::sync::Mutex<std::collections::BTreeSet<String>> =
      std::sync::Mutex::new(std::collections::BTreeSet::new());
    CHECKED.lock().unwrap_or_else(|e| e.into_inner())
  }

  fn named(&self, module: &str) -> String {
    format!("{}-{}", self.backend, module)
  }

  fn without_mistakes(&self, module: &str) -> bool {
    let named = self.named(module);
    if Self::in_this_process().contains(&named) {
      return true;
    }
    let kept = self
      .dir
      .as_ref()
      .is_some_and(|dir| dir.join(&named).is_file());
    if kept {
      Self::in_this_process().insert(named);
    }
    kept
  }

  fn note_without_mistakes(&self, module: &str) {
    let named = self.named(module);
    if let Some(dir) = &self.dir {
      // The first this `ds` notes: what another `ds` noted is of no use to this one.
      if !dir.is_dir() {
        if let Some(all) = dir.parent() {
          let _ = std::fs::remove_dir_all(all);
        }
      }
      if std::fs::create_dir_all(dir).is_ok() {
        let _ = std::fs::write(dir.join(&named), "");
      }
    }
    Self::in_this_process().insert(named);
  }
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
/// built-ins JavaScript supplies (`print`), which aren't emitted. And whether only a page can
/// run it.
fn js_program(tycheck: &TyCheck, externals: &[(String, usize)]) -> (String, bool) {
  let names: std::collections::HashSet<String> = externals.iter().map(|(n, _)| n.clone()).collect();
  let generator = JsGenerator::new(tycheck).with_external_functions(names);
  let body = generator.generate_js();
  let runtime = duckstruct_std::js_runtime_for_ids(&generator.used_runtime_ids());
  (prepend_runtime(&runtime, &body), generator.needs_a_page())
}

/// What `named` finds in each of a program's files, each with the folder of the package it's part
/// of: `own` in its first one, in the project `root`.
fn named_by_package(
  own: Vec<String>,
  modules: &[modules::LoadedModule],
  root: Option<&Path>,
  graph: Option<&deps::Graph>,
  named: fn(&Root) -> Vec<(String, syntax::TextRange)>,
) -> Vec<(Option<std::path::PathBuf>, Vec<String>)> {
  let mut out = vec![(root.map(Path::to_path_buf), own)];
  let own_graph = match graph {
    Some(_) => None,
    None => root.and_then(|root| deps::graph(root).ok()),
  };
  let graph = graph.or(own_graph.as_ref());
  for m in modules.iter().filter(|m| m.file.uri.is_some()) {
    let package = graph.and_then(|g| g.package_of(Path::new(&m.file.path)));
    let names = named(&m.syntax).into_iter().map(|(n, _)| n).collect();
    out.push((package.or(root).map(Path::to_path_buf), names));
  }
  out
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
    // (Names a program can't write: `read` may be one of its own functions.)
    externals.insert("file/read".to_string(), 1);
    externals.insert("file/__write".to_string(), 2);
  }
  // The leaves a linked standard library module calls (`math`'s `__sqrt`). Not `file`'s
  // `__io_read` and `__io_write`: LLVM implements the functions that call them itself.
  for m in modules {
    for (name, ty) in duckstruct_std::module_external_signatures(&m.name) {
      if m.name == "file" && name.starts_with("__io_") {
        continue;
      }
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
  /// Whether to leave out what it wrote: it's to be run here.
  quiet: bool,
  /// Whether the program is the file's tests, or its benchmarks.
  tests: hir::Tests,
  /// LLVM only: whether `executable` is a shared library C loads (`kind = "library"`),
  /// with a header beside it, named as the project is.
  #[cfg_attr(not(feature = "llvm"), allow(dead_code))]
  library: Option<String>,
  /// JavaScript only: what the project says the program is, where it says so.
  is_worker: Option<bool>,
  /// When it's built for another project to use: that one's.
  user: Option<User>,
}

/// The project that another is built for (`artifact = "js"` in its `[dependencies]`).
#[derive(Clone)]
struct User {
  /// Where packages are, for it and those it depends on.
  graph: deps::Graph,
  /// The folder that what it uses is built in.
  artifacts: std::path::PathBuf,
  /// The projects being built, each for the one before.
  within: Vec<std::path::PathBuf>,
}

/// What [`Compiler::compile_to`] built, or found built.
struct Compiled {
  built: std::path::PathBuf,
  wrote: Vec<std::path::PathBuf>,
  /// The files that decide whether it can be used again, if they're known.
  read: Option<Vec<fingerprint::Read>>,
}

/// What a project for JavaScript builds to.
struct Page {
  /// Each file's path in the folder it's built to.
  files: Vec<std::path::PathBuf>,
  /// As [`Compiled::read`].
  read: Option<Vec<fingerprint::Read>>,
}

/// What a build did, for its fingerprint.
struct Build {
  /// What there is to run.
  built: std::path::PathBuf,
  /// The files it wrote.
  wrote: Vec<std::path::PathBuf>,
  /// The entry file, as it was read.
  source: String,
  /// The modules' files it read, and what was in them.
  modules: Vec<(std::path::PathBuf, String)>,
  /// The files of the C libraries it linked: their sources, the headers those include,
  /// and their objects.
  library_files: Vec<std::path::PathBuf>,
  /// What the projects whose build it uses read, if that's known.
  artifacts: Option<Vec<fingerprint::Read>>,
  /// Its warnings, rendered.
  warnings: String,
}

pub struct Compiler {
  /// Where to keep what's needed to reuse a build, if anywhere: see
  /// [`Compiler::reusing_builds`].
  build_cache: Option<std::path::PathBuf>,
  /// LLVM only: make programs report their allocations at exit. See
  /// `LlvmGenerator::with_memory_report`.
  memory_report: bool,
  /// LLVM only: see `LlvmGenerator::with_address_sanitizer`.
  address_sanitizer: bool,
  /// LLVM only: see `LlvmGenerator::with_thread_sanitizer`.
  thread_sanitizer: bool,
  /// LLVM only: see `with_part_size`.
  #[cfg_attr(not(feature = "llvm"), allow(dead_code))]
  part_size: Option<usize>,
  /// LLVM only: see [`Compiler::with_incremental`], and how many instructions a program has for it.
  incremental: bool,
  #[cfg_attr(not(feature = "llvm"), allow(dead_code))]
  incremental_from: Option<usize>,
  /// LLVM only: see `LlvmGenerator::with_wide_loops`.
  #[cfg(feature = "llvm")]
  wide_loops: codegen::llvm::WideLoops,
  /// LLVM only: see `LlvmGenerator::with_processor`.
  #[cfg(feature = "llvm")]
  processor: Option<u32>,
  /// The process ends once the compile does: see [`Compiler::exiting_after`].
  exiting_after: bool,
  /// What the build is for, which picks how much it's optimized: see
  /// [`Compiler::with_profile`].
  profile: manifest::Profile,
  /// LLVM only: write full debug info whatever the profile says. See
  /// [`Compiler::with_debug`].
  debug: bool,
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
    let entry = manifest::entry_path(&root)?;
    Ok((entry, Some(root)))
  } else {
    let root = manifest::find_manifest_dir(path).ok();
    Ok((path.to_path_buf(), root))
  }
}

/// Checks the file at `path`, of a project of modules (`kind = "modules"`) in `project`, for
/// `backend`: what `ds compile` does with one, as there's nothing to write. Gives its warnings, or its
/// mistakes, rendered.
pub fn check_module(
  path: &Path,
  project: &Path,
  backend: manifest::Backend,
) -> Result<String, String> {
  let source = std::fs::read_to_string(path)
    .map_err(|e| format!("Failed to read {}: {}", path.display(), e))?;
  let label = path.to_string_lossy();
  let parsed = parse(&source);
  if !parsed.errors.is_empty() {
    return Err(format_parse_errors(&source, &label, &parsed.errors));
  }
  let root = Root::cast(parsed.syntax()).ok_or("Failed to generate AST from source")?;
  let backend = match backend {
    manifest::Backend::Js => duckstruct_std::Backend::Js,
    manifest::Backend::Llvm => duckstruct_std::Backend::Llvm,
  };
  // (The modules' own warnings are said of each.)
  let with = modules::With {
    quiet: true,
    ..Default::default()
  };
  let (tycheck, files) = modules::check_file_with(root, path, Some(project), backend, with)?;
  if tycheck.diagnostics.has_errors() {
    return Err(format_tycheck_errors_with(&source, &label, &tycheck, files));
  }
  Ok(rendered_warnings(&source, &label, &tycheck, files))
}

impl Default for Compiler {
  fn default() -> Self {
    Self::new()
  }
}

impl Compiler {
  pub fn new() -> Self {
    Self {
      build_cache: None,
      memory_report: false,
      address_sanitizer: false,
      thread_sanitizer: false,
      part_size: None,
      incremental: false,
      incremental_from: None,
      #[cfg(feature = "llvm")]
      wide_loops: Default::default(),
      #[cfg(feature = "llvm")]
      processor: None,
      exiting_after: false,
      profile: manifest::Profile::Release,
      debug: false,
    }
  }

  /// LLVM only: give the program full debug info (lines, variables and their types), for
  /// debuggers and profilers, whatever its profile's `debug` in `duckstruct.toml` says
  /// (`ds build --debug`).
  pub fn with_debug(mut self, debug: bool) -> Self {
    self.debug = debug;
    self
  }

  /// Whether a program of the project in `project_root` gets debug info (LLVM only).
  fn debug_info(&self, project_root: Option<&Path>) -> Result<manifest::DebugInfo, String> {
    match project_root {
      _ if self.debug => Ok(manifest::DebugInfo::Full),
      Some(root) => workspace::settings(root, |m| m.debug_info(self.profile)),
      None => Ok(manifest::DebugInfo::None),
    }
  }

  /// Build for `profile`: LLVM only, how much the program is optimized, which is the
  /// profile's `optimize` in the project's `duckstruct.toml` (`[profile.dev]`,
  /// `[profile.release]`), or else nothing for `Dev` and fully for `Release` (the
  /// default). `ds run` and `ds test` build for `Dev`, `ds compile` for `Release`.
  pub fn with_profile(mut self, profile: manifest::Profile) -> Self {
    self.profile = profile;
    self
  }

  /// How much to optimize a program of the project in `project_root` (LLVM only).
  #[cfg_attr(not(feature = "llvm"), allow(dead_code))]
  fn opt_level(&self, project_root: Option<&Path>) -> Result<codegen::OptLevel, String> {
    match project_root {
      Some(root) => workspace::settings(root, |m| m.opt_level(self.profile)),
      None => Ok(self.profile.default_opt_level()),
    }
  }

  /// Reuses what the last build of a file or project to the same place wrote when nothing
  /// it read has changed (its files, and `duckstruct.toml`), nor the `ds` building it, nor
  /// how: as the `ds` command does. Kept in `ds`'s cache directory; without one, everything
  /// is built every time.
  pub fn reusing_builds(self) -> Self {
    self.reusing_builds_in(cache::cache_dir())
  }

  /// [`Compiler::reusing_builds`], keeping what it needs in `cache` (`None`: building
  /// everything every time, the default).
  pub fn reusing_builds_in(mut self, cache: Option<std::path::PathBuf>) -> Self {
    self.build_cache = cache;
    self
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

  /// LLVM only: put about `instructions` in each part of a program's object file, rather than as
  /// many as pay off (see `LlvmGenerator::with_parts`). For tests, whose programs are too small to
  /// have more than one.
  pub fn with_part_size(mut self, instructions: usize) -> Self {
    self.part_size = Some(instructions);
    self
  }

  /// LLVM only: optimize a large program in units that are kept, so that building it again after an edit
  /// takes a fraction of the time (`ds compile --incremental`). It can run a little slower than one that's
  /// optimized whole, so it isn't what to ship. It takes a cache ([`Compiler::reusing_builds`]), and does
  /// nothing for a program that isn't optimized, has debug info, or links C libraries of its own.
  pub fn with_incremental(mut self, incremental: bool) -> Self {
    self.incremental = incremental;
    self
  }

  /// [`Compiler::with_incremental`], for a program of any number of `instructions` or more. For tests, whose
  /// programs are small.
  pub fn with_incremental_from(mut self, instructions: usize) -> Self {
    self.incremental = true;
    self.incremental_from = Some(instructions);
    self
  }

  /// LLVM only: make programs that stop, with a report, where they use memory that isn't theirs
  /// (AddressSanitizer). For tests; it takes `clang`.
  pub fn with_address_sanitizer(mut self, address_sanitizer: bool) -> Self {
    self.address_sanitizer = address_sanitizer;
    self
  }

  /// LLVM only: make programs that stop, with a report, where two threads use the same memory
  /// with nothing to say which is first (ThreadSanitizer). For tests; it takes `clang`.
  pub fn with_thread_sanitizer(mut self, thread_sanitizer: bool) -> Self {
    self.thread_sanitizer = thread_sanitizer;
    self
  }

  /// LLVM only: which loops are made for wider processors too. For tests: a program does the
  /// same whichever they are.
  #[cfg(feature = "llvm")]
  pub fn with_wide_loops(mut self, wide_loops: codegen::llvm::WideLoops) -> Self {
    self.wide_loops = wide_loops;
    self
  }

  /// LLVM only: the kind of processor that a program takes it that it's on, by its number in `cpu.c`. For tests.
  #[cfg(feature = "llvm")]
  pub fn with_processor(mut self, processor: u32) -> Self {
    self.processor = Some(processor);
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
    tycheck.host_names = Some(duckstruct_std::browser_members);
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
    let (imports, deps) =
      modules::load_modules(Path::new(&config.file_label), None, &ast, backend)?;
    let unknown_packages = packages::unknown(&ast, None)?;
    let mut tycheck = modules::check_linked(
      ast,
      "main.ds",
      &imports,
      &deps,
      backend,
      hir::Tests::LeftOut,
    );
    for d in unknown_packages {
      tycheck.diagnostics.push(d);
    }
    // Errors and warnings can point into the modules used (the standard library's).
    let config = &config.clone().with_files(modules::source_files(&deps));
    if tycheck.diagnostics.has_errors() {
      return Err(emit_human_string(
        source,
        &tycheck.diagnostics.bundle,
        config,
      ));
    }
    if let Some(mistakes) = stdlib_mistakes(&tycheck, &deps, backend, None) {
      return Err(mistakes);
    }
    let warnings = tycheck
      .diagnostics
      .bundle
      .items
      .iter()
      .any(|d| d.severity == diagnostics::Severity::Warning)
      .then(|| emit_human_string(source, &tycheck.diagnostics.bundle, config));
    let (js, _) = js_program(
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
    tycheck.host_names = Some(duckstruct_std::browser_members);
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
    let mut library = None;
    let (path, link, name) = match &project_root {
      Some(root) => {
        let m = manifest::load_manifest(root)?;
        let output_dir = m.output.as_deref().unwrap_or(manifest::DEFAULT_OUTPUT_DIR);
        let mut exe_name = Some(m.executable_name().to_string());
        // A shared library C loads, always linked (docs/design/ffi.md, phase 4).
        let is_library = m.is_library()?;
        if is_library {
          if matches!(target, TargetLang::Javascript) {
            return Err(
              "a library (`kind = \"library\"`) is native: C loads it. Build it with LLVM (`backend = \"llvm\"` under `[target]`)"
                .to_string(),
            );
          }
          library = Some(m.executable_name().to_string());
          exe_name = Some(m.library_file_name());
        }
        match target {
          TargetLang::Javascript => (
            root.join(output_dir).join("js").join("index.js"),
            false,
            None,
          ),
          // A dev build beside the release one, which is what's shipped.
          TargetLang::Llvm => (
            root
              .join(output_dir)
              .join(match self.profile {
                // (Nor is an incremental one.)
                manifest::Profile::Release if self.incremental => "llvm-incremental",
                manifest::Profile::Release => "llvm",
                manifest::Profile::Dev => "llvm-dev",
              })
              .join("index.ll"),
            m.link_executable() || is_library,
            exe_name,
          ),
        }
      }
      None => match target {
        TargetLang::Javascript => (entry_path.with_extension("js"), false, None),
        TargetLang::Llvm => (entry_path.with_extension("ll"), false, None),
      },
    };
    if let (Some(root), TargetLang::Javascript) = (&project_root, target) {
      let folder = path.parent().unwrap_or(Path::new(""));
      return self
        .compile_page(entry_path, root, folder, None)
        .map(|_| ());
    }
    let output = Output {
      path,
      executable: link.then(|| name.unwrap_or_else(|| "index".to_string())),
      quiet: false,
      tests: hir::Tests::LeftOut,
      library,
      is_worker: None,
      user: None,
    };
    self
      .compile_to(entry_path, project_root, target, output)
      .map(|_| ())
  }

  /// Compiles the project in `root`, which is for JavaScript, to `folder`: its program, its
  /// `[workers]`, and what's in its `public` folder. When it's for another project (`user`), without
  /// saying what it wrote.
  fn compile_page(
    &self,
    entry_path: std::path::PathBuf,
    root: &Path,
    folder: &Path,
    user: Option<User>,
  ) -> Result<Page, String> {
    let workers = workers::workers(root)?;
    let public = public::folder(&manifest::load_manifest(root)?, root)?;
    let is_worker = (!workers.is_empty()).then_some(false);
    let programs = std::iter::once(("index".to_string(), entry_path, is_worker)).chain(
      workers
        .into_iter()
        .map(|(name, file)| (name, file, Some(true))),
    );
    let mut files: Vec<std::path::PathBuf> = Vec::new();
    let mut read = Some(Vec::new());
    for (name, file, is_worker) in programs {
      let output = Output {
        path: folder.join(format!("{name}.js")),
        executable: None,
        quiet: user.is_some(),
        tests: hir::Tests::LeftOut,
        library: None,
        is_worker,
        user: user.clone(),
      };
      let target = TargetLang::Javascript;
      let compiled = self.compile_to(file, Some(root.to_path_buf()), target, output)?;
      let from = std::path::absolute(folder).unwrap_or_else(|_| folder.to_path_buf());
      for path in &compiled.wrote {
        let path = std::path::absolute(path).unwrap_or_else(|_| path.clone());
        let inside = path.strip_prefix(&from).unwrap_or(&path).to_path_buf();
        // (Two of its programs can use one package.)
        if !files.contains(&inside) {
          files.push(inside);
        }
      }
      match (&mut read, compiled.read) {
        (Some(all), Some(more)) => all.extend(more),
        _ => read = None,
      }
    }
    if let Some(public) = public {
      let failed = |path: &Path, e: std::io::Error| format!("{}: {}", path.display(), e);
      let named = public::files(&public).map_err(|e| failed(&public, e))?;
      let mut also = vec![fingerprint::Read::folder(&public, &named)];
      for name in named {
        let from = public.join(&name);
        if files.contains(&name) {
          return Err(format!(
            "{} has the name of a file that the project is built to: call it something else",
            from.display()
          ));
        }
        let to = folder.join(&name);
        let text = std::fs::read(&from).map_err(|e| failed(&from, e))?;
        std::fs::create_dir_all(to.parent().unwrap_or(folder)).map_err(|e| failed(&to, e))?;
        std::fs::write(&to, &text).map_err(|e| failed(&to, e))?;
        if user.is_none() {
          println!("{} => {}", from.display(), to.display());
        }
        also.push(fingerprint::Read::new(&from, &text));
        files.push(name);
      }
      if let Some(all) = &mut read {
        all.extend(also);
      }
    }
    Ok(Page { files, read })
  }

  /// What the project in `project` builds to, for the one `user` says: its files, and what decides
  /// whether they can be used again.
  fn artifact(
    &self,
    project: &Path,
    user: User,
  ) -> Result<(modules::Files, Option<Vec<fingerprint::Read>>), String> {
    if user.within.iter().any(|p| p == project) {
      let names: Vec<String> = user
        .within
        .iter()
        .map(|p| p.as_path())
        .chain([project])
        .map(|p| p.display().to_string())
        .collect();
      return Err(format!(
        "a project can't be built with what it builds to in it: {}",
        names.join(", which uses ")
      ));
    }
    // From the current directory, for its mistakes to be shown so.
    let here = std::env::current_dir().and_then(|here| here.canonicalize());
    let project = here
      .ok()
      .and_then(|here| project.strip_prefix(here).ok())
      .filter(|inside| !inside.as_os_str().is_empty())
      .unwrap_or(project);
    let entry = project.join(manifest::load_manifest(project)?.entrypoint);
    let folder = user.artifacts.join(cache::named(project));
    let page = self.compile_page(entry, project, &folder, Some(user))?;
    let mut files = Vec::new();
    for name in page.files {
      let path = folder.join(&name);
      let body = std::fs::read(&path).map_err(|e| format!("{}: {}", path.display(), e))?;
      let parts: Vec<_> = name.iter().map(|part| part.to_string_lossy()).collect();
      files.push((parts.join("/"), body));
    }
    Ok((files, page.read))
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
    self.compile_in(entry_path, project_root, target, dir, hir::Tests::LeftOut)
  }

  /// [`Compiler::compile_to_run`], for a file's tests rather than the program it is.
  pub fn compile_tests(
    &self,
    entry_path: std::path::PathBuf,
    project_root: Option<std::path::PathBuf>,
    target: TargetLang,
    dir: &Path,
  ) -> Result<std::path::PathBuf, String> {
    self.compile_in(entry_path, project_root, target, dir, hir::Tests::Run)
  }

  /// [`Compiler::compile_tests`], for its benchmarks.
  pub fn compile_benchmarks(
    &self,
    entry_path: std::path::PathBuf,
    project_root: Option<std::path::PathBuf>,
    target: TargetLang,
    dir: &Path,
  ) -> Result<std::path::PathBuf, String> {
    self.compile_in(entry_path, project_root, target, dir, hir::Tests::Benchmark)
  }

  fn compile_in(
    &self,
    entry_path: std::path::PathBuf,
    project_root: Option<std::path::PathBuf>,
    target: TargetLang,
    dir: &Path,
    tests: hir::Tests,
  ) -> Result<std::path::PathBuf, String> {
    // A library's tests are a program, but the library isn't one to run.
    if let (false, Some(root)) = (tests.is_run(), &project_root) {
      match manifest::load_manifest(root)?.kind()? {
        manifest::Kind::Program => {}
        manifest::Kind::Library => {
          return Err(
            "this project is a library (`kind = \"library\"` under `[target]`): C loads it, so it isn't run. Build it with `ds build`, or test it with `ds test`"
              .to_string(),
          )
        }
        manifest::Kind::Modules => {
          return Err(
            "this project is modules for others to use (`kind = \"modules\"` under `[target]`), so it isn't run. Test it with `ds test`"
              .to_string(),
          )
        }
      }
    }
    let output = Output {
      path: dir.join(match target {
        TargetLang::Javascript => "index.js",
        TargetLang::Llvm => "index.ll",
      }),
      executable: matches!(target, TargetLang::Llvm).then(|| "program".to_string()),
      quiet: true,
      tests,
      library: None,
      is_worker: None,
      user: None,
    };
    self
      .compile_to(entry_path, project_root, target, output)
      .map(|compiled| compiled.built)
  }

  /// Compiles a program to `output`, giving what there is to run: its JavaScript, its
  /// executable if it was linked, or its object file. With a cache to keep builds in
  /// ([`Compiler::reusing_builds`]), the last build is reused when nothing it read has
  /// changed (see `fingerprint.rs`).
  fn compile_to(
    &self,
    entry_path: std::path::PathBuf,
    project_root: Option<std::path::PathBuf>,
    target: TargetLang,
    output: Output,
  ) -> Result<Compiled, String> {
    let opt_level = match target {
      TargetLang::Llvm => Some(self.opt_level(project_root.as_deref())?),
      TargetLang::Javascript => None,
    };
    let debug = match target {
      TargetLang::Llvm => self.debug_info(project_root.as_deref())?,
      TargetLang::Javascript => manifest::DebugInfo::None,
    };
    let top = match &project_root {
      Some(root) => workspace::root_of(root)?,
      None => None,
    };
    let builds = self.build_cache.as_deref().and_then(|cache| {
      // A program linked by another C compiler (one upgraded, say) is another build: the
      // compiler links it, and compiles the runtimes linked into it.
      #[cfg(not(feature = "llvm"))]
      let linker: Option<(&str, Vec<u8>)> = None;
      #[cfg(feature = "llvm")]
      let linker = (matches!(target, TargetLang::Llvm) && output.executable.is_some())
        .then(link::c_compiler)
        .flatten()
        .map(|c| (c.name, c.version.clone()));
      #[cfg(not(feature = "llvm"))]
      let wide_loops = "";
      #[cfg(feature = "llvm")]
      let wide_loops = format!("{:?} {:?}", self.wide_loops, self.processor);
      let how = (
        &entry_path,
        &project_root,
        matches!(target, TargetLang::Llvm),
        &output.path,
        &output.executable,
        (output.tests, output.is_worker),
        (
          self.memory_report,
          (self.address_sanitizer, self.thread_sanitizer),
          wide_loops,
          self.part_size,
          self.incremental,
          self.incremental_from,
        ),
        opt_level,
        // (What's locked, and settings, are those of the top of its workspace.)
        (debug, &top),
        // Warnings are given again as they were rendered.
        std::env::var_os("NO_COLOR").is_some(),
        linker,
      );
      let key = fingerprint::key(&how)?;
      Some(fingerprint::Fingerprint::new(cache, &output.path, key))
    });
    let Some(builds) = builds else {
      return self
        .build_to(entry_path, project_root, target, output, opt_level, debug)
        .map(|b| Compiled {
          built: b.built,
          wrote: b.wrote,
          read: None,
        });
    };
    let quiet = output.quiet;
    if let Some(reused) = builds.reusable() {
      eprint!("{}", reused.warnings);
      if !quiet {
        // From the current directory, as a build says it, when it's inside that.
        let here = std::env::current_dir().unwrap_or_default();
        let shown = reused.built.strip_prefix(&here).unwrap_or(&reused.built);
        println!(
          "{} => {} (unchanged)",
          entry_path.display(),
          shown.display()
        );
      }
      return Ok(Compiled {
        built: reused.built,
        wrote: reused.wrote,
        read: Some(reused.read),
      });
    }
    builds.forget();
    // The manifest says where to build, and what: read before building, so that a change
    // made while it builds is seen next time.
    let manifest = project_root.as_ref().map(|root| {
      let path = root.join(manifest::MANIFEST_FILENAME);
      let text = std::fs::read(&path);
      (path, text)
    });
    let entry = entry_path.clone();
    let root = project_root.clone();
    let users_graph = output.user.as_ref().map(|user| user.graph.clone());
    let build = self.build_to(entry_path, project_root, target, output, opt_level, debug)?;
    // Without everything it read there's nothing to say the build is the same.
    let unknown = |build: Build| {
      Ok(Compiled {
        built: build.built,
        wrote: build.wrote,
        read: None,
      })
    };
    // Which files the dependencies' modules are depends on their manifests and the lockfile.
    let mut package_files: Vec<(std::path::PathBuf, Vec<u8>)> = Vec::new();
    if let Some(root) = &root {
      let graph = match users_graph {
        Some(graph) => Ok(graph),
        None => deps::graph(root),
      };
      let Ok(graph) = graph else {
        return unknown(build);
      };
      for path in graph.files() {
        match std::fs::read(&path) {
          Ok(text) => package_files.push((path, text)),
          Err(_) => return unknown(build),
        }
      }
    }
    let mut read: Vec<(&Path, &[u8])> = vec![(&entry, build.source.as_bytes())];
    match &manifest {
      Some((path, Ok(text))) => read.push((path, text)),
      Some((_, Err(_))) => return unknown(build),
      None => {}
    }
    read.extend(
      package_files
        .iter()
        .map(|(p, t)| (p.as_path(), t.as_slice())),
    );
    read.extend(
      build
        .modules
        .iter()
        .map(|(p, t)| (p.as_path(), t.as_bytes())),
    );
    let mut library_files = Vec::new();
    for path in &build.library_files {
      match std::fs::read(path) {
        Ok(text) => library_files.push((path.as_path(), text)),
        Err(_) => return unknown(build),
      }
    }
    read.extend(library_files.iter().map(|(p, t)| (*p, t.as_slice())));
    let mut read: Vec<fingerprint::Read> = read
      .into_iter()
      .map(|(path, text)| fingerprint::Read::new(path, text))
      .collect();
    match &build.artifacts {
      Some(theirs) => read.extend(theirs.iter().cloned()),
      None => return unknown(build),
    }
    let wrote: Vec<&Path> = build.wrote.iter().map(|p| p.as_path()).collect();
    builds.record(&read, &wrote, &build.built, &build.warnings);
    Ok(Compiled {
      built: build.built,
      wrote: build.wrote,
      read: Some(read),
    })
  }

  /// Builds a program to `output`, as [`Compiler::compile_to`], every time.
  fn build_to(
    &self,
    entry_path: std::path::PathBuf,
    project_root: Option<std::path::PathBuf>,
    target: TargetLang,
    output: Output,
    #[cfg_attr(not(feature = "llvm"), allow(unused_variables))] opt_level: Option<
      codegen::OptLevel,
    >,
    #[cfg_attr(not(feature = "llvm"), allow(unused_variables))] debug: manifest::DebugInfo,
  ) -> Result<Build, String> {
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
    // As it was read, for the fingerprint, before tests are added to it.
    let read = source.clone();
    let mut parsed = parse(&source);
    if !parsed.errors.is_empty() {
      return Err(format_parse_errors(
        &source,
        &entry_path.to_string_lossy(),
        &parsed.errors,
      ));
    }
    let tests = output.tests;
    if tests.is_run() {
      source.push_str(tests.ending());
      parsed = parse(&source);
    }
    let ast = Root::cast(parsed.syntax())
      .ok_or_else(|| "Failed to generate AST from source".to_string())?;

    let std_backend = match target {
      TargetLang::Javascript => duckstruct_std::Backend::Js,
      TargetLang::Llvm => duckstruct_std::Backend::Llvm,
    };
    // The program, linked with the modules it uses (none, often) and checked as one.
    let label = entry_path.to_string_lossy();
    // Projects whose build it uses are built as they're come to.
    let artifacts = std::cell::RefCell::new(Some(Vec::new()));
    let build_artifact = |project: &Path, graph: &deps::Graph| {
      let root = project_root.as_deref().unwrap_or(Path::new("."));
      let mut user = match &output.user {
        Some(user) => user.clone(),
        None => User {
          graph: graph.clone(),
          artifacts: cache::output_dir(root)?.join("artifacts"),
          within: Vec::new(),
        },
      };
      user.within.push(deps::absolute(root));
      let (files, read) = self.artifact(project, user)?;
      let mut all = artifacts.borrow_mut();
      match (all.as_mut(), read) {
        (Some(all), Some(read)) => all.extend(read),
        _ => *all = None,
      }
      Ok(files)
    };
    let users_graph = output.user.as_ref().map(|user| &user.graph);
    let with = modules::With {
      graph: users_graph,
      build: Some(&build_artifact),
      quiet: false,
    };
    let (deps, mut checked) = modules::load_modules_and_check(
      &entry_path,
      project_root.as_deref(),
      &ast,
      std_backend,
      with,
      |imports, deps| modules::check_linked(ast.clone(), &label, imports, deps, std_backend, tests),
    )?;
    let artifacts = artifacts.take();
    let deps = Built::new(deps, self);
    // The project's own modules, by name with their files: a library's header declares
    // what each exports under it.
    #[cfg(feature = "llvm")]
    let module_files: Vec<(String, String)> = deps
      .iter()
      .filter(|m| !duckstruct_std::is_stdlib_module(&m.name))
      .map(|m| {
        let path = Path::new(&m.file.path);
        let path = project_root
          .as_deref()
          .and_then(|root| path.strip_prefix(root).ok())
          .unwrap_or(path);
        let file = path.to_string_lossy().trim_start_matches("./").to_string();
        (m.name.clone(), file)
      })
      .collect();
    // The C libraries its `extern` blocks name, linked natively.
    #[cfg(feature = "llvm")]
    let program_libraries: Vec<String> =
      libraries::named(&ast).into_iter().map(|(n, _)| n).collect();
    // A library's C function pointer types, for its header.
    #[cfg(feature = "llvm")]
    let mut pointer_types = header::pointer_types(&ast);
    #[cfg(feature = "llvm")]
    for m in deps
      .iter()
      .filter(|m| !duckstruct_std::is_stdlib_module(&m.name))
    {
      for (name, pointer) in header::pointer_types(&m.syntax) {
        pointer_types.entry(name).or_insert(pointer);
      }
    }
    let unknown_libraries = match std_backend {
      duckstruct_std::Backend::Llvm => libraries::unknown(&ast, project_root.as_deref())?,
      duckstruct_std::Backend::Js => packages::unknown(&ast, project_root.as_deref())?,
    };
    let elsewhere = output
      .is_worker
      .map(|is_worker| workers::elsewhere(&ast, is_worker));
    for d in unknown_libraries
      .into_iter()
      .chain(elsewhere.unwrap_or_default())
    {
      checked.diagnostics.push(d);
    }
    let tycheck = Built::new(checked, self);
    if tycheck.diagnostics.has_errors() {
      return Err(format_tycheck_errors_with(
        &source,
        &label,
        &tycheck,
        modules::source_files(&deps),
      ));
    }
    if let Some(mistakes) =
      stdlib_mistakes(&tycheck, &deps, std_backend, self.build_cache.as_deref())
    {
      return Err(mistakes);
    }
    let mut warnings: String = deps.iter().map(|m| m.warnings.as_str()).collect();
    warnings.push_str(&print_warnings_with(
      &source,
      &label,
      &tycheck,
      modules::source_files(&deps),
    ));
    // The files it read (the standard library's are part of `ds`).
    let modules = deps
      .iter()
      .filter(|m| m.file.uri.is_some())
      .map(|m| {
        (
          std::path::PathBuf::from(&m.file.path),
          m.file.source.clone(),
        )
      })
      .collect();
    let build = |built: std::path::PathBuf,
                 wrote: Vec<std::path::PathBuf>,
                 library_files: Vec<std::path::PathBuf>| Build {
      built,
      wrote,
      source: read,
      modules,
      library_files,
      artifacts,
      warnings,
    };
    let global_external_fns = duckstruct_std::external_functions_for_backend(std_backend);

    match target {
      TargetLang::Javascript => {
        let (mut js, needs_a_page) = js_program(&tycheck, &global_external_fns);
        if needs_a_page && output.quiet && !output.tests.is_run() && output.user.is_none() {
          return Err(format!(
            "{} uses the page it's in, so only a page can run it. Build it with `ds build` (or `ds compile`, for a file on its own), and load the JavaScript in a page: <script type=\"module\" src=\"index.js\"></script>",
            entry_path.display()
          ));
        }
        // (What tests a program has are run without a page, and so without what's only for one.)
        let (mut read, mut written) = (Vec::new(), vec![output_path.clone()]);
        if !output.tests.is_run() {
          let own = packages::named(&ast).into_iter().map(|(n, _)| n).collect();
          let named = named_by_package(
            own,
            &deps,
            project_root.as_deref(),
            users_graph,
            packages::named,
          );
          let folder = output_path.parent().unwrap_or(Path::new("."));
          let (imports, files, copies) = packages::imports(&packages::used(&named)?, folder)?;
          js.insert_str(0, &imports);
          read.extend(files);
          written.extend(copies);
        }
        std::fs::write(&output_path, js)
          .map_err(|err| format!("Failed to write to file: {}", err))?;
        wrote(&output_path);
        Ok(build(output_path, written, read))
      }
      #[cfg(not(feature = "llvm"))]
      TargetLang::Llvm => Err(
        "LLVM backend requires building with --features llvm and having LLVM installed".to_string(),
      ),
      #[cfg(feature = "llvm")]
      TargetLang::Llvm => {
        // Its object file can be made in parts when it's linked here, with no C library whose
        // names could be the same as the program's.
        let in_parts = output.executable.is_some()
          && program_libraries.is_empty()
          && deps
            .iter()
            .filter(|m| m.file.uri.is_some())
            .all(|m| libraries::named(&m.syntax).is_empty());
        let opt_level = opt_level.unwrap_or_default();
        let mut generator = LlvmGenerator::new(&tycheck);
        if in_parts {
          generator = generator.with_parts(self.part_size);
        }
        // In units that are kept, where it's asked for, and always for a program that isn't optimized.
        let in_units = match opt_level {
          codegen::OptLevel::Full => in_parts && self.incremental,
          codegen::OptLevel::None => output.executable.is_some(),
        };
        let cache = self.build_cache.as_ref().filter(|_| in_units);
        generator = generator.with_units(cache.map(|cache| {
          codegen::llvm::Units {
            cache: cache.join("units"),
            libraries: deps
              .iter()
              .filter(|m| m.file.path.starts_with("std::"))
              .map(|m| m.name.clone())
              .collect(),
            least: self.incremental_from,
          }
        }));
        let generator = generator
          .with_external_functions(llvm_externals(global_external_fns, &deps))
          .with_memory_report(self.memory_report)
          .with_address_sanitizer(self.address_sanitizer)
          .with_thread_sanitizer(self.thread_sanitizer)
          .with_wide_loops(self.wide_loops)
          .with_processor(self.processor)
          .with_opt_level(opt_level)
          // The standard library's sources, and the prelude, beside the build: in
          // `index-sources` beside `index.ll`.
          .with_debug_variables(debug == manifest::DebugInfo::Full)
          .with_debug_info((debug != manifest::DebugInfo::None).then(|| {
            let stem = output_path
              .file_stem()
              .unwrap_or_default()
              .to_string_lossy();
            output_path.with_file_name(format!("{stem}-sources"))
          }))
          .with_library(output.library.is_some());
        let obj_path = output_path.with_extension("o");
        let needs = generator.compile_to_files(&output_path, &obj_path)?;
        // C's names for what it calls: the exports, and each exported type's `_free`.
        let exports: Vec<String> = tycheck
          .hir_db
          .exports()
          .iter()
          .map(|e| e.name.clone())
          .chain(tycheck.hir_db.freed_types().iter().map(|t| t.free_name()))
          .collect();
        wrote(&output_path);
        wrote(&obj_path);
        let Some(name) = output.executable else {
          return Ok(build(
            obj_path.clone(),
            vec![output_path, obj_path],
            Vec::new(),
          ));
        };
        let exe_path = output_path.with_file_name(name);
        let modules: Vec<&str> = deps.iter().map(|m| m.name.as_str()).collect();
        // Its own, and those of its modules' files, each with the folder of the package
        // it's part of.
        let named_libraries = named_by_package(
          program_libraries,
          &deps,
          project_root.as_deref(),
          users_graph,
          libraries::named,
        );
        let foreign = libraries::used(&named_libraries)?;
        let library_files = link::link_executable(
          &obj_path,
          &exe_path,
          &modules,
          &needs,
          &foreign,
          output.library.as_ref().map(|_| exports.as_slice()),
        );
        for part in &needs.own_objects {
          let _ = std::fs::remove_file(part);
        }
        let library_files = library_files?;
        wrote(&exe_path);
        // A library's header, beside it.
        let mut written = vec![output_path, obj_path, exe_path.clone()];
        // The debuggers' scripts that show its values as `print` writes them, which read
        // the types its debug info describes.
        if debug == manifest::DebugInfo::Full {
          use codegen::llvm::printers;
          let program = exe_path.file_name().unwrap_or_default().to_string_lossy();
          for (name, text) in [
            (printers::gdb_script_name(&program), printers::gdb_script()),
            (printers::LLDB_SCRIPT.to_string(), printers::lldb_script()),
          ] {
            let path = exe_path.with_file_name(name);
            if std::fs::read_to_string(&path).ok().as_deref() != Some(text.as_str()) {
              std::fs::write(&path, text)
                .map_err(|e| format!("couldn't write {}: {}", path.display(), e))?;
            }
            wrote(&path);
            written.push(path);
          }
        }
        if let Some(library) = &output.library {
          let text = header::library_header(
            library,
            tycheck.hir_db.exports(),
            tycheck.hir_db.export_types(),
            &tycheck.hir_db,
            &pointer_types,
            &module_files,
          )?;
          let path = exe_path.with_file_name(format!("{}.h", library));
          std::fs::write(&path, text)
            .map_err(|e| format!("couldn't write {}: {}", path.display(), e))?;
          wrote(&path);
          written.push(path);
        }
        Ok(build(exe_path, written, library_files))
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
    tycheck.host_names = Some(duckstruct_std::browser_members);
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

  /// A standard library module found without mistakes is found so by another `Compiler`
  /// using the same cache, which keeps nothing another `ds` left there.
  #[test]
  fn std_modules_without_mistakes_are_remembered_in_the_cache() {
    let cache = tempfile::tempdir().expect("temp dir");
    let other_ds = cache.path().join("std-checked").join("another-ds");
    std::fs::create_dir_all(&other_ds).expect("made");
    let backend = duckstruct_std::Backend::Llvm;
    let checked = CheckedModules::new(backend, Some(cache.path()));
    let dir = checked
      .dir
      .clone()
      .expect("this ds can be told from another");
    // A name no module has, so that nothing else in this process has noted it.
    assert!(!checked.without_mistakes("remembered-test"));
    checked.note_without_mistakes("remembered-test");
    assert!(dir.join("llvm-remembered-test").is_file());
    assert!(!other_ds.exists());
    assert!(CheckedModules::new(backend, Some(cache.path())).without_mistakes("remembered-test"));
    // For that backend only, and only what was noted.
    let js = CheckedModules::new(duckstruct_std::Backend::Js, Some(cache.path()));
    assert!(!js.without_mistakes("remembered-test"));
    assert!(!checked.without_mistakes("remembered-test-2"));
    // Without a cache, in this process.
    let here = CheckedModules::new(backend, None);
    assert!(!here.without_mistakes("remembered-test-3"));
    here.note_without_mistakes("remembered-test-3");
    assert!(CheckedModules::new(backend, None).without_mistakes("remembered-test-3"));
  }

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

  /// `self` (or any unannotated parameter) has only the shape its uses so far gave it, so
  /// reading `self.year` and then passing `self` to a `D` parameter isn't a mismatch: what
  /// it really is is checked at each call.
  #[test]
  fn a_learned_parameter_can_be_passed_where_a_struct_is_wanted() {
    let source = "struct D { year: number }
f label(d: D): string = \"y\" + d.year
trait Show { f show(self); }
impl Show for D { f show(self) = \"\" + self.year + label(self) }
f twice(x) = { let y = x.year; label(x) + label(x) }
let a = D { year: 1 }.show()
let b = twice(D { year: 2 })
";
    let out = Compiler::new().compile_js(source);
    assert!(out.is_ok(), "compile should succeed, got: {:?}", out.err());
    // A call with something that isn't one is still reported.
    let out = Compiler::new()
      .compile_js("struct D { year: number }\nstruct E { year: number }\nf label(d: D) = d.year\nf g(x) = { let y = x.year; label(x) }\nlet a = g(E { year: 1 })\n");
    assert!(out.is_err(), "a call with an `E` is a mistake");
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

  /// The example in docs/design/browser.md: what it doesn't use of `browser` isn't in it, and
  /// neither is any of what the checker alone needs.
  #[test]
  fn js_has_only_what_it_uses_of_the_browser() {
    let source = "use browser::{ document }
use task::{ channel }

let clicks: Channel<number> = channel()

let button = document.create_element(\"button\")
button.add_event_listener(\"click\", f(e) = clicks.send(e.detail))
document.body.expect(\"the page has no body\").append(button)

while true |0| |count| {
  button.text_content = \"clicked ${count} times\"
  match await clicks.recv() {
    Option::Some(value) => count + 1,
    Option::None => break count,
  }
}
";
    let js = Compiler::new()
      .compile_js_source(source, &plain())
      .expect("compiles")
      .js;
    for name in ["textContent", "createElement(", "addEventListener("] {
      assert!(js.contains(name), "{}: {}", name, js);
    }
    for name in [
      "text_content",
      "querySelector",
      "HTMLInputElement",
      "EventOf",
      "browser$",
    ] {
      assert!(!js.contains(name), "{}: {}", name, js);
    }
    // (Under 10 KB as a server sends it, compressed: it's about a quarter.)
    assert!(js.len() < 39_000, "{} bytes", js.len());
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

  /// A program that uses one of `math`'s methods, on a number or on what may be one, has that one and what it
  /// calls, and no other.
  #[test]
  fn js_has_only_the_methods_a_program_uses() {
    let compiled = |source: &str| {
      let source = format!("use math::{{ Math }}\n{source}\n");
      let out = Compiler::new().compile_js_source(&source, &plain());
      out.expect("compile ok").js
    };
    let unknown =
      "f size(x) = x.cbrt()\nprint([size(27.0)])\nprint([1.5, \"a\"].flat_map(f(x) = [size(8.0)]))";
    for source in ["f size(x: f64) = x.cbrt()\nprint([size(27.0)])", unknown] {
      let js = compiled(source);
      assert!(js.contains("Math.cbrt("), "{js}");
      for other in [
        "Math.sinh(",
        "math$__stirling",
        "math$erf_of",
        "Duckstruct.Lib.Math",
      ] {
        assert!(!js.contains(other), "{other} in {js}");
      }
    }
    // Its trait asked about, it's all of them that a value has.
    assert!(
      compiled("f is_math(x) = x is Math\nprint(is_math(1))\nprint(is_math(\"a\"))")
        .contains("math$__stirling")
    );
    // A struct's own methods too.
    let product = "use complex::{ Complex }\nlet z = Complex { re: 1, im: 2 }\n";
    let js = compiled(&format!("{product}print(z * z)"));
    assert!(js.contains("complex$Complex$mul"), "{js}");
    for other in ["complex$__ln_of", "complex$__times", "conj"] {
      assert!(
        !js.contains(&format!("function {other}")),
        "{other} in {js}"
      );
    }
    let by_value = compiled(&format!("{product}print([\"a\", z].flat_map(f(x) = [if x is Complex {{ x.ln() }} else {{ x }}]))\nf log(x) = x.ln()\nprint([z, 1.5].flat_map(f(x) = [log(x)]))"));
    assert!(by_value.contains("function complex$__ln_of"), "{by_value}");
  }

  /// The exact methods of known numbers are worked out when compiling; `exp`, `ln`,
  /// `log2`, `log10`, `pow` and trigonometry are left to the platform's own functions, when the program
  /// runs, as they can differ from platform to platform in the last digit.
  #[test]
  fn js_only_exact_math_of_known_numbers_is_worked_out() {
    let out = Compiler::new()
      .compile_js_source(
        "use math::{ Math }\nprint((-2.5).round())\nprint((7.5).floor())\nprint((-3).abs())\n\
         print((2.5).round_even())\nprint((0.1).fma(10, -1))\n\
         print((1).exp())\nprint((10).ln())\nprint((2).pow(0.5))\nprint((10).log2())\n\
         print((1).sin())\nprint((1).atan2(2))\n",
        &plain(),
      )
      .expect("compile ok");
    for folded in [
      "console.log(-3)",
      "console.log(7)",
      "console.log(3)",
      "console.log(2)",
      "console.log(0.00000000000000005551115123125783)",
    ] {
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

  /// A project whose entry uses `lib/one.ds`, built to JavaScript in a directory of its
  /// own, with a cache to keep builds in.
  struct Project {
    dir: tempfile::TempDir,
  }

  impl Project {
    fn new(module: &str) -> Self {
      let dir = tempfile::tempdir().unwrap();
      let root = dir.path().join("project");
      std::fs::create_dir_all(root.join("lib")).unwrap();
      std::fs::write(
        root.join(manifest::MANIFEST_FILENAME),
        "entrypoint = \"main.ds\"\n",
      )
      .unwrap();
      std::fs::write(
        root.join("main.ds"),
        "use root::lib::one::{ one }\nprint(one())\n",
      )
      .unwrap();
      let project = Self { dir };
      project.write("lib/one.ds", module);
      project
    }

    fn root(&self) -> std::path::PathBuf {
      self.dir.path().join("project")
    }

    fn write(&self, file: &str, text: &str) {
      std::fs::write(self.root().join(file), text).unwrap();
    }

    /// Builds it, giving what it built and when that was written.
    fn build(&self, tests: bool) -> (std::path::PathBuf, std::time::SystemTime) {
      let compiler = Compiler::new().reusing_builds_in(Some(self.dir.path().join("cache")));
      let root = self.root();
      let out = self.dir.path().join("out");
      let run = |entry| match tests {
        false => compiler.compile_to_run(entry, Some(root.clone()), TargetLang::Javascript, &out),
        true => compiler.compile_tests(entry, Some(root.clone()), TargetLang::Javascript, &out),
      };
      let built = run(root.join("main.ds")).expect("compile ok");
      let written = std::fs::metadata(&built).unwrap().modified().unwrap();
      (built, written)
    }
  }

  #[test]
  fn an_unchanged_build_is_reused() {
    let project = Project::new("pub f one() = 1\n");
    let (built, first) = project.build(false);
    std::thread::sleep(std::time::Duration::from_millis(20));
    let (again, second) = project.build(false);
    assert_eq!(std::path::absolute(&built).unwrap(), again);
    assert_eq!(first, second, "built again");
    assert!(std::fs::read_to_string(&again)
      .unwrap()
      .contains("console.log"));
  }

  #[test]
  fn a_changed_module_is_built_again() {
    let project = Project::new("pub f one() = 1\n");
    let (built, _) = project.build(false);
    assert!(!std::fs::read_to_string(&built).unwrap().contains('2'));
    project.write("lib/one.ds", "pub f one() = 2\n");
    let (again, _) = project.build(false);
    assert!(std::fs::read_to_string(&again).unwrap().contains('2'));
    // And back: what it read is what it was, but what it wrote isn't.
    project.write("lib/one.ds", "pub f one() = 1\n");
    let (back, _) = project.build(false);
    assert!(!std::fs::read_to_string(&back).unwrap().contains('2'));
  }

  #[test]
  fn a_changed_manifest_or_entry_is_built_again() {
    let project = Project::new("pub f one() = 1\n");
    let (_, first) = project.build(false);
    std::thread::sleep(std::time::Duration::from_millis(20));
    project.write(
      manifest::MANIFEST_FILENAME,
      "entrypoint = \"main.ds\"\n# changed\n",
    );
    let (_, second) = project.build(false);
    assert_ne!(first, second, "reused after the manifest changed");
    std::thread::sleep(std::time::Duration::from_millis(20));
    project.write("main.ds", "use root::lib::one::{ one }\nprint(one() + 1)\n");
    let (_, third) = project.build(false);
    assert_ne!(second, third, "reused after the entry changed");
  }

  #[test]
  fn a_programs_tests_are_another_build() {
    let project = Project::new("pub f one() = 1\n");
    let (_, program) = project.build(false);
    std::thread::sleep(std::time::Duration::from_millis(20));
    let (_, tests) = project.build(true);
    assert_ne!(program, tests, "the program reused as its tests");
  }

  /// A project's workers are built beside its page, and its packages copied there.
  #[test]
  fn workers_and_packages_are_beside_the_page() {
    let project = Project::new("pub extern \"js\" from \"a\" {\n  f one(): i32\n}\n");
    let manifest = "entrypoint = \"main.ds\"\n[packages]\na = { file = \"a.js\" }\n[workers]\ncounter = \"counter.ds\"\n";
    project.write(manifest::MANIFEST_FILENAME, manifest);
    project.write("a.js", "export const one = () => 1;\n");
    project.write("counter.ds", "use browser::{ worker }\nworker.close()\n");
    let root = project.root();
    let build = || {
      Compiler::new().compile_file(
        root.join("main.ds"),
        Some(root.clone()),
        TargetLang::Javascript,
      )
    };
    build().expect("compile ok");
    let wrote = |file: &str| std::fs::read_to_string(root.join("output/js").join(file)).unwrap();
    assert!(
      wrote("index.js").starts_with("import * as __ds_from_0 from \"./packages/a.js\";\n"),
      "{}",
      wrote("index.js")
    );
    assert_eq!(wrote("packages/a.js"), "export const one = () => 1;\n");
    assert!(wrote("counter.js").contains("globalThis.close()"));

    // What each hasn't got is said where it's asked for.
    project.write(
      "counter.ds",
      "use browser::{ document }\nprint(document.title)\n",
    );
    let problem = build().expect_err("a worker has no document");
    assert!(
      problem.contains("a worker has no `document`"),
      "{}",
      problem
    );
    project.write("counter.ds", "print(1)\n");
    project.write("main.ds", "use browser::{ worker }\nworker.close()\n");
    let problem = build().expect_err("a page has no worker");
    assert!(problem.contains("a page has no `worker`"), "{}", problem);
    project.write(
      "main.ds",
      "extern \"js\" from \"b\" {\n  let b: i32\n}\nprint(b)\n",
    );
    let problem = build().expect_err("no such package");
    assert!(problem.contains("there's no package `b`"), "{}", problem);
  }

  #[test]
  fn a_failed_build_isnt_reused() {
    let project = Project::new("pub f one() = 1\n");
    let (_, first) = project.build(false);
    project.write("lib/one.ds", "pub f one() = \n");
    let compiler = Compiler::new().reusing_builds_in(Some(project.dir.path().join("cache")));
    let root = project.root();
    let failed = compiler.compile_to_run(
      root.join("main.ds"),
      Some(root.clone()),
      TargetLang::Javascript,
      &project.dir.path().join("out"),
    );
    assert!(failed.is_err());
    // Back as it was, it's built again: the build that failed forgot the one before.
    std::thread::sleep(std::time::Duration::from_millis(20));
    project.write("lib/one.ds", "pub f one() = 1\n");
    let (_, again) = project.build(false);
    assert_ne!(first, again, "reused after a failed build");
  }
}
