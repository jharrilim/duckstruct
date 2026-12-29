//! `test` command: runs the tests in a project's files.
//!
//! Each file with tests is built as a program of its own, which runs them in turn. What
//! stops a test (a failed `assert`, an index out of range) stops the program, so it's then
//! started again from the next test. The program says which test it's at on lines of its
//! own, which start with a word made up for the run: see `testing.c` and `testing.js`.

use std::path::{Path, PathBuf};
use std::process::Stdio;
use std::time::{Duration, Instant};

use ast::stmt::Stmt;
use compile::manifest::{self, Backend};
use compile::{Compiler, TargetLang};

use super::run::{backend_of, command, project_around};
use super::runner::{self, files, made_up_word, paint, watch, GREEN, RED};

pub struct Options {
  pub path: Option<PathBuf>,
  /// The tests of every project in the workspace.
  pub workspace: bool,
  pub target: Option<Backend>,
  /// What to build the tests for: dev, unless `--release`.
  pub profile: manifest::Profile,
  /// Optimize them in units that are kept.
  pub incremental: bool,
  /// Give the tests debug info, whatever the profile says.
  pub debug: bool,
  /// Run only the tests whose names have this in them.
  pub only: Option<String>,
  /// How long a test may take, in seconds.
  pub timeout: u64,
}

#[derive(Default)]
struct Counts {
  passed: usize,
  failed: usize,
}

/// Runs the tests, saying how they went. The status to exit with: 1 if any failed, or a file
/// with tests didn't compile.
pub fn run(options: Options) -> i32 {
  let files = match files(options.path.as_deref(), options.workspace) {
    Ok(files) => files,
    Err(err) => {
      super::compile::report(&err);
      return 1;
    }
  };
  let started = Instant::now();
  let mut counts = Counts::default();
  let mut broken = 0;
  let mut tested = 0;
  let mut without_llvm = false;
  for file in &files {
    let Ok(source) = std::fs::read_to_string(file) else {
      continue;
    };
    if !has_tests(&source) {
      continue;
    }
    tested += 1;
    let backends = match backends(file, &options) {
      Ok(backends) => backends,
      Err(err) => {
        broken += 1;
        super::compile::report(&err);
        continue;
      }
    };
    // Modules for both backends are tested on both, where this `ds` can.
    let on_both = backends.len() > 1;
    let mut said: Vec<String> = Vec::new();
    for backend in backends {
      if on_both && backend == Backend::Llvm && !cfg!(feature = "llvm") {
        without_llvm = true;
        continue;
      }
      match run_file(file, backend, on_both, &options) {
        Ok(of_file) => {
          counts.passed += of_file.passed;
          counts.failed += of_file.failed;
        }
        // (What's wrong for both is said once.)
        Err(err) if said.contains(&err) => {}
        Err(err) => {
          broken += usize::from(said.is_empty());
          super::compile::report(&err);
          said.push(err);
        }
      }
    }
  }
  if tested == 0 {
    println!(
      "No tests found. Write one in any file: test \"adds numbers\" {{ assert(1 + 1 == 2) }}"
    );
    return 0;
  }
  let of = match &options.only {
    Some(text) => format!(" with \"{}\" in their names", text),
    None => String::new(),
  };
  let mut parts = vec![format!("{} passed", counts.passed)];
  if counts.failed > 0 {
    parts.push(paint(&format!("{} failed", counts.failed), RED));
  }
  if broken > 0 {
    let files = if broken == 1 { "file" } else { "files" };
    parts.push(paint(&format!("{} {} didn't compile", broken, files), RED));
  }
  if without_llvm {
    println!("\nThis `ds` was built without LLVM: modules for both backends were tested only in JavaScript");
  }
  println!(
    "\n{}{} ({:.1} s)",
    parts.join(", "),
    of,
    started.elapsed().as_secs_f64()
  );
  i32::from(counts.failed > 0 || broken > 0)
}

/// What to build the tests of `file` for: what was asked, or else what its project is for.
fn backends(file: &Path, options: &Options) -> Result<Vec<Backend>, String> {
  match (options.target, project_around(file)) {
    (Some(target), _) => Ok(vec![target]),
    (None, Some(root)) => Ok(manifest::load_manifest(&root)?.backends()),
    (None, None) => backend_of(None).map(|backend| vec![backend]),
  }
}

/// Whether a file has tests.
fn has_tests(source: &str) -> bool {
  runner::has(source, "test ", |stmt| matches!(stmt, Stmt::Test(_)))
}

/// Runs the tests of `file` on `backend`, saying which that is if `on_both`.
fn run_file(
  file: &Path,
  backend: Backend,
  on_both: bool,
  options: &Options,
) -> Result<Counts, String> {
  let root = project_around(file);
  let mut purpose = super::run::purpose("test", options.profile, options.incremental);
  if on_both {
    purpose = format!("{purpose}-{}", backend.as_str());
  }
  let dir = compile::run_dir(file, root.as_deref(), &purpose)?;
  // Its path as it's given, so that messages have it.
  let program = Compiler::new()
    .reusing_builds()
    .with_profile(options.profile)
    .with_incremental(options.incremental)
    .with_debug(options.debug)
    .compile_tests(file.to_path_buf(), root, TargetLang::from(backend), &dir)?;
  match on_both {
    true => println!("{} ({})", file.display(), backend.as_str()),
    false => println!("{}", file.display()),
  }
  let word = made_up_word();
  let mut counts = Counts::default();
  let mut from = 0;
  loop {
    let mut test = command(&program, backend);
    test
      .env("DS_TEST_WORD", &word)
      .env("DS_TEST_FROM", from.to_string())
      .env("DS_TEST_ONLY", options.only.as_deref().unwrap_or(""))
      .stdin(Stdio::null())
      .stdout(Stdio::piped())
      .stderr(Stdio::piped());
    let ran = watch(test, &word, Duration::from_secs(options.timeout))?;
    for name in &ran.passed {
      println!("  {}  {}", paint("ok", GREEN), name);
    }
    counts.passed += ran.passed.len();
    let Some(failure) = ran.failure else {
      return Ok(counts);
    };
    counts.failed += 1;
    println!("  {}  {}", paint("FAIL", RED), failure.name);
    for line in failure.output.lines() {
      println!("        {}", line);
    }
    // On from the one that failed, unless that was outside a test: it would fail again.
    match ran.next {
      Some(next) => from = next,
      None => return Ok(counts),
    }
  }
}
