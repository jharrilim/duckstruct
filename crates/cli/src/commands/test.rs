//! `test` command: runs the tests in a project's files.
//!
//! Each file with tests is built as a program of its own, which runs them in turn. What
//! stops a test (a failed `assert`, an index out of range) stops the program, so it's then
//! started again from the next test. The program says which test it's at on lines of its
//! own, which start with a word made up for the run: see `testing.c` and `testing.js`.

use std::io::Read;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

use compile::manifest::{self, Backend};
use compile::{workspace, Compiler, TargetLang};

use super::run::{backend_of, command, not_started, project_around, shown};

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

/// A test that failed, and everything it wrote.
struct Failure {
  name: String,
  output: String,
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

const RED: &str = "31";
const GREEN: &str = "32";

fn paint(text: &str, color: &str) -> String {
  use std::io::IsTerminal;
  if std::env::var_os("NO_COLOR").is_some() || !std::io::stdout().is_terminal() {
    return text.to_string();
  }
  format!("\x1b[{}m{}\x1b[0m", color, text)
}

/// The `.ds` files to look for tests in: one, or those in a directory but not in hidden
/// ones, `node_modules`, or the project's output. Or those of every project of the workspace.
fn files(path: Option<&Path>, workspace: bool) -> Result<Vec<PathBuf>, String> {
  let here = std::env::current_dir().map_err(|e| format!("No current directory: {}", e))?;
  let root = match path {
    None if workspace => {
      let mut found = Vec::new();
      for project in super::workspace_here()? {
        files_in(&project, &mut found)?;
      }
      return Ok(found);
    }
    Some(path) if !path.exists() => return Err(format!("There's no {}", path.display())),
    Some(path) if path.is_file() => return Ok(vec![path.to_path_buf()]),
    Some(path) => path.to_path_buf(),
    None => manifest::find_manifest_dir(&here).unwrap_or_else(|_| here.clone()),
  };
  let mut found = Vec::new();
  match super::members_listed_in(&root)? {
    Some(members) => {
      for project in members {
        files_in(&project, &mut found)?;
      }
    }
    None => files_in(&root, &mut found)?,
  }
  Ok(found.iter().map(|f| shown(f, &here)).collect())
}

/// Adds the `.ds` files in the directory `root` to `all`, in order: not its project's output, nor,
/// when it's a project's own folder, those of the other projects in its workspace.
pub(super) fn files_in(root: &Path, all: &mut Vec<PathBuf>) -> Result<(), String> {
  let full = root.canonicalize().unwrap_or_else(|_| root.to_path_buf());
  let project = project_around(root);
  let mut others = Vec::new();
  if project.as_ref() == Some(&full) {
    if let Some(top) = workspace::root_of(&full)? {
      others = workspace::projects(&top)?;
      others.retain(|other| *other != full && other.starts_with(&full));
    }
  }
  let output = project
    .and_then(|project| {
      let m = manifest::load_manifest(&project).ok()?;
      Some(project.join(m.output.as_deref().unwrap_or(manifest::DEFAULT_OUTPUT_DIR)))
    })
    .and_then(|dir| dir.canonicalize().ok());
  let mut found = Vec::new();
  super::fmt::sources_in(root, &mut found)?;
  others.extend(output);
  found.retain(|file| {
    let full = file.canonicalize().ok();
    !full.is_some_and(|file| others.iter().any(|other| file.starts_with(other)))
  });
  found.sort();
  all.extend(found);
  Ok(())
}

/// What to build the tests of `file` for: what was asked, or else what its project is for.
fn backends(file: &Path, options: &Options) -> Result<Vec<Backend>, String> {
  match (options.target, project_around(file)) {
    (Some(target), _) => Ok(vec![target]),
    (None, Some(root)) => Ok(manifest::load_manifest(&root)?.backends()),
    (None, None) => backend_of(None).map(|backend| vec![backend]),
  }
}

/// Whether a file has tests. One with mistakes that keep it from being parsed does if it
/// looks like it: compiling it says what they are.
fn has_tests(source: &str) -> bool {
  if !source.contains("test ") {
    return false;
  }
  let parsed = parser::parse(source);
  ast::Root::cast(parsed.syntax())
    .is_some_and(|root| root.stmts().any(|s| matches!(s, ast::stmt::Stmt::Test(_))))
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

/// A word nothing a program prints starts a line with.
fn made_up_word() -> String {
  let now = SystemTime::now()
    .duration_since(UNIX_EPOCH)
    .unwrap_or_default();
  format!("\u{1}ds-test-{:x}-{:x}", std::process::id(), now.as_nanos())
}

struct Ran {
  passed: Vec<String>,
  failure: Option<Failure>,
  /// After a test that failed, where to go on from.
  next: Option<usize>,
}

/// What a program has written so far.
#[derive(Default)]
struct Written {
  out: Vec<u8>,
  err: Vec<u8>,
  /// Where the line of `out` still being written starts.
  line: usize,
  /// How many of its lines say which test it's at.
  events: usize,
}

impl Written {
  fn add(&mut self, out: &[u8], word: &str) {
    self.out.extend_from_slice(out);
    while let Some(end) = self.out[self.line..].iter().position(|b| *b == b'\n') {
      if self.out[self.line..].starts_with(word.as_bytes()) {
        self.events += 1;
      }
      self.line += end + 1;
    }
  }
}

/// Runs `test`, following which test it's at, until it ends or a test takes longer than
/// `limit`.
fn watch(mut test: Command, word: &str, limit: Duration) -> Result<Ran, String> {
  let mut child = test.spawn().map_err(|e| not_started(&test, &e))?;
  let written = Arc::new(Mutex::new(Written::default()));
  let reader = |mut from: Box<dyn Read + Send>, to_err: bool| {
    let written = Arc::clone(&written);
    let word = word.to_string();
    std::thread::spawn(move || {
      let mut buffer = [0; 8192];
      while let Ok(n @ 1..) = from.read(&mut buffer) {
        let mut written = written.lock().expect("no reader panics");
        match to_err {
          true => written.err.extend_from_slice(&buffer[..n]),
          false => written.add(&buffer[..n], &word),
        }
      }
    })
  };
  let out = reader(Box::new(child.stdout.take().expect("piped")), false);
  let err = reader(Box::new(child.stderr.take().expect("piped")), true);

  // A test is timed from when its line comes, and so is what's between tests.
  let mut events = 0;
  let mut since = Instant::now();
  let mut timed_out = false;
  let status = loop {
    if let Some(status) = child.try_wait().map_err(|e| e.to_string())? {
      break status;
    }
    let now = written.lock().expect("no reader panics").events;
    if now != events {
      events = now;
      since = Instant::now();
    }
    if since.elapsed() > limit {
      timed_out = true;
      let _ = child.kill();
      break child.wait().map_err(|e| e.to_string())?;
    }
    std::thread::sleep(Duration::from_millis(2));
  };
  let _ = (out.join(), err.join());
  let written = written.lock().expect("no reader panics");
  let why = if timed_out {
    let seconds = limit.as_secs();
    let unit = if seconds == 1 { "second" } else { "seconds" };
    Some(format!("took longer than {} {}", seconds, unit))
  } else if status.success() {
    None
  } else {
    Some(match status.code() {
      Some(1) => String::new(),
      Some(code) => format!("ended with status {}", code),
      None => "crashed".to_string(),
    })
  };
  Ok(read(
    &String::from_utf8_lossy(&written.out),
    &String::from_utf8_lossy(&written.err),
    word,
    why,
  ))
}

/// What happened, from what the program wrote. `why` is how it ended, if not well (empty when
/// it will have said itself).
fn read(out: &str, err: &str, word: &str, why: Option<String>) -> Ran {
  let mut passed = Vec::new();
  // The test or group it's in, and what it wrote since.
  let mut at: Option<(Option<usize>, String)> = None;
  let mut said = String::new();
  let mut done = false;
  for line in out.lines() {
    let Some(event) = line.strip_prefix(word) else {
      said.push_str(line);
      said.push('\n');
      continue;
    };
    let (what, rest) = event
      .trim_start()
      .split_once(' ')
      .unwrap_or((event.trim(), ""));
    match what {
      "start" => {
        let (number, name) = rest.split_once(' ').unwrap_or((rest, ""));
        at = Some((number.parse().ok(), name.to_string()));
        said.clear();
      }
      "end" => {
        if let Some((_, name)) = at.take() {
          passed.push(name);
        }
        said.clear();
      }
      "group" => {
        at = Some((None, rest.to_string()));
        said.clear();
      }
      "done" => done = true,
      _ => {}
    }
  }
  // It ended without its tests being done: a `process.exit`, say.
  let why = why.or_else(|| (!done).then(|| "ended before the test did".to_string()));
  let Some(why) = why else {
    return Ran {
      passed,
      failure: None,
      next: None,
    };
  };
  // Each test starts with the word on stderr too.
  let last = err.rsplit(&format!("{}\n", word)).next().unwrap_or(err);
  let mut output = said + last;
  if !output.is_empty() && !output.ends_with('\n') {
    output.push('\n');
  }
  output.push_str(&why);
  let (number, name) = match at {
    Some((Some(number), name)) => (Some(number), name),
    Some((None, group)) => (None, format!("{} (outside its tests)", group)),
    None => (None, "outside a test".to_string()),
  };
  Ran {
    passed,
    failure: Some(Failure { name, output }),
    next: number.map(|n| n + 1),
  }
}
