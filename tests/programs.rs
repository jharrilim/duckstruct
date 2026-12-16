//! Runs every program in `tests/programs/` through each backend and compares what it
//! prints with the expected output in the matching `.out` file. Both backends are checked
//! against the same file, so they also check each other.
//!
//! - JavaScript: compiled with `ds`'s file path and run with `node` (skipped, with a
//!   message, when `node` isn't installed).
//! - LLVM: compiled as a linked executable through a temporary project, like `ds compile`
//!   on a project with `link = true`. Only with `--features llvm` (run it with
//!   `runt docker test --llvm`).
//!
//! Each program runs in its own temporary directory, so it can write and read files.
//!
//! A program can opt out of one backend for a known gap with a leading comment line:
//! `// skip-llvm: reason` or `// skip-js: reason`.
//!
//! A program that ends with an error has a `name.err` too: what it must write to stderr,
//! ending with status 1 (a `?` at the top level on an `Err`).
//!
//! A directory `name/` is a program with modules: its `main.ds`, and the modules beside it
//! (in subdirectories too), which it uses as `use shapes::{ ... }`. Its expected output is
//! `name.out`, next to the directory.

use std::fs;
use std::path::Path;
use std::process::Command;

use compile::{Compiler, TargetLang};

#[path = "support/parallel.rs"]
mod parallel;
mod random;
#[cfg(feature = "llvm")]
mod tls;

struct Program {
  name: String,
  /// The modules beside `main.ds`, for a directory: each path (relative to it) and source.
  modules: Vec<(std::path::PathBuf, String)>,

  source: String,
  expected: String,
  /// What it writes to stderr as it ends with status 1, if it fails on purpose.
  failure: Option<String>,
  /// What a native build writes after that: the functions it failed in (a `.backtrace`).
  /// None for one that fails at its top level, which prints no backtrace.
  backtrace: Option<String>,
}

fn programs() -> Vec<Program> {
  let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/programs");
  let mut programs: Vec<Program> = fs::read_dir(&dir)
    .expect("read tests/programs")
    .filter_map(|e| e.ok().map(|e| e.path()))
    .filter(|p| p.is_dir() || p.extension().is_some_and(|x| x == "ds"))
    .map(|path| {
      let expected_path = path.with_extension("out");
      let (main, modules) = if path.is_dir() {
        let mut modules = Vec::new();
        module_files(&path, &path, &mut modules);
        modules.retain(|(rel, _)| rel != Path::new("main.ds"));
        (path.join("main.ds"), modules)
      } else {
        (path.clone(), Vec::new())
      };
      Program {
        name: path.file_stem().unwrap().to_string_lossy().into_owned(),
        modules,
        source: fs::read_to_string(&main).expect("read program"),
        expected: fs::read_to_string(&expected_path)
          .unwrap_or_else(|_| panic!("missing expected output {}", expected_path.display())),
        failure: fs::read_to_string(path.with_extension("err")).ok(),
        backtrace: fs::read_to_string(path.with_extension("backtrace")).ok(),
      }
    })
    .collect();
  programs.sort_by(|a, b| a.name.cmp(&b.name));
  assert!(!programs.is_empty(), "no programs in {}", dir.display());
  programs
}

/// The `.ds` files under `dir`, with their paths relative to `root`.
fn module_files(root: &Path, dir: &Path, out: &mut Vec<(std::path::PathBuf, String)>) {
  for entry in fs::read_dir(dir).expect("read program directory").flatten() {
    let path = entry.path();
    if path.is_dir() {
      module_files(root, &path, out);
    } else if path.extension().is_some_and(|x| x == "ds") {
      let rel = path.strip_prefix(root).unwrap().to_path_buf();
      out.push((rel, fs::read_to_string(&path).expect("read module")));
    }
  }
}

/// Writes `program`'s modules into `dir`, where its `main.ds` is.
fn write_modules(program: &Program, dir: &Path) -> Result<(), String> {
  for (rel, source) in &program.modules {
    let path = dir.join(rel);
    fs::create_dir_all(path.parent().unwrap()).map_err(|e| e.to_string())?;
    fs::write(path, source).map_err(|e| e.to_string())?;
  }
  Ok(())
}

/// The reason a program skips `backend`, from a leading `// skip-<backend>: reason` line.
fn skip_reason(program: &Program, backend: &str) -> Option<String> {
  let marker = format!("// skip-{}:", backend);
  program
    .source
    .lines()
    .take_while(|l| l.starts_with("//"))
    .find_map(|l| l.strip_prefix(&marker).map(|r| r.trim().to_string()))
}

/// Run `program`'s compiled `cmd` and return its stdout, or a description of what went
/// wrong. A program with a `.err` must end with status 1, writing exactly that to stderr,
/// and, if it's `native`, its `.backtrace` after it.
fn run(program: &Program, cmd: &mut Command, native: bool) -> Result<String, String> {
  let Some(failure) = &program.failure else {
    return run_with_stderr(cmd).map(|(stdout, _)| stdout);
  };
  let out = cmd
    .output()
    .map_err(|e| format!("couldn't run {:?}: {}", cmd, e))?;
  let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
  // A failed `assert` says where it is: in whichever directory the program was put.
  let stderr: String = String::from_utf8_lossy(&out.stderr)
    .lines()
    .map(|l| match (l.strip_prefix("  at "), l.rfind("main.ds:")) {
      (Some(_), Some(at)) => format!("  at {}\n", &l[at..]),
      _ => format!("{}\n", l),
    })
    .collect();
  let mut failure = failure.clone();
  if let (true, Some(backtrace)) = (native, &program.backtrace) {
    failure.push_str(backtrace);
  }
  if out.status.code() != Some(1) || stderr != failure {
    return Err(format!(
      "expected status 1 and stderr:\n{}but it exited with {}\nstdout:\n{}\nstderr:\n{}",
      failure, out.status, stdout, stderr
    ));
  }
  Ok(stdout)
}

/// Run `cmd` and return its stdout and stderr, or a description of what went wrong.
fn run_with_stderr(cmd: &mut Command) -> Result<(String, String), String> {
  let out = cmd
    .output()
    .map_err(|e| format!("couldn't run {:?}: {}", cmd, e))?;
  if !out.status.success() {
    return Err(format!(
      "exited with {}\nstdout:\n{}\nstderr:\n{}",
      out.status,
      String::from_utf8_lossy(&out.stdout),
      String::from_utf8_lossy(&out.stderr)
    ));
  }
  let text = |b: Vec<u8>| String::from_utf8(b).map_err(|e| format!("output isn't UTF-8: {}", e));
  Ok((text(out.stdout)?, text(out.stderr)?))
}

/// Run each program with `run_one` (which returns its output), comparing against the
/// expected output, and fail with every mismatch at once. Programs run several at a time
/// (`tests/support/parallel.rs`), each in its own directory.
fn check_all(backend: &str, run_one: impl Fn(&Program, &Path) -> Result<String, String> + Sync) {
  let programs: Vec<Program> = programs()
    .into_iter()
    .filter(|program| match skip_reason(program, backend) {
      Some(reason) => {
        eprintln!("skipping {} on {}: {}", program.name, backend, reason);
        false
      }
      None => true,
    })
    .collect();
  let checked = programs.len();
  let failures: Vec<String> = parallel::map(&programs, |program| {
    let dir = tempfile::tempdir().expect("temp dir");
    match run_one(program, dir.path()) {
      Ok(actual) if actual == program.expected => None,
      Ok(actual) => Some(format!(
        "{} ({}): output differs\n--- expected\n{}--- actual\n{}",
        program.name, backend, program.expected, actual
      )),
      Err(e) => Some(format!("{} ({}): {}", program.name, backend, e)),
    }
  })
  .into_iter()
  .flatten()
  .collect();
  assert!(
    failures.is_empty(),
    "{} of {} programs failed on {}:\n\n{}",
    failures.len(),
    checked,
    backend,
    failures.join("\n\n")
  );
}

/// Whether `node` is installed, to run JavaScript with. Says so when it isn't.
fn has_node() -> bool {
  let found = Command::new("node").arg("--version").output().is_ok();
  if !found {
    eprintln!("skipping JavaScript programs: `node` isn't installed");
  }
  found
}

fn run_js(program: &Program, dir: &Path) -> Result<String, String> {
  let entry = dir.join("main.ds");
  fs::write(&entry, &program.source).map_err(|e| e.to_string())?;
  write_modules(program, dir)?;
  Compiler::new()
    .compile_file(entry, None, TargetLang::Javascript)
    .map_err(|e| format!("compile error:\n{}", e))?;
  run(
    program,
    Command::new("node")
      .arg(dir.join("main.js"))
      .current_dir(dir),
    false,
  )
}

#[test]
fn programs_javascript() {
  if has_node() {
    check_all("js", run_js);
  }
}

/// Compile `program` with `compiler` as a linked LLVM executable in `dir`, returning its
/// path.
#[cfg(feature = "llvm")]
fn build_llvm(
  compiler: Compiler,
  program: &Program,
  dir: &Path,
) -> Result<std::path::PathBuf, String> {
  // SQLite, compiled for the programs that use it, is kept with the tests' own files. Set
  // once, before programs are built on several threads.
  static CACHE: std::sync::Once = std::sync::Once::new();
  CACHE.call_once(|| {
    std::env::set_var(
      "DUCKSTRUCT_CACHE",
      Path::new(env!("CARGO_TARGET_TMPDIR")).join("duckstruct-cache"),
    )
  });
  fs::create_dir_all(dir.join("src")).map_err(|e| e.to_string())?;
  fs::write(dir.join("src/main.ds"), &program.source).map_err(|e| e.to_string())?;
  write_modules(program, &dir.join("src"))?;
  fs::write(
    dir.join("duckstruct.toml"),
    "entrypoint = \"src/main.ds\"\nname = \"main\"\n\n[target]\nbackend = \"llvm\"\nlink = true\n",
  )
  .map_err(|e| e.to_string())?;
  compiler
    .compile_file(
      dir.join("src/main.ds"),
      Some(dir.to_path_buf()),
      TargetLang::Llvm,
    )
    .map_err(|e| format!("compile error:\n{}", e))?;
  Ok(dir.join("output/llvm/main"))
}

#[cfg(feature = "llvm")]
fn run_llvm(program: &Program, dir: &Path) -> Result<String, String> {
  run(
    program,
    Command::new(build_llvm(Compiler::new(), program, dir)?).current_dir(dir),
    true,
  )
}

#[cfg(feature = "llvm")]
#[test]
fn programs_llvm() {
  check_all("llvm", run_llvm);
}

/// An `http` server that runs out of file handles goes on once connections close. The
/// program opens connections to itself until one fails. Each takes two handles, so with one
/// of two limits next to each other it's the server that runs out first.
#[cfg(all(feature = "llvm", unix))]
#[test]
fn http_server_out_of_file_handles() {
  let source = r#"
use net::{ listen, connect, Connection }
use http::{ Server, text, Request }

let listener = listen("127.0.0.1:0").await?
let serving = Server {}.get("/", f(req: Request) = text(200, "hello")).listen_on(listener)
let address = listener.address()

let none: [Connection] = []
let open = for _ in 0..100 |none| |acc, i| match connect(address).await {
  Result::Ok { value } => acc.push(value),
  Result::Err { error } => break acc,
}
print(if open.length() < 100 { "ran out" } else { "never ran out" })
for c in open |0| |n, i| {
  c.close()
  n + 1
}

let conn = connect(address).await?
conn.write_text("GET / HTTP/1.1\r\nConnection: close\r\n\r\n").await?
match conn.read_line().await? {
  Option::Some { value } => print(value),
  Option::None => print("closed"),
}
conn.close()
listener.close()
"#;
  let program = Program {
    name: "http_server_out_of_file_handles".to_string(),
    source: source.to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
    modules: Vec::new(),
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
  let mut waited = false;
  for limit in [30, 31] {
    let (stdout, stderr) = run_with_stderr(
      Command::new("sh")
        .arg("-c")
        .arg(format!("ulimit -n {} && exec \"$0\"", limit))
        .arg(&exe),
    )
    .expect("runs");
    assert_eq!(
      stdout, "ran out\nHTTP/1.1 200 OK\n",
      "with {} handles",
      limit
    );
    waited |= stderr.contains("no file handles left (EMFILE)");
  }
  assert!(waited, "the server never ran out of handles");
}

/// A connection a function leaves open when a `?` ends it stays open. In a `with let` it's
/// closed, so any number of them fit in a few file handles.
#[cfg(all(feature = "llvm", unix))]
#[test]
fn with_let_leaves_no_connection_open() {
  let source = r#"
use net::{ listen, connect }

f ask(address: string): Task<Result<number, NetError>> = with let conn = connect(address).await? {
  conn.read_exact(5).await?.length()
}

let l = listen("127.0.0.1:0").await?

// Hangs up on everyone.
f refuse(): Task<number> = match l.accept().await {
  Result::Ok { value } => { value.close(); refuse().await },
  Result::Err { error } => 0,
}

let _ = refuse()
print(for i in 0..300 |0| |n| match ask(l.address()).await {
  Result::Ok { value } => n,
  Result::Err { error: NetError::Closed } => n + 1,
  Result::Err { error } => { print(error.message()); n },
})
l.close()
"#;
  let program = Program {
    name: "with_let_leaves_no_connection_open".to_string(),
    source: source.to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
    modules: Vec::new(),
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
  let (stdout, stderr) = run_with_stderr(
    Command::new("sh")
      .arg("-c")
      .arg("ulimit -n 32 && exec \"$0\"")
      .arg(&exe),
  )
  .expect("runs");
  assert_eq!(stdout, "300\n", "{}", stderr);
}

/// A program has only what it uses of a module: an `http` server has none of the client
/// (nor TLS, which a client needs), and a client none of the server.
#[cfg(feature = "llvm")]
#[test]
fn programs_have_only_what_they_use_of_a_module() {
  let uses = |name: &str, source: &str| {
    let program = Program {
      name: name.to_string(),
      source: source.to_string(),
      expected: String::new(),
      failure: None,
      backtrace: None,
      modules: Vec::new(),
    };
    let dir = tempfile::tempdir().expect("temp dir");
    let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
    let ir = fs::read_to_string(exe.with_file_name("index.ll")).expect("read IR");
    let calls = |leaf: &str| ir.contains(&format!("@ds_net_{}(", leaf));
    (calls("connect"), calls("connect_tls"), calls("listen"))
  };
  let server = "use http::{ Server, text, Request }\nlet app = Server {}.get(\"/\", f(req: Request) = text(200, \"hi\"))\nprint(match app.listen(\"127.0.0.1:0\").await { Result::Ok { value } => \"done\", Result::Err { error } => error.message() })\n";
  let client = "use http::{ Client }\nlet got = (Client {}).get(\"http://127.0.0.1:9/\").await\nprint(match got { Result::Ok { value } => \"ok\", Result::Err { error } => error.message() })\n";
  let neither = "use http::{ url_encode }\nprint(url_encode(\"a b\"))\n";
  assert_eq!(uses("server", server), (false, false, true));
  assert_eq!(uses("client", client), (true, true, false));
  assert_eq!(uses("neither", neither), (false, false, false));
}

/// How much each program allocates on LLVM, and that it frees all of it: every program
/// must end with nothing live (globals are released before the count). Each line of the
/// snapshot is `name: live=... allocations=... bytes=...`; `allocations` and `bytes` are
/// the measuring stick for reusing memory in place (docs/design/memory-management.md).
#[cfg(feature = "llvm")]
#[test]
fn programs_llvm_memory() {
  let reports = std::sync::Mutex::new(Vec::new());
  check_all("llvm", |program, dir| {
    let exe = build_llvm(Compiler::new().with_memory_report(true), program, dir)?;
    // A program that stops partway doesn't count what it was still using.
    if program.failure.is_some() {
      return run(program, Command::new(exe).current_dir(dir), true);
    }
    let (stdout, stderr) = run_with_stderr(Command::new(exe).current_dir(dir))?;
    let counts = stderr
      .lines()
      .find_map(|l| l.strip_prefix("ds-memory: "))
      .ok_or_else(|| format!("no memory report on stderr:\n{}", stderr))?;
    if !counts.starts_with("live=0 ") {
      return Err(format!("memory still in use at exit: {}", counts));
    }
    reports.lock().unwrap().push((
      program.name.clone(),
      format!("{}: {}", program.name, counts),
    ));
    Ok(stdout)
  });
  // In the programs' order, whichever finished first.
  let mut reports = reports.into_inner().unwrap();
  reports.sort_by(|a, b| a.0.cmp(&b.0));
  let reports: Vec<String> = reports.into_iter().map(|(_, line)| line).collect();
  insta::assert_snapshot!(reports.join("\n"));
}

/// `print` writes each line as it's printed, whatever stdout is, as `console.log` does: a
/// long-running program (a server) that's piped or sent to a file shows its lines while it
/// runs, and keeps them when it's stopped with a signal. This one prints, then waits for a
/// connection that never comes; the line must reach the pipe while it waits.
#[cfg(feature = "llvm")]
#[test]
fn llvm_print_reaches_a_pipe_while_the_program_runs() {
  use std::io::BufRead;
  use std::process::Stdio;
  use std::time::Duration;

  let program = Program {
    name: "print_while_waiting".to_string(),
    modules: Vec::new(),
    source: r#"use net::{ listen, Listener }

f open() = listen("127.0.0.1:0").await
f take(server: Listener) = server.accept().await

print("waiting")
print(1.5)
print(true)
let server = (sync open())?
let accepted = (sync take(server))?
print("connected")
"#
    .to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("build");
  let mut child = Command::new(exe)
    .current_dir(dir.path())
    .stdout(Stdio::piped())
    .spawn()
    .expect("start the program");
  let stdout = child.stdout.take().expect("stdout");
  let (lines_tx, lines_rx) = std::sync::mpsc::channel();
  std::thread::spawn(move || {
    for line in std::io::BufReader::new(stdout).lines().take(3) {
      let _ = lines_tx.send(line.expect("read a line"));
    }
  });
  let mut got = Vec::new();
  for _ in 0..3 {
    match lines_rx.recv_timeout(Duration::from_secs(10)) {
      Ok(line) => got.push(line),
      Err(_) => break,
    }
  }
  let still_running = child.try_wait().expect("check the program").is_none();
  let _ = child.kill();
  let _ = child.wait();
  assert!(still_running, "the program ended instead of waiting");
  assert_eq!(
    got,
    ["waiting", "1.5", "true"],
    "lines printed before the wait"
  );
}
