//! Runs every program in `tests/programs/` through each backend and compares what it
//! prints with the expected output in the matching `.out` file. Both backends are checked
//! against the same file, so they also check each other.
//!
//! - JavaScript: compiled with `ds`'s file path and run with `node` (skipped, with a
//!   message, when `node` isn't installed). And again each in a page of a headless Chrome or
//!   Chromium (`tests/browser`; skipped the same way without one).
//! - LLVM: compiled as a linked executable through a temporary project, like `ds compile`
//!   on a project with `link = true`. Only with `--features llvm` (run it with
//!   `runt docker test --llvm`).
//!
//! Each program runs in its own temporary directory, so it can write and read files. They run
//! several at a time: as many as there are cores, or `DS_PROGRAM_JOBS`, over all the tests
//! here that are running (see `in_parallel`).
//!
//! `DS_PROGRAMS` picks some of them: names, or the start of names, separated by commas
//! (`DS_PROGRAMS=net_,http_`). Of the memory snapshot only their lines are then checked;
//! the rest is checked as always.
//!
//! Every program is built the usual way on each backend. The other ways of building a native
//! one (in parts, incrementally, unoptimized) are tried on the few in `BUILT_OTHER_WAYS`, as
//! those differ in how the compiler cuts a program up, not in what its code does. With
//! `DS_ALL_PROGRAMS=1` (`runt docker test --llvm --all`) they're tried on every program, as
//! they should be before a release, and after a change to how any of them cuts it up.
//!
//! `DS_CHECK_SCOPES=1` (which `--all` sets too) has the type checker check, each time a closure
//! captures its scope, that it flattened it right: most of what checking a large program takes in
//! a debug build, so it's off otherwise.
//!
//! `DS_PROGRAMS_DEBUG=1` builds the native programs with full debug info (`ds build
//! --debug`), which must not change what they do. Their memory snapshot can differ, as
//! async functions' frames are larger, and a backtrace can say more: where each frame was,
//! and the functions inlined into each (see `same_frames`).
//!
//! A program can opt out of one backend for a known gap with a leading comment line:
//! `// skip-llvm: reason` or `// skip-js: reason`. One whose allocations depend on the
//! machine it runs on has a `// memory-varies: reason` line (see `programs_llvm`).
//!
//! Each program must print something worked out when it runs, or start with a
//! `// folds: reason` line saying it's about what the checker decides (see
//! `programs_javascript`).
//!
//! A program that ends with an error has a `name.err` too: what it must write to stderr,
//! ending with status 1 (a `?` at the top level on an `Err`).
//!
//! A directory `name/` is a program with modules: its `main.ds`, and the modules beside it
//! (in subdirectories too), which it uses as `use shapes::{ ... }`. Its expected output is
//! `name.out`, next to the directory.

#[cfg(feature = "llvm")]
use std::collections::BTreeMap;
use std::fs;
use std::path::Path;
use std::process::Command;

#[cfg(feature = "llvm")]
use codegen::llvm::WideLoops;
use compile::{Compiler, TargetLang};

mod browser;
mod random;
#[path = "tls/servers.rs"]
mod servers;
#[cfg(feature = "llvm")]
mod tls;
mod websocket;

#[derive(Clone)]
struct Program {
  name: String,
  /// The modules beside `main.ds`, for a directory: each path (relative to it) and source.
  modules: Vec<(std::path::PathBuf, String)>,

  source: String,
  expected: String,
  /// What it writes to stderr as it ends with status 1, if it fails on purpose.
  failure: Option<String>,
  /// What a native build writes after that (a `.backtrace`): where it failed, if that's in
  /// the program's own code, and the functions it failed in, if it wasn't at its top
  /// level. None for one that writes neither.
  backtrace: Option<String>,
}

fn programs() -> Vec<Program> {
  let mut programs = programs_in("tests/programs");
  if let Some(picked) = picked() {
    programs.retain(|p| {
      picked
        .iter()
        .any(|start| p.name.starts_with(start.as_str()))
    });
    assert!(
      !programs.is_empty(),
      "no programs start with any of {:?}",
      picked
    );
  }
  programs
}

/// The programs in the directory `dir` of the repository, by name.
fn programs_in(dir: &str) -> Vec<Program> {
  let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join(dir);
  let mut programs: Vec<Program> = fs::read_dir(&dir)
    .expect("read the programs' directory")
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

/// The starts of the names `DS_PROGRAMS` picks, if it's set.
fn picked() -> Option<Vec<String>> {
  let names = std::env::var("DS_PROGRAMS").ok()?;
  Some(
    names
      .split(',')
      .map(|n| n.trim().to_string())
      .filter(|n| !n.is_empty())
      .collect(),
  )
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
  leading_comment(program, &format!("// skip-{}:", backend))
}

/// The rest of a leading comment line of `program` that starts with `marker`.
fn leading_comment(program: &Program, marker: &str) -> Option<String> {
  program
    .source
    .lines()
    .take_while(|l| l.starts_with("//"))
    .find_map(|l| l.strip_prefix(marker).map(|r| r.trim().to_string()))
}

/// Run `program`'s compiled `cmd` and return its stdout, or a description of what went
/// wrong. A program with a `.err` must end with status 1, writing exactly that to stderr,
/// and, if it's `native`, its `.backtrace` after it.
fn run(program: &Program, cmd: &mut Command, native: bool) -> Result<String, String> {
  let Some(failure) = &program.failure else {
    return run_with_stderr(cmd).map(|(stdout, _)| stdout);
  };
  let (stdout, stderr, status) = run_to_a_failure(cmd)?;
  let mut failure = failure.clone();
  if let (true, Some(backtrace)) = (native, &program.backtrace) {
    failure.push_str(backtrace);
  }
  let matches = match native && std::env::var_os("DS_PROGRAMS_DEBUG").is_some() {
    true => same_frames(&stderr, &failure),
    false => stderr == failure,
  };
  if status.code() != Some(1) || !matches {
    return Err(format!(
      "expected status 1 and stderr:\n{}but it exited with {}\nstdout:\n{}\nstderr:\n{}",
      failure, status, stdout, stderr
    ));
  }
  Ok(stdout)
}

/// `run`, for a build that inlines other functions than the usual one: what a failure's backtrace has
/// depends on that, so only what's before it is compared.
#[cfg(feature = "llvm")]
fn run_whatever_is_inlined(program: &Program, cmd: &mut Command) -> Result<String, String> {
  cmd.env("TZ", "UTC");
  let Some(failure) = &program.failure else {
    return run_with_stderr(cmd).map(|(stdout, _)| stdout);
  };
  let (stdout, stderr, status) = run_to_a_failure(cmd)?;
  if status.code() != Some(1) || !stderr.starts_with(failure.as_str()) {
    return Err(format!(
      "expected status 1 and stderr starting:\n{}but it exited with {}\nstderr:\n{}",
      failure, status, stderr
    ));
  }
  Ok(stdout)
}

/// Whether a debug build's stderr, `got`, is `expected` but for what debug info adds to its
/// backtrace: where each frame was (`in search at main.ds:3:5`), and the functions inlined
/// into a frame, which get lines of their own. So `got`'s lines, without places and with a
/// recursion on one line again, must have each of `expected`'s, in order.
fn same_frames(got: &str, expected: &str) -> bool {
  // `in search at main.ds:3:5 (5 calls)` → ("in search", 5).
  let frames = |text: &str| -> Vec<(String, usize)> {
    let mut out: Vec<(String, usize)> = Vec::new();
    for line in text.lines() {
      let (line, calls) = match line
        .strip_suffix(" calls)")
        .and_then(|l| l.rsplit_once(" ("))
      {
        Some((l, n)) => (l, n.parse().unwrap_or(1)),
        None => (line, 1),
      };
      let line = match (line.starts_with("  in "), line.find(" at ")) {
        (true, Some(at)) => &line[..at],
        _ => line,
      };
      match out.last_mut() {
        Some((last, n)) if line.starts_with("  in ") && last == line => *n += calls,
        _ => out.push((line.to_string(), calls)),
      }
    }
    out
  };
  let got = frames(got);
  let mut rest = got.iter();
  frames(expected)
    .iter()
    .all(|want| rest.any(|line| line == want))
}

#[test]
fn a_debug_backtrace_may_only_add_places_and_inlined_frames() {
  let expected = "index 10 is out of range\n  at main.ds:16:37\nbacktrace:\n  in item\n  in search (6 calls)\n  in the top level\n";
  let got = "index 10 is out of range\n  at main.ds:16:37\nbacktrace:\n  in item\n  in search at main.ds:20:19\n  in search at main.ds:20:42 (5 calls)\n  in a closure at main.ds:24:19\n  in the top level at main.ds:25:7\n";
  assert!(same_frames(got, expected));
  // A frame left out, a call fewer, or another message, isn't.
  assert!(!same_frames(&got.replace("  in item\n", ""), expected));
  assert!(!same_frames(
    &got.replace("(5 calls)", "(4 calls)"),
    expected
  ));
  assert!(!same_frames(&got.replace("index 10", "index 11"), expected));
}

/// Run `cmd`, a program that fails on purpose: its stdout, its stderr and how it ended.
fn run_to_a_failure(
  cmd: &mut Command,
) -> Result<(String, String, std::process::ExitStatus), String> {
  let out = cmd
    .output()
    .map_err(|e| format!("couldn't run {:?}: {}", cmd, e))?;
  let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
  let stderr = without_directories(&String::from_utf8_lossy(&out.stderr));
  Ok((stdout, stderr, out.status))
}

/// A failure says where it is: in whichever directory the program was put, which is left out
/// (`  at main.ds:3:5`, `  at shelf.ds:2:15` for a module).
fn without_directories(stderr: &str) -> String {
  stderr
    .lines()
    .map(|l| match l.strip_prefix("  at ") {
      Some(at) => {
        let from = at.rfind('/').map_or(0, |i| i + 1);
        format!("  at {}\n", &at[from..])
      }
      None => format!("{}\n", l),
    })
    .collect()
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

/// How many programs are compiled and run at a time, over every test of this file that's
/// running: as many as there are cores, or `DS_PROGRAM_JOBS`.
fn jobs() -> usize {
  std::env::var("DS_PROGRAM_JOBS")
    .ok()
    .and_then(|n| n.parse().ok())
    .unwrap_or_else(|| std::thread::available_parallelism().map_or(1, |n| n.get()))
    .max(1)
}

/// `work(i)` for each `i` below `count`, in that order, with several worked on at a time.
/// The tests that call this run at the same time as each other, so they share the places
/// there are (`jobs`): together they're no busier than one of them is alone.
fn in_parallel<T: Send>(count: usize, work: impl Fn(usize) -> T + Sync) -> Vec<T> {
  use std::sync::{Condvar, Mutex};
  static FREE: Mutex<Option<usize>> = Mutex::new(None);
  static FREED: Condvar = Condvar::new();
  /// A place taken, given back when dropped (also when `work` panics).
  struct Place;
  impl Place {
    fn take() -> Place {
      let mut free = FREE.lock().unwrap_or_else(|e| e.into_inner());
      loop {
        let left = free.get_or_insert_with(jobs);
        if *left > 0 {
          *left -= 1;
          return Place;
        }
        free = FREED.wait(free).unwrap_or_else(|e| e.into_inner());
      }
    }
  }
  impl Drop for Place {
    fn drop(&mut self) {
      *FREE
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .get_or_insert(0) += 1;
      FREED.notify_one();
    }
  }
  let next = std::sync::atomic::AtomicUsize::new(0);
  let results: Vec<Mutex<Option<T>>> = (0..count).map(|_| Mutex::new(None)).collect();
  std::thread::scope(|scope| {
    for _ in 0..jobs().min(count) {
      scope.spawn(|| loop {
        let i = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        if i >= count {
          break;
        }
        let _place = Place::take();
        *results[i].lock().unwrap() = Some(work(i));
      });
    }
  });
  results
    .into_iter()
    .map(|r| r.into_inner().unwrap().expect("worked on"))
    .collect()
}

/// The programs that don't skip `backend`.
fn programs_for(backend: &str) -> Vec<Program> {
  programs()
    .into_iter()
    .filter(|program| match skip_reason(program, backend) {
      Some(reason) => {
        eprintln!("skipping {} on {}: {}", program.name, backend, reason);
        false
      }
      None => true,
    })
    .collect()
}

/// Run each program with `run_one` (which returns its output), comparing against the
/// expected output, and fail with every mismatch at once. Several run at a time.
fn check_all(backend: &str, run_one: impl Fn(&Program, &Path) -> Result<String, String> + Sync) {
  check(backend, programs_for(backend), run_one);
}

/// The programs that each other way of building a native one is tried on (see the top).
///
/// The first nine are between them a smallest set that reaches every line of the compiler
/// that all the programs reach, in `parts.rs`, `units.rs`, `pieces.rs`, `names.rs`,
/// `backtrace.rs` and `module.rs` of `crates/codegen/src/llvm/`, when building in each of
/// those ways (measured with `-C instrument-coverage`). The rest are for what that can't
/// show: that the object files link into something that does the same.
#[cfg(feature = "llvm")]
const BUILT_OTHER_WAYS: &[&str] = &[
  "built_ins_as_values",
  "http_client",
  "lambda_arity",
  "map_missing_struct_key",
  "plot_bars_and_lines",
  "simd",
  "simd_masks",
  "thread_listeners",
  "within_http",
  // Modules, each with units of its own.
  "module_failure",
  "module_paths",
  "modules",
  "struct_update_modules",
  // Backtraces, which need the object files linked in the right order.
  "assert_fails",
  "backtrace",
  "recursion_overflow",
  // What has globals, constants or functions that are reached in unusual ways.
  "async_files",
  "block_functions_mutual",
  "closures",
  "dataframe",
  "enums_recursive",
  "ffi_callbacks",
  "functions_kept_waiting",
  "generics",
  "json_decode",
  "sqlite_basic",
  "thread_basics",
  "thread_shared",
  "trait_methods_in_blocks",
];

/// `check_all`, for another way of building a native program: only on `BUILT_OTHER_WAYS`,
/// unless `DS_ALL_PROGRAMS` is set, or `DS_PROGRAMS` picks which.
#[cfg(feature = "llvm")]
fn check_built_another_way(run_one: impl Fn(&Program, &Path) -> Result<String, String> + Sync) {
  let mut programs = programs_for("llvm");
  let all = std::env::var_os("DS_ALL_PROGRAMS").is_some_and(|v| !v.is_empty() && v != "0");
  if !all && picked().is_none() {
    programs.retain(|p| BUILT_OTHER_WAYS.contains(&p.name.as_str()));
    // (One that's renamed or removed mustn't just go untried.)
    assert_eq!(programs.len(), BUILT_OTHER_WAYS.len());
  }
  check("llvm", programs, run_one);
}

/// Run each of `programs` with `run_one`, as `check_all` does.
fn check(
  backend: &str,
  programs: Vec<Program>,
  run_one: impl Fn(&Program, &Path) -> Result<String, String> + Sync,
) {
  let failures = in_parallel(programs.len(), |i| {
    let program = &programs[i];
    let dir = tempfile::tempdir().expect("temp dir");
    match run_one(program, dir.path()) {
      Ok(actual) if actual == program.expected => None,
      Ok(actual) => Some(format!(
        "{} ({}): output differs\n--- expected\n{}--- actual\n{}",
        program.name, backend, program.expected, actual
      )),
      Err(e) => Some(format!("{} ({}): {}", program.name, backend, e)),
    }
  });
  let failures: Vec<String> = failures.into_iter().flatten().collect();
  assert!(
    failures.is_empty(),
    "{} of {} programs failed on {}:\n\n{}",
    failures.len(),
    programs.len(),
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

/// Compiles `program` in `dir`, to `main.js` there.
fn compile_js(program: &Program, dir: &Path) -> Result<(), String> {
  let entry = dir.join("main.ds");
  fs::write(&entry, &program.source).map_err(|e| e.to_string())?;
  write_modules(program, dir)?;
  Compiler::new()
    .compile_file(entry, None, TargetLang::Javascript)
    .map(|_| ())
    .map_err(|e| format!("compile error:\n{}", e))
}

fn run_js(program: &Program, dir: &Path) -> Result<String, String> {
  compile_js(program, dir)?;
  run(
    program,
    Command::new("node")
      .arg(dir.join("main.js"))
      .current_dir(dir),
    false,
  )
}

/// Every program on JavaScript. It also checks that each works something out when it runs:
/// the checker folds whatever it knows, so a program whose inputs are all literals compiles to
/// nothing but `console.log(<constant>)`, and neither backend's code for what it tests runs.
/// Every program must print something worked out when it runs (read its inputs with
/// `Input::decode("{...}")`), unless it's about what the checker decides and says so with a
/// leading `// folds: reason` line. A program that fails on purpose (a `.err`) does its
/// failing when it runs, so it counts.
#[test]
fn programs_javascript() {
  // Without `node` they're still compiled, to check that last part.
  let node = has_node();
  let constant = std::sync::Mutex::new(Vec::new());
  check_all("js", |program, dir| {
    let ran = match node {
      true => run_js(program, dir),
      false => compile_js(program, dir).map(|_| program.expected.clone()),
    };
    if program.failure.is_none() && leading_comment(program, "// folds:").is_none() {
      // (There's none if it didn't compile, which `ran` says.)
      let js = fs::read_to_string(dir.join("main.js")).unwrap_or_default();
      if prints_only_constants(&js) {
        constant.lock().unwrap().push(program.name.clone());
      }
    }
    ran
  });
  let mut constant = constant.into_inner().unwrap();
  constant.sort();
  assert!(
    constant.is_empty(),
    "these programs compile to nothing but constant prints, so no backend runs what they \
     test: decode their inputs when they run, or start them with `// folds: reason` if \
     they're about what the checker decides:\n  {}",
    constant.join("\n  ")
  );
}

/// `time`'s local dates where clocks change, run with `TZ` set: `tests/time_zone/main.ds`,
/// against `new_york.out` and `lord_howe.out`, in JavaScript and, with LLVM, natively.
#[test]
fn dates_in_a_time_zone() {
  let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/time_zone");
  let source = fs::read_to_string(root.join("main.ds")).expect("read tests/time_zone/main.ds");
  let zones = [
    ("America/New_York", "new_york.out"),
    ("Australia/Lord_Howe", "lord_howe.out"),
  ];
  let program = |expected: String| Program {
    name: "time_zone".to_string(),
    modules: Vec::new(),
    source: source.clone(),
    expected,
    failure: None,
    backtrace: None,
  };
  if has_node() {
    let dir = tempfile::tempdir().expect("temp dir");
    let entry = dir.path().join("main.ds");
    fs::write(&entry, &source).expect("write program");
    Compiler::new()
      .compile_file(entry, None, TargetLang::Javascript)
      .expect("compile tests/time_zone/main.ds");
    for (zone, out) in zones {
      let expected = fs::read_to_string(root.join(out)).expect("read expected output");
      let got = run(
        &program(expected.clone()),
        Command::new("node")
          .arg(dir.path().join("main.js"))
          .env("TZ", zone),
        false,
      )
      .unwrap_or_else(|e| panic!("{}: {}", zone, e));
      assert_eq!(got, expected, "JavaScript in {}", zone);
    }
  }
  #[cfg(feature = "llvm")]
  {
    let dir = tempfile::tempdir().expect("temp dir");
    let exe = build_llvm(Compiler::new(), &program(String::new()), dir.path())
      .expect("build tests/time_zone/main.ds");
    for (zone, out) in zones {
      let expected = fs::read_to_string(root.join(out)).expect("read expected output");
      let got = run(
        &program(expected.clone()),
        Command::new(&exe).env("TZ", zone),
        true,
      )
      .unwrap_or_else(|e| panic!("{}: {}", zone, e));
      assert_eq!(got, expected, "native in {}", zone);
    }
  }
}

/// The checker works out whatever it can, but a draw from `random` is never known when
/// compiling, even with every argument written out, and two calls are two draws.
#[test]
fn random_is_never_worked_out_when_compiling() {
  for line in [
    "print(int(1, 7))",
    "print(float())",
    "print(bytes(4).to_hex())",
    "print(uuid())",
    "print(uuid() == uuid())",
    "print(choice([1, 2, 3]))",
    "print(shuffle([1, 2, 3]))",
  ] {
    let dir = tempfile::tempdir().expect("temp dir");
    let entry = dir.path().join("main.ds");
    let source = format!(
      "use random::{{ bytes, uuid, int, float, choice, shuffle }}\n{}\n",
      line
    );
    fs::write(&entry, source).expect("write program");
    Compiler::new()
      .compile_file(entry, None, TargetLang::Javascript)
      .unwrap_or_else(|e| panic!("{}: {}", line, e));
    let js = fs::read_to_string(dir.path().join("main.js")).expect("read main.js");
    assert!(
      !prints_only_constants(&js),
      "{} was worked out when compiling:\n{}",
      line,
      console_log_args(&js).join("\n")
    );
  }
}

/// `base64` on JavaScript goes through the engine's own base64 first, and falls back to
/// the module's own code. `programs_javascript` runs whichever path the `node` installed
/// takes; this runs `base64.ds` again on the others, against the same `.out`: without
/// `toBase64` and `fromBase64` (so through `btoa` and `atob`), and with the fast `decode`
/// turned off (so every text goes through the module's own decoder).
#[test]
fn base64_on_each_javascript_path() {
  if !has_node() {
    return;
  }
  let program = programs()
    .into_iter()
    .find(|p| p.name == "base64")
    .expect("tests/programs/base64.ds");
  let dir = tempfile::tempdir().expect("temp dir");
  let entry = dir.path().join("main.ds");
  fs::write(&entry, &program.source).expect("write program");
  Compiler::new()
    .compile_file(entry, None, TargetLang::Javascript)
    .expect("compile base64.ds");
  let js = fs::read_to_string(dir.path().join("main.js")).expect("read main.js");
  let fast_decode = "Duckstruct.Lib.Base64.decode(";
  assert!(
    js.contains(fast_decode),
    "base64.ds doesn't use the fast decode"
  );
  let paths = [
    (
      "btoa_and_atob",
      format!(
        "delete Uint8Array.prototype.toBase64;\ndelete Uint8Array.fromBase64;\n{}",
        js
      ),
    ),
    (
      "own_decoder",
      js.replace(fast_decode, "(() => new Uint8Array(0))("),
    ),
  ];
  for (name, js) in paths {
    let file = dir.path().join(format!("{}.js", name));
    fs::write(&file, js).expect("write variant");
    let out = run(&program, Command::new("node").arg(&file), false)
      .unwrap_or_else(|e| panic!("{}: {}", name, e));
    assert_eq!(out, program.expected, "{}", name);
  }
}

/// On JavaScript, `push` copies the array unless it can append in place (see
/// `crates/codegen/src/js/owned.rs`): building one a step at a time that way takes time
/// quadratic in its length. Each of these, at two sizes, must copy no more than about four
/// times as many elements at four times the size (quadratic copying is sixteen). The copies
/// counted are those `Array.prototype.concat` makes, which `push` copies with. (Natively,
/// `llvm_push_of_a_number_lowered_as_another_grows_in_place` checks the same of `chars`.)
#[test]
fn javascript_builds_arrays_in_linear_time() {
  if !has_node() {
    return;
  }
  // Each program, given `n`; `z` is 0, known only at run time, so the loops run then.
  type Program = (&'static str, fn(usize) -> String);
  let programs: [Program; 9] = [
    ("hex::decode", |n| {
      format!(
        "use hex\n{ZERO}match hex::decode(\"ab\".repeat(z + {n})) {{\n\
         Result::Ok(value) => print(value.length()),\n\
         Result::Err(error) => print(error.message()),\n}}"
      )
    }),
    ("csv::parse", |n| {
      format!(
        "use csv\n{ZERO}match csv::parse(\"a,\\\"b\\\"\\n\".repeat(z + {n})) {{\n\
         Result::Ok(value) => print(value.length()),\n\
         Result::Err(error) => print(error.message()),\n}}"
      )
    }),
    ("toml::parse", |n| {
      format!(
        "use toml\nuse json::{{ Json }}\n{ZERO}\
         let keys = for i in z..z + {n} |\"\"| |s| s + \"k\" + i + \" = 1\\n\"\n\
         match toml::parse(\"a = [\" + \"1, \".repeat(z + {n}) + \"2]\\n\" + keys) {{\n\
         Result::Ok(value) => print(json::stringify(value).length()),\n\
         Result::Err(error) => print(error.message()),\n}}"
      )
    }),
    ("yaml::parse", |n| {
      format!(
        "use yaml\nuse json::{{ Json }}\n{ZERO}\
         let keys = for i in z..z + {n} |\"\"| |s| s + \"k\" + i + \": 1\\n\"\n\
         let text = \"a:\\n\" + \"  - 1\\n\".repeat(z + {n}) + \"b: [\" + \"1, \".repeat(z + {n}) + \"2]\\n\" + keys\n\
         match yaml::parse(text) {{\n\
         Result::Ok(value) => print(json::stringify(value).length()),\n\
         Result::Err(error) => print(error.message()),\n}}"
      )
    }),
    ("each character's code", |n| {
      format!(
        "{ZERO}let codes = for c in \"aé\".repeat(z + {n}).chars() |[]| |acc| acc.push(c.code()).push(0)\n\
         print(codes.length())"
      )
    }),
    // A fold's accumulator taken apart first: a name for one of its fields stands for it.
    ("a field by another name", |n| {
      format!(
        "struct S {{ out: [number], seen: Map<string, boolean>, n: number }}\n{ZERO}\
         let s = for i in z..z + {n} |S {{ out: [], seen: [:], n: 0 }}| |acc| {{\n\
         let {{ out, seen, n }} = acc\n\
         if seen.get_or(\"\" + i, false) {{ acc }} else {{ S {{ out: out.push(i), seen: seen.set(\"\" + (i % 7), true), n: n + 1 }} }}\n}}\n\
         print(s.out.length())"
      )
    }),
    // Its length read before the result is made, beside the array going on as it is.
    ("a length read first", |n| {
      format!(
        "struct S {{ out: [number], at: number }}\n{ZERO}\
         let s = for i in z..z + {n} |S {{ out: [], at: 0 }}| |acc| {{\n\
         let {{ out }} = acc\n\
         if i % 1000 == 999 {{ let k = out.length(); S {{ out, at: k }} }} else {{ S {{ out: out.push(i), at: acc.at }} }}\n}}\n\
         print(s.out.length() + s.at)"
      )
    }),
    ("a state loop's", |n| {
      format!(
        "struct S {{ items: [number], at: number }}\n{ZERO}\
         let s = while c.at < z + {n} |S {{ items: [], at: 0 }}| |c| {{ let {{ items, at }} = c; S {{ items: items.push(at), at: at + 1 }} }}\n\
         print(s.items.length())"
      )
    }),
    // Elements read from what's been made so far, and changed: it isn't known what they are from `[]`.
    ("what's before, read", |n| {
      format!(
        "{ZERO}f row(n: i32) = for i in 0..n |[]| |out| {{\n\
         let a = if i < 4 {{ 0 }} else {{ out[i - 4] as i32 }}\n\
         out.push(((a + i) & 255) as u8)\n}}\n\
         print(row(z + {n}).length())"
      )
    }),
  ];
  const COUNT: &str = "const __concat = Array.prototype.concat;\n\
    let __copied = 0;\n\
    Array.prototype.concat = function (...xs) { __copied += this.length; return __concat.apply(this, xs); };\n\
    process.on(\"exit\", () => process.stderr.write(\"copied \" + __copied + \"\\n\"));\n";
  let dir = tempfile::tempdir().expect("temp dir");
  let copied = |source: String| -> usize {
    let entry = dir.path().join("main.ds");
    fs::write(&entry, &source).expect("write program");
    Compiler::new()
      .compile_file(entry, None, TargetLang::Javascript)
      .unwrap_or_else(|e| panic!("compile error:\n{}\n{}", e, source));
    let js = fs::read_to_string(dir.path().join("main.js")).expect("read main.js");
    let counted = dir.path().join("counted.js");
    fs::write(&counted, format!("{}{}", COUNT, js)).expect("write counted.js");
    let (_, stderr) = run_with_stderr(Command::new("node").arg(&counted))
      .unwrap_or_else(|e| panic!("{}\n{}", e, source));
    stderr
      .lines()
      .find_map(|l| l.strip_prefix("copied "))
      .and_then(|n| n.parse().ok())
      .unwrap_or_else(|| panic!("no count on stderr:\n{}", stderr))
  };
  let n = 2000;
  let quadratic: Vec<String> = programs
    .iter()
    .filter_map(|(name, program)| {
      let (small, large) = (copied(program(n)), copied(program(4 * n)));
      (large > 6 * small.max(n)).then(|| {
        format!(
          "{name}: {small} elements copied for {n}, {large} for {}",
          4 * n
        )
      })
    })
    .collect();
  assert!(quadratic.is_empty(), "{}", quadratic.join("\n"));
  // `json`'s `parse` (and with it `decode`) is the engine's `JSON.parse` there.
  let source = format!(
    "use json\n{ZERO}match json::parse(\"[\" + z + \"]\") {{\n\
     Result::Ok(value) => print(json::stringify(value)),\n\
     Result::Err(error) => print(error.message()),\n}}"
  );
  fs::write(dir.path().join("main.ds"), source).expect("write program");
  Compiler::new()
    .compile_file(dir.path().join("main.ds"), None, TargetLang::Javascript)
    .expect("compile");
  let js = fs::read_to_string(dir.path().join("main.js")).expect("read main.js");
  assert!(
    js.contains("Duckstruct.Lib.Json.parse("),
    "`json::parse` doesn't use `JSON.parse`"
  );
}

/// `0`, known only at run time, as `z` (the recursion is past the checker's inlining limit).
const ZERO: &str =
  "f count(n) = if n == 0 { 0 } else { count(n - 1) + 1 }\nlet z = count(100) - 100\n";

/// Whether `js` prints something, and every `console.log` in it prints a literal.
fn prints_only_constants(js: &str) -> bool {
  let args = console_log_args(js);
  !args.is_empty() && args.iter().all(|a| is_js_literal(a.trim()))
}

/// The argument text of each `console.log(...)` in `js`.
fn console_log_args(js: &str) -> Vec<&str> {
  const CALL: &str = "console.log(";
  let bytes = js.as_bytes();
  let mut args = Vec::new();
  let mut from = 0;
  while let Some(at) = js[from..].find(CALL) {
    let start = from + at + CALL.len();
    let (mut depth, mut quote, mut i) = (1, None, start);
    while depth > 0 && i < bytes.len() {
      let c = bytes[i];
      match quote {
        Some(_) if c == b'\\' => i += 1,
        Some(q) if c == q => quote = None,
        Some(_) => {}
        None if matches!(c, b'\'' | b'"' | b'`') => quote = Some(c),
        None if c == b'(' => depth += 1,
        None if c == b')' => depth -= 1,
        None => {}
      }
      i += 1;
    }
    args.push(&js[start..i.saturating_sub(1)]);
    from = i;
  }
  args
}

/// Whether `s` is a JavaScript number, boolean or quoted string, as the JavaScript backend
/// writes a folded value.
fn is_js_literal(s: &str) -> bool {
  let unsigned = s.strip_prefix('-').unwrap_or(s);
  if matches!(s, "true" | "false" | "NaN") || unsigned == "Infinity" {
    return true;
  }
  if unsigned.starts_with(|c: char| c.is_ascii_digit())
    && unsigned
      .chars()
      .all(|c| c.is_ascii_digit() || matches!(c, '.' | 'e' | 'E' | '+' | '-'))
  {
    return true;
  }
  let Some(q) = s.chars().next().filter(|&c| c == '\'' || c == '"') else {
    return false;
  };
  let Some(inner) = s[1..].strip_suffix(q) else {
    return false;
  };
  let mut escaped = false;
  inner.chars().all(|c| {
    let ok = escaped || c != q;
    escaped = !escaped && c == '\\';
    ok
  })
}

#[test]
fn constant_prints_are_told_apart() {
  assert!(prints_only_constants(
    "console.log(7);\nconsole.log(-0.5);\nconsole.log('a\\'b');\nconsole.log(\"x\");\nconsole.log(-Infinity);"
  ));
  assert!(!prints_only_constants(""));
  assert!(!prints_only_constants(
    "console.log(1);\nconsole.log(n * 2);"
  ));
  assert!(!prints_only_constants("console.log('a' + b);"));
  assert!(!prints_only_constants(
    "console.log(Duckstruct.Lib.Values.printed(f(1)));"
  ));
}

/// The work done on what's `hidden` stays in its loop, where LLVM would do it once ahead of the loop
/// or leave it out (docs/design/bench.md). Each `true` is a division in a block that goes back to
/// itself.
#[cfg(feature = "llvm")]
#[test]
fn hidden_work_stays_in_its_loop() {
  let divisions = |round: &str| -> Vec<bool> {
    let source = format!(
      "use bench::{{ hidden }}
use time::{{ now }}
f run(n: i32, body: f(): f64) {{ for _ in 0..n {{ {round} }} }}
f go(n: i32, x: f64) = run(n, f() = x / 3.0 / (x + 1.0))
go(now() as i32 % 7 + 1000, now())
"
    );
    let dir = tempfile::tempdir().expect("temp dir");
    fs::write(dir.path().join("main.ds"), &source).expect("write program");
    Compiler::new()
      .compile_file(dir.path().join("main.ds"), None, TargetLang::Llvm)
      .unwrap_or_else(|e| panic!("compile error:\n{}\n{}", e, source));
    let ir = fs::read_to_string(dir.path().join("main.ll")).expect("read main.ll");
    let blocks = ir.split("\n\n").flat_map(|block| {
      let label = block.trim_start().split(':').next().unwrap_or_default();
      let again = block.contains(&format!("label %{},", label))
        || block.contains(&format!("label %{}\n", label))
        || block.ends_with(&format!("label %{}", label));
      vec![again; block.matches(" = fdiv ").count()]
    });
    blocks.collect()
  };
  assert!(divisions("let r = body()").is_empty(), "nothing uses it");
  assert_eq!(
    divisions("let r = hidden(body())"),
    [false, false],
    "it's the same in every round"
  );
  assert_eq!(divisions("let r = hidden(hidden(body)())"), [true, true]);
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
  // once, as programs are built on several threads.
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
  let debug = std::env::var_os("DS_PROGRAMS_DEBUG").is_some();
  compiler
    .with_debug(debug)
    .compile_file(
      dir.join("src/main.ds"),
      Some(dir.to_path_buf()),
      TargetLang::Llvm,
    )
    .map_err(|e| format!("compile error:\n{}", e))?;
  Ok(dir.join("output/llvm/main"))
}

/// LLVM works on several numbers at once in a loop that gives a number for each one, only
/// as long as nothing is in its way: a `.push` for each, an index checked as a float, or a
/// range made into an array. How fast a program is says too little to test, so this looks
/// for the instructions. (Any processor LLVM builds for has two numbers to a register.)
#[cfg(feature = "llvm")]
#[test]
fn loops_over_numbers_are_vectorized() {
  for body in [
    "for x in xs { x * k }",
    "for x in xs { if x > 3 { x * k } else { 0 } }",
    "for i in 0..xs.length() { xs[i] * k }",
    "for i in 1..xs.length() { xs[i] * xs[i - 1] }",
  ] {
    let program = Program {
      name: "loops_over_numbers_are_vectorized".to_string(),
      source: format!(
        r#"
struct Input {{ xs: [number], k: number }}
f go(xs: [number], k: number): [number] = {}
let input = Input::decode("{{\"xs\": [1, 2, 3, 4], \"k\": 2}}")?
for y in go(input.xs, input.k) print(y)
"#,
        body
      ),
      expected: String::new(),
      failure: None,
      backtrace: None,
      modules: Vec::new(),
    };
    let dir = tempfile::tempdir().expect("temp dir");
    build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
    let ir = fs::read_to_string(dir.path().join("output/llvm/index.ll")).expect("the IR");
    assert!(ir.contains("fmul <2 x double>"), "not vectorized: {}", body);
  }
}

/// The pieces of a string that a loop is all that reads are cut as it comes to them, with no
/// array of them made, at the top level too if no function reads the name they're given.
#[cfg(feature = "llvm")]
#[test]
fn top_level_loops_over_pieces_make_no_array() {
  for (array, reads) in [(false, ""), (true, "f first() = pieces[0]\nprint(first())")] {
    let program = Program {
      name: "top_level_loops_over_pieces_make_no_array".to_string(),
      source: format!(
        r#"
struct Input {{ text: string }}
let input = Input::decode("{{\"text\": \"a,b\"}}")?
let pieces = input.text.split(",")
{}
for piece in pieces print(piece)
"#,
        reads
      ),
      expected: String::new(),
      failure: None,
      backtrace: None,
      modules: Vec::new(),
    };
    let dir = tempfile::tempdir().expect("temp dir");
    build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
    let ir = fs::read_to_string(dir.path().join("output/llvm/index.ll")).expect("the IR");
    // `split` looks for what it cuts at with `memmem`, and the loop for one byte with `memchr`.
    let calls = |name: &str| {
      let mut lines = ir.lines();
      lines.any(|l| l.contains("call ") && l.contains(name))
    };
    assert_eq!(calls("@memmem("), array, "with {:?}", reads);
    assert_eq!(calls("@memchr("), !array, "with {:?}", reads);
  }
}

/// A small function is inlined though what it does is checked: each check that can fail costs
/// it a branch to one call that never returns, not the work of stopping the program.
#[cfg(feature = "llvm")]
#[test]
fn small_functions_with_checks_are_inlined() {
  for (what, small) in [
    (
      "overflow and division",
      "1.0 / ((i + j) * (i + j + 1) / k + i + 1) as f64",
    ),
    ("indexes", "xs[i] * xs[j] + xs[k]"),
  ] {
    let program = Program {
      name: "small_functions_with_checks_are_inlined".to_string(),
      source: format!(
        r#"
struct Input {{ xs: [f64], k: i32 }}
f small(xs: [f64], i: i32, j: i32, k: i32): f64 = {}
f rows(xs: [f64], k: i32): f64 =
  for i in 0..k |0.0| |acc| acc + small(xs, i, k, k) * small(xs, k, i, k)
let input = Input::decode("{{\"xs\": [1, 2, 3, 4], \"k\": 2}}")?
print(rows(input.xs, input.k))
"#,
        small
      ),
      expected: String::new(),
      failure: None,
      backtrace: None,
      modules: Vec::new(),
    };
    let dir = tempfile::tempdir().expect("temp dir");
    build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
    let ir = fs::read_to_string(dir.path().join("output/llvm/index.ll")).expect("the IR");
    let checked = ir
      .lines()
      .any(|line| line.contains("call ") && line.contains("@ds_fail"));
    assert!(checked, "nothing checked: {}", what);
    assert!(!ir.contains("@f_small"), "not inlined: {}", what);
  }
}

/// What a thread's function may not touch is refused when compiling (docs/design/threads.md):
/// a method that a block makes each time it runs, what there's one of for the program (stdin, signals),
/// and what's another thread's (its tasks, its connections), in it or in what it calls.
#[cfg(feature = "llvm")]
#[test]
fn threads_refuse_what_the_tasks_share() {
  let cases = [
    (
      "trait Total { f total(self): number }\nstruct Bag { n: number }\nf go(by: number) = {\n  impl Total for Bag { f total(self): number = self.n * by }\n  thread(f(stop) = Bag { n: 2 }.total())\n}\nprint(go(3).await)",
      "can't use the method `total`",
    ),
    (
      "use os::{ stdin }\nprint(thread(f(stop) = stdin().read_line().await).await)",
      "can't use stdin (in `os::stdin`, which it calls): only the program's main thread can",
    ),
    (
      "use os::{ spawn }\nprint(thread(f(stop) { let _ = spawn(\"true\", []); 1 }).await)",
      "can't use other programs (in ",
    ),
    (
      "use os::{ on_signal, Signal }\nprint(thread(f(stop) { on_signal(Signal::Term, f(s) = 1); 1 }).await)",
      "can't use signals (in ",
    ),
    // Each thread opens its own.
    // What it gives is typed.
    (
      "let t: Task<i32> = thread(f(stop) = \"x\")\nprint(t.await)",
      "expected `Task<i32>`, found `Task<string>`",
    ),
    // (A listener can be used by threads that are started where it is, but not leave it.)
    (
      "use net::{ listen }\nlet _ = thread(f(stop) = listen(\"127.0.0.1:0\").await).await",
      "can't return a listener",
    ),
    (
      "use task::{ channel }\nuse net::{ Listener, listen }\nlet l = listen(\"127.0.0.1:0\").await?\nlet c: Channel<Listener> = channel()\nc.send(l)\nprint(thread(f(stop) = c.length()).await)",
      "can't use `c`, which has a listener",
    ),
    (
      "use http::{ Request, Server, text }\nuse sqlite::{ open }\nf main() = with let db = open(\":memory:\")? {\n  let site = Server {}.get(\"/\", f(req: Request) = { db.exec(\"\")?; text(200, \"\") })\n  site.threads(2).listen(\"127.0.0.1:0\").await?\n}\nlet _ = main().await",
      "the threads of a server (`threads`) share what its handlers capture, which has a database",
    ),
    (
      "use net::{ connect }\nlet _ = thread(f(stop) = connect(\"127.0.0.1:1\").await).await",
      "can't return a connection",
    ),
    (
      "use sqlite::{ open }\nlet db = open(\":memory:\")?\nf go() = thread(f(stop) = db.exec(\"\"))\nlet _ = go().await",
      "can't use `db`, which has a database",
    ),
    (
      "use window::{ Window }\nlet win = Window::hidden(8, 8)\nf go() = thread(f(stop) = win.close())\nlet _ = go().await",
      "can't use `win`, which has a window",
    ),
    (
      "use task::{ channel }\nuse net::{ Connection, connect }\nf go(): Task<number> = {\n  let c: Channel<Connection> = channel()\n  thread(f(stop) = c.length()).await\n}\nprint(go().await)\nprint(match connect(\"127.0.0.1:1\").await { Result::Ok(value) => 1, Result::Err(error) => 2 })",
      "can't capture `c`, which has a connection",
    ),
    (
      "use task::{ channel }\nf hold(c: Channel<Task<number>>) = thread(f(stop) = c.length())\nlet c: Channel<Task<number>> = channel()\nprint(hold(c).await)",
      "can't capture `c`, which has a task",
    ),
    (
      "use time::{ sleep }\nlet waiting = sleep(1)\nf work() = thread(f(stop) = waiting.await)\nprint(work().await)",
      "can't use `waiting`, which has a task",
    ),
    // `Shared`'s functions, which others wait for, can't wait themselves.
    (
      "use time::{ sleep }\nuse thread::{ shared }\nprint(shared(1).read(f(n) = { sleep(1).await\n n }).await)",
      "a function given to a `Shared`'s `read` can't wait",
    ),
    (
      "use time::{ sleep }\nuse thread::{ shared }\nprint(shared(1).change(f(n) = { sleep(1).await\n (n, n) }))",
      "expected `f(_): (_, _)`, found `f(_): Task<(_, _)>`",
    ),
    // Nor with `sync`, in a function they call or one of several they may.
    (
      "use time::{ sleep }\nuse thread::{ shared }\nf slow(n: i32): Task<i32> = { sleep(1).await\n n }\nprint(shared(1).read(f(n) = sync slow(n)))",
      "a function given to a `Shared`'s `read` can't wait",
    ),
    (
      "use time::{ sleep }\nuse thread::{ shared }\nf slow(n: i32): Task<i32> = { sleep(1).await\n n }\nprint(shared(1).change(f(n) = (sync slow(n), n)))",
      "a function given to a `Shared`'s `change` can't wait",
    ),
    (
      "use time::{ sleep }\nuse thread::{ shared }\nf slow(n: i32): Task<i32> = { sleep(1).await\n n }\nf twice(n: i32): i32 = 2 * sync slow(n)\nprint(shared(1).read(f(n) = twice(n) + 1))",
      "a function given to a `Shared`'s `read` can't wait",
    ),
    (
      "use os::{ args }\nuse time::{ sleep }\nuse thread::{ shared }\nf slow(n: i32): Task<i32> = { sleep(1).await\n n }\nlet by = if args().length() > 5 { f(n: i32) = n } else { f(n: i32) = sync slow(n) }\nprint(shared(1).read(by))",
      "a function given to a `Shared`'s `read` can't wait",
    ),
    // What it holds has to be known, as anything else of that type may take its place.
    (
      "use thread::{ shared }\nlet names = shared([])\nprint(names.get())",
      "this doesn't say what else may take its place",
    ),
  ];
  for (body, said) in cases {
    let program = Program {
      name: "threads_refuse_what_the_tasks_share".to_string(),
      source: format!("use thread::{{ thread }}\n{}\n", body),
      expected: String::new(),
      failure: None,
      backtrace: None,
      modules: Vec::new(),
    };
    let dir = tempfile::tempdir().expect("temp dir");
    let error = build_llvm(Compiler::new(), &program, dir.path()).expect_err(body);
    assert!(error.contains(said), "{}\n\ngave:\n{}", body, error);
  }
}

/// What a channel gives is of the type it carries, where it's a wrong one an error of the
/// checker's, at its place, and not the backend's. And a function that calls itself gives what
/// its other branches do, `recv` being one.
#[cfg(feature = "llvm")]
#[test]
fn received_values_are_checked() {
  let cases = [
    (
      "print(match c.recv().await { Option::Some(value) => want(value), Option::None => 0 })",
      "`value` doesn't fit `want`'s `n` parameter",
    ),
    (
      "f go(c: Channel<Size>) = match c.recv().await { Option::Some(value) => value.nope, Option::None => 0 }\nprint(go(c).await)",
      "struct `Size` has no field `nope`",
    ),
    (
      "f first(xs, i: i32) = if i >= args().length() { xs[i] } else { first(xs, i + 1) }\nprint(want(first([Size { n: 1 }, Size { n: 2 }], 0)))",
      "this argument doesn't fit `want`'s `n` parameter",
    ),
    (
      "print(match Size::decode(5) { Result::Ok(value) => 1, Result::Err(error) => 0 })",
      "this argument doesn't fit `Size::decode`'s `text` parameter",
    ),
    // One whose versions have no end: with a number, and without.
    (
      "f grows(x, i: i32) = if i <= 0 { x } else { grows([x], i - 1) }\nprint(grows(1, args().length()))",
      "`grows` calls itself with a new type each time",
    ),
    (
      "f grows(x, go: boolean) = if go { x } else { grows([x], args().length() > 0) }\nprint(grows(\"a\", args().length() > 3))",
      "`grows` calls itself with a new type each time",
    ),
  ];
  for (body, said) in cases {
    let program = Program {
      name: "received_values_are_checked".to_string(),
      source: format!(
        "use task::{{ channel }}\nuse os::{{ args }}\nstruct Size {{ n: i32 }}\nf want(n: string) = n.length()\nlet c: Channel<Size> = channel()\n{}\n",
        body
      ),
      expected: String::new(),
      failure: None,
      backtrace: None,
      modules: Vec::new(),
    };
    let dir = tempfile::tempdir().expect("temp dir");
    let error = build_llvm(Compiler::new(), &program, dir.path()).expect_err(body);
    assert!(error.contains(said), "{}\n\ngave:\n{}", body, error);
  }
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
  Result::Ok(value) => acc.push(value),
  Result::Err(error) => break acc,
}
print(if open.length() < 100 { "ran out" } else { "never ran out" })
for c in open |0| |n, i| {
  c.close()
  n + 1
}

let conn = connect(address).await?
conn.write_text("GET / HTTP/1.1\r\nConnection: close\r\n\r\n").await?
match conn.read_line().await? {
  Option::Some(value) => print(value),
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

/// A program that the system gives no more memory says so. A loop over a range that's longer than
/// any memory may stop long before that: room for what it pushes isn't asked for ahead. (It's given
/// less than the tests' container has, where it would be killed.)
#[cfg(all(feature = "llvm", target_os = "linux"))]
#[test]
fn a_program_without_enough_memory_says_so() {
  let runs = |source: &str| {
    let program = Program {
      name: "without_enough_memory".to_string(),
      source: source.to_string(),
      expected: String::new(),
      failure: None,
      backtrace: None,
      modules: Vec::new(),
    };
    let dir = tempfile::tempdir().expect("temp dir");
    let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
    let limited = "ulimit -v 2000000 && exec \"$0\"";
    let mut sh = Command::new("sh");
    let (stdout, stderr, status) =
      run_to_a_failure(sh.arg("-c").arg(limited).arg(&exe)).expect("runs");
    assert_eq!(status.code(), Some(1), "{}", stderr);
    let first = stderr.lines().next().unwrap_or("").to_string();
    (stdout, first)
  };
  let start = "use os::{ args }
    print(\"started\")
    let one = args().length() as i64 + 1";
  // (All of it at once, and as it grows.)
  for body in [
    "for i in 0i64..(one * 60000000000) { i }",
    "for i in 0i64..(one * 60000000000) |[one]| |a, i| if i >= 0 { a.push(one) } else { a }",
  ] {
    let source = format!("{start}\nlet made = {body}\nprint(made.length())");
    let expected = ("started\n".to_string(), "out of memory".to_string());
    assert_eq!(runs(&source), expected, "{}", body);
  }
  let overflow = "integer overflow: the result doesn't fit in an i64";
  for end in ["60000000000", "9223372036854775807"] {
    let body = format!("for i in 0i64..(one * {end}) |[one]| |a, i| a.push(a[i] * 1000)");
    let source = format!("{start}\nlet made = {body}\nprint(made.length())");
    let expected = ("started\n".to_string(), overflow.to_string());
    assert_eq!(runs(&source), expected, "{}", body);
  }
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
  Result::Ok(value) => { value.close(); refuse().await },
  Result::Err(error) => 0,
}

let _ = refuse()
print(for i in 0..300 |0| |n| match ask(l.address()).await {
  Result::Ok(value) => n,
  Result::Err(NetError::Closed) => n + 1,
  Result::Err(error) => { print(error.message()); n },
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
  let server = "use http::{ Server, text, Request }\nlet app = Server {}.get(\"/\", f(req: Request) = text(200, \"hi\"))\nprint(match app.listen(\"127.0.0.1:0\").await { Result::Ok(value) => \"done\", Result::Err(error) => error.message() })\n";
  let client = "use http::{ Client }\nlet got = (Client {}).get(\"http://127.0.0.1:9/\").await\nprint(match got { Result::Ok(value) => \"ok\", Result::Err(error) => error.message() })\n";
  let plain = "use net::{ connect }\nprint(match connect(\"127.0.0.1:9\").await { Result::Ok(value) => \"ok\", Result::Err(error) => error.message() })\n";
  let tls = plain.replace("connect", "connect_tls");
  let neither = "use http::{ text }\nprint(text(200, \"a b\").status)\n";
  assert_eq!(uses("server", server), (false, false, true));
  assert_eq!(uses("client", client), (true, true, false));
  assert_eq!(uses("plain", plain), (true, false, false));
  assert_eq!(uses("tls", &tls), (false, true, false));
  assert_eq!(uses("neither", neither), (false, false, false));
}

/// `os::args` gives what the program was started with, and `os::exit` ends it with any status,
/// wherever it's called: what was printed before is there, and nothing after runs.
#[cfg(all(feature = "llvm", unix))]
#[test]
fn args_and_exit() {
  use std::ffi::OsStr;
  use std::os::unix::ffi::OsStrExt;

  let source = r#"
use os::{ args, exit }
use time::{ sleep }

trait Ends { f end(self); }
struct Job { status: number }
impl Ends for Job { f end(self) = exit(self.status) }
f die(why: string) = { print(why); exit(3) }
f later(n: number) = { sleep(1).await; exit(n) }
f maybe(n: number) = { sleep(1).await; if n > 1 { exit(n) }; n }
f call(g: f(number): number, n: number) = g(n)
f number(s: string): number = match s.to_number() {
  Option::Some(value) => value,
  Option::None => die("not a number: " + s),
}

let given = args()
print(given)
let what = given[0]
let n = number(given[1])
if what == "here" { exit(n) }
if what == "method" { Job { status: n }.end() }
if what == "closure" { call(f(x) = exit(x), n) }
if what == "loop" { for i in 0..300 { if i == n as i32 { exit(i) } } }
if what == "field" { let o = { a: exit(n), b: 1 }; print(o.b) }
if what == "await" { let v = later(n).await; print("not here") }
if what == "named" { let t = later(n); let v = t.await; print("not here") }
if what == "several" { let r = await [later(n), later(n)]; print("not here") }
if what == "let_go" { let _ = later(n); sleep(10000).await; print("not here") }
if what == "sync" { sync later(n); print("not here") }
if what == "maybe" { print(maybe(n).await) }
let kept: string = if what == "maybe" { "kept" } else { exit(99) }
print(kept)
"#;
  let program = Program {
    name: "args_and_exit".to_string(),
    modules: Vec::new(),
    source: source.to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
  let ends = |args: &[&OsStr]| {
    let out = Command::new(&exe).args(args).output().expect("runs");
    let text = |b: &[u8]| String::from_utf8(b.to_vec()).expect("UTF-8");
    (text(&out.stdout), text(&out.stderr), out.status.code())
  };
  for place in [
    "here", "method", "closure", "loop", "field", "await", "named", "several", "let_go", "sync",
  ] {
    let (out, err, status) = ends(&[place.as_ref(), "7".as_ref()]);
    assert_eq!(out, format!("[\"{}\", \"7\"]\n", place));
    assert_eq!((err.as_str(), status), ("", Some(7)), "{}", place);
  }
  let here = |status: &str| ends(&["here".as_ref(), status.as_ref()]);
  assert_eq!(here("0").2, Some(0));
  assert_eq!(here("255").2, Some(255));
  for wrong in ["256", "-1", "1.5"] {
    let (_, err, status) = here(wrong);
    let says = format!(
      "an exit status is a whole number from 0 to 255, not {}\n",
      wrong
    );
    assert!(err.starts_with(&says), "{}", err);
    assert_eq!(status, Some(1));
  }
  // A function that never comes back, where a value is needed.
  let (out, _, status) = here("x");
  assert_eq!(out, "[\"here\", \"x\"]\nnot a number: x\n");
  assert_eq!(status, Some(3));
  let (out, _, status) = ends(&["maybe".as_ref(), "1".as_ref()]);
  assert_eq!(
    (out.as_str(), status),
    ("[\"maybe\", \"1\"]\n1\nkept\n", Some(0))
  );
  // Arguments as they are: empty, with spaces, not ASCII, and not UTF-8.
  let odd = OsStr::from_bytes(b"a\xffb");
  let (out, _, _) = ends(&[
    "here".as_ref(),
    "0".as_ref(),
    "".as_ref(),
    "a b".as_ref(),
    "h\u{e9}".as_ref(),
    odd,
  ]);
  assert_eq!(
    out,
    "[\"here\", \"0\", \"\", \"a b\", \"h\u{e9}\", \"a\u{fffd}b\"]\n"
  );
}

/// Signals that end a program: `os::exit_by`, from the top level or a handler, and the same
/// signal coming again while its handler runs. And `reset_signal` gives back what the program
/// was started with, so one started ignoring SIGHUP (`nohup`) still does.
#[cfg(all(feature = "llvm", unix))]
#[test]
fn signals_end_a_program() {
  use std::os::unix::process::ExitStatusExt;

  let source = r#"
use os::{ args, on_signal, reset_signal, exit_by, run, Signal }
use time::{ sleep }

f send(name: string) = {
  match await run("sh", ["-c", "kill -" + name + " $PPID"]) {
    Result::Ok(value) => if !value.ok() { print(value.exit) },
    Result::Err(error) => print("sh: " + error.message()),
  }
  await sleep(50)
}

let what = args()[0]
if what == "exit_by" { print("tidied"); exit_by(Signal::Term) }
if what == "stop" { exit_by(Signal::Stop) }
if what == "handler" {
  on_signal(Signal::Int, f(s: Signal) = { print("tidied"); exit_by(Signal::Int) })
  await send("INT")
  await sleep(1000)
}
if what == "twice" {
  on_signal(Signal::Int, f(s: Signal) = { print("handler"); await sleep(1000); print("never") })
  await send("INT")
  await send("INT")
  await sleep(1000)
}
if what == "reset" {
  on_signal(Signal::Hup, f(s: Signal) = print("never"))
  reset_signal(Signal::Hup)
  await send("HUP")
}
print("still here")
"#;
  let program = Program {
    name: "signals_end_a_program".to_string(),
    modules: Vec::new(),
    source: source.to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
  let text = |b: &[u8]| String::from_utf8(b.to_vec()).expect("UTF-8");
  let ends = |out: std::process::Output| {
    (
      text(&out.stdout),
      text(&out.stderr),
      out.status.signal(),
      out.status.code(),
    )
  };
  let run = |what: &str| ends(Command::new(&exe).arg(what).output().expect("runs"));
  // What it printed is out before it ends, and what started it sees the signal.
  assert_eq!(
    run("exit_by"),
    ("tidied\n".into(), "".into(), Some(15), None)
  );
  assert_eq!(
    run("handler"),
    ("tidied\n".into(), "".into(), Some(2), None)
  );
  // A second Ctrl-C while the handler for the first runs isn't caught.
  assert_eq!(run("twice"), ("handler\n".into(), "".into(), Some(2), None));
  let (_, err, signal, code) = run("stop");
  assert!(
    err.starts_with("SIGSTOP doesn't end a program\n"),
    "{}",
    err
  );
  assert_eq!((signal, code), (None, Some(1)));
  // Reset, SIGHUP ends it, as it does any program; unless it was started ignoring it. (These tests may have been
  // themselves, which what they start would be too.)
  let mut reset = Command::new(&exe);
  unsafe {
    use std::os::unix::process::CommandExt;
    reset.arg("reset").pre_exec(|| {
      libc::signal(libc::SIGHUP, libc::SIG_DFL);
      Ok(())
    });
  }
  assert_eq!(
    ends(reset.output().expect("runs")),
    ("".into(), "".into(), Some(1), None)
  );
  let nohup = Command::new("sh")
    .args(["-c", "trap '' HUP; exec \"$0\" reset"])
    .arg(&exe)
    .output()
    .expect("runs");
  assert_eq!(
    ends(nohup),
    ("still here\n".into(), "".into(), None, Some(0))
  );
}

/// `os::stdin` reads what the program is given as it comes: from a pipe, a file, a terminal
/// or nothing, a line at a time or all of it, and every `Stdin` reads the same.
#[cfg(all(feature = "llvm", unix))]
#[test]
fn stdin_as_it_comes() {
  use std::io::{BufRead, Read, Write};
  use std::process::Stdio;

  let source = r#"
use os::{ args, stdin, is_tty, spawn, Stdio }
use time::{ sleep }

f show(r: Result<Option<string>, ProcessError>): string = match r {
  Result::Ok(value) => match value { Option::Some(value) => "line: " + value, Option::None => "the end" },
  Result::Err(error) => "error: " + error.message(),
}

let what = args()[0]
if what == "tty" { print(is_tty()) }
if what == "lines" {
  let n = while true |0| |n| {
    let line = stdin().read_line().await
    print(show(line))
    match line { Result::Ok(Option::Some(value)) => n + 1, _ => break }
  }
  print(n)
}
if what == "mixed" {
  print(show(stdin().read_line().await))
  print(stdin().read_to_end().await?.to_text_lossy())
  print(show(stdin().read_line().await))
}
if what == "chunks" {
  let total = while true |0| |n| match stdin().read().await? {
    Option::Some(value) => n + value.length(),
    Option::None => break,
  }
  print(total)
}
if what == "answer" {
  let input = stdin()
  print("ready")
  let _ = while true |0| |n| match input.read_line().await? {
    Option::Some(value) => { print("you said " + value); n + 1 },
    Option::None => break,
  }
  print("bye")
}
if what == "meanwhile" {
  let line = stdin().read_line()
  sleep(20).await
  print("slept")
  print(show(line.await))
}
if what == "child" {
  // One that inherits stdin reads what this program hasn't.
  with let c = spawn("cat", stdin=Stdio::Inherit)? { print(c.read_to_end().await?.to_text_lossy().trim()) }
}
"#;
  let program = Program {
    name: "stdin_as_it_comes".to_string(),
    modules: Vec::new(),
    source: source.to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
  let given = |what: &str, input: &[u8]| {
    let mut child = Command::new(&exe)
      .arg(what)
      .stdin(Stdio::piped())
      .stdout(Stdio::piped())
      .spawn()
      .expect("runs");
    child
      .stdin
      .take()
      .expect("stdin")
      .write_all(input)
      .expect("written");
    let out = child.wait_with_output().expect("ends");
    assert!(out.status.success(), "{}: {}", what, out.status);
    String::from_utf8(out.stdout).expect("UTF-8")
  };
  // A last line without a newline is a line, and `\r\n` ends one as `\n` does.
  assert_eq!(
    given("lines", b"one\n\nh\xc3\xa9\r\nlast"),
    "line: one\nline: \nline: h\u{e9}\nline: last\nthe end\n4\n"
  );
  assert_eq!(given("lines", b""), "the end\n0\n");
  assert_eq!(
    given("lines", b"ok\nn\xffo\nmore\n"),
    "line: ok\nerror: not UTF-8 text from stdin, from byte 1\n1\n"
  );
  // What one `Stdin` has taken in is there for the next.
  assert_eq!(
    given("mixed", b"first\nthe\nrest"),
    "line: first\nthe\nrest\nthe end\n"
  );
  let big = vec![b'x'; 1 << 20];
  assert_eq!(given("chunks", &big), "1048576\n");
  assert_eq!(given("tty", b""), "false\n");
  assert_eq!(given("child", b"for the child\n"), "for the child\n");

  // A file, nothing at all, and a closed stdin, which reads as empty.
  let file = dir.path().join("input.txt");
  fs::write(&file, "from a file\n").expect("written");
  let from = |stdin: Stdio| {
    let out = Command::new(&exe)
      .arg("lines")
      .stdin(stdin)
      .output()
      .expect("runs");
    String::from_utf8(out.stdout).expect("UTF-8")
  };
  assert_eq!(
    from(fs::File::open(&file).expect("opened").into()),
    "line: from a file\nthe end\n1\n"
  );
  assert_eq!(from(Stdio::null()), "the end\n0\n");
  let closed = Command::new("sh")
    .arg("-c")
    .arg("exec \"$0\" lines <&-")
    .arg(&exe)
    .output()
    .expect("runs");
  assert_eq!(String::from_utf8_lossy(&closed.stdout), "the end\n0\n");

  // Each line is answered as it comes, before the next is written.
  let mut child = Command::new(&exe)
    .arg("answer")
    .stdin(Stdio::piped())
    .stdout(Stdio::piped())
    .spawn()
    .expect("runs");
  let mut input = child.stdin.take().expect("stdin");
  let mut output = std::io::BufReader::new(child.stdout.take().expect("stdout"));
  let mut line = || {
    let mut l = String::new();
    output.read_line(&mut l).expect("read");
    l
  };
  assert_eq!(line(), "ready\n");
  for word in ["quack", "honk"] {
    writeln!(input, "{}", word).expect("written");
    input.flush().expect("flushed");
    assert_eq!(line(), format!("you said {}\n", word));
  }
  drop(input);
  assert_eq!(line(), "bye\n");
  assert!(child.wait().expect("ends").success());

  // In a terminal, where `script` can make one. Its arguments aren't the same everywhere.
  let in_terminal = |command: &str| {
    let mut script = Command::new("script");
    if cfg!(target_os = "macos") {
      script.args(["-q", "/dev/null", "sh", "-c", command]);
    } else {
      script.args(["-qec", command, "/dev/null"]);
    }
    script
  };
  if let Ok(out) = in_terminal(&format!("{} tty", exe.display()))
    .stdin(Stdio::null())
    .output()
  {
    if out.status.success() {
      // macOS's `script` shows the `^D` it ends the input with.
      let out = String::from_utf8_lossy(&out.stdout);
      assert!(out.trim().ends_with("true"), "{:?}", out);
    }
  }

  // Waiting for a line from a terminal, by either name, doesn't keep the rest of the program
  // waiting: the line is typed only once something else has happened.
  for from in ["", " < /dev/tty"] {
    let Ok(mut child) = in_terminal(&format!("{} meanwhile{}", exe.display(), from))
      .stdin(Stdio::piped())
      .stdout(Stdio::piped())
      .spawn()
    else {
      break;
    };
    let mut input = child.stdin.take().expect("stdin");
    let mut output = std::io::BufReader::new(child.stdout.take().expect("stdout"));
    let mut said = String::new();
    output.read_line(&mut said).expect("read");
    assert_eq!(said.trim(), "slept", "{:?}", from);
    writeln!(input, "quack").expect("written");
    input.flush().expect("flushed");
    let mut rest = String::new();
    output.read_to_string(&mut rest).expect("read");
    assert!(rest.contains("line: quack"), "{:?}: {:?}", from, rest);
    assert!(child.wait().expect("ends").success());
  }
}

/// `os`'s stdout and stderr: what goes to each, in the order it's written when they're the
/// same pipe, as nothing is kept back, and kept when the program ends in the middle of a line.
#[cfg(all(feature = "llvm", unix))]
#[test]
fn stdout_and_stderr() {
  let source = r#"
use os::{ args, eprint, exit, stdout, stderr, is_tty }
use time::{ sleep }

f later(text: string) = {
  sleep(1).await
  stderr().write(text)
  text.length()
}

let what = args()[0]
if what == "both" {
  print("out 1")
  eprint("err 1")
  stdout().write("out 2 ")
  stderr().print(2)
  stdout().print(true)
  eprint(["err", "3"])
}
if what == "partial" {
  stdout().write("no newline")
  stderr().write("nor here")
  exit(3)
}
if what == "async" {
  let n = later("a").await + sync later("b")
  eprint("")
  print(n)
}
if what == "big" {
  let line = "x".repeat(4096)
  let all = for _ in 0..256 |""| |acc| acc + line
  stderr().write(all)
  print(all.length())
}
if what == "bytes" {
  print("one")
  stdout().write("two ")
  print(stdout().write_bytes(b"\x00\xff\n")?)
  let _ = stderr().write_bytes(b"\xfe")?
  print("three")
}
if what == "big bytes" {
  let _ = stdout().write_bytes((for i in 0..3000000 { i % 251 }).to_bytes())?
}
if what == "fails" {
  match stdout().write_bytes(b"x") {
    Result::Ok(value) => eprint(value),
    Result::Err(error) => eprint(error.message()),
  }
}
if what == "tty" { eprint([is_tty(), stdout().is_tty(), stderr().is_tty()]) }
"#;
  let program = Program {
    name: "stdout_and_stderr".to_string(),
    modules: Vec::new(),
    source: source.to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
  let run = |what: &str| {
    let out = Command::new(&exe).arg(what).output().expect("runs");
    let text = |b: Vec<u8>| String::from_utf8(b).expect("UTF-8");
    (text(out.stdout), text(out.stderr), out.status.code())
  };
  assert_eq!(
    run("both"),
    (
      "out 1\nout 2 true\n".to_string(),
      "err 1\n2\n[\"err\", \"3\"]\n".to_string(),
      Some(0)
    )
  );
  // Into the same pipe, in the order they're written.
  let together = Command::new("sh")
    .arg("-c")
    .arg("\"$0\" both 2>&1")
    .arg(&exe)
    .output()
    .expect("runs");
  assert_eq!(
    String::from_utf8_lossy(&together.stdout),
    "out 1\nerr 1\nout 2 2\ntrue\n[\"err\", \"3\"]\n"
  );
  assert_eq!(
    run("partial"),
    ("no newline".to_string(), "nor here".to_string(), Some(3))
  );
  assert_eq!(
    run("async"),
    ("2\n".to_string(), "ab\n".to_string(), Some(0))
  );
  // All of it, however much the pipe takes at a time.
  let (out, err, status) = run("big");
  assert_eq!((out.as_str(), status), ("1048576\n", Some(0)));
  assert!(err.len() == 1 << 20 && err.bytes().all(|b| b == b'x'));
  // Bytes as they are, in order with what's printed.
  let raw = |what: &str| Command::new(&exe).arg(what).output().expect("runs");
  let out = raw("bytes");
  assert_eq!(out.stdout, b"one\ntwo \x00\xff\n3\nthree\n");
  assert_eq!(out.stderr, b"\xfe");
  let out = raw("big bytes").stdout;
  assert_eq!(out.len(), 3_000_000);
  assert!(out.iter().enumerate().all(|(i, b)| i % 251 == *b as usize));
  // When they can't be written, it says so.
  let into = |to: &str| {
    let out = Command::new("sh")
      .args(["-c", &format!("\"$0\" fails {to}")])
      .arg(&exe)
      .output()
      .expect("runs");
    String::from_utf8(out.stderr).expect("UTF-8")
  };
  assert_eq!(into(""), "1\n");
  assert_eq!(into(">&-"), "couldn't use stdout: EBADF\n");
  if cfg!(target_os = "linux") {
    assert_eq!(into(">/dev/full"), "couldn't use stdout: ENOSPC\n");
  }
  // Which are terminals: `script` gives a program one for all three.
  assert_eq!(run("tty").1, "[false, false, false]\n");
  if cfg!(target_os = "linux") {
    let script = |redirect: &str| {
      let out = Command::new("script")
        .args(["-qec", &format!("'{}' tty {redirect}", exe.display())])
        .arg("/dev/null")
        .output();
      out.map(|out| String::from_utf8_lossy(&out.stdout).trim().to_string())
    };
    match script("") {
      Ok(all) => {
        assert_eq!(all, "[true, true, true]");
        let piped = script("| cat").expect("runs");
        assert_eq!(piped, "[true, false, true]");
      }
      Err(error) => assert_eq!(error.kind(), std::io::ErrorKind::NotFound),
    }
  }
}

/// A program that runs many others keeps nothing of them: not a file handle, with barely
/// enough for one at a time, nor a child the system still remembers.
#[cfg(all(feature = "llvm", target_os = "linux"))]
#[test]
fn many_children_leave_nothing() {
  let source = r#"
use os::{ run }
for _ in 0..300 { let _ = run("true").await? }
// One that can't be started leaves nothing either.
for _ in 0..50 { let _ = run("surely-not-there").await }
// The children of this program: only the one that asks.
print(run("sh", ["-c", "wc -w < /proc/$PPID/task/$PPID/children"]).await?.text().trim())
// With one running, there's no room for another's pipes, until it has ended.
let first = run("sleep", ["0.2"])
print(match run("true").await { Result::Ok(value) => "ran", Result::Err(error) => error.message() })
print(first.await?.ok())
print(run("true").await?.ok())
"#;
  let program = Program {
    name: "many_children".to_string(),
    modules: Vec::new(),
    source: source.to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
  let (stdout, _) = run_with_stderr(
    Command::new("sh")
      .arg("-c")
      .arg("ulimit -n 13 && exec \"$0\"")
      .arg(&exe),
  )
  .expect("runs");
  assert_eq!(stdout, "1\ncouldn't run true: EMFILE\ntrue\ntrue\n");
}

/// A program built natively without the memory report, as `ds compile` builds it: for tests
/// that compare it with something else (`tests/random`).
#[cfg(feature = "llvm")]
fn run_llvm(program: &Program, dir: &Path) -> Result<String, String> {
  run(
    program,
    Command::new(build_llvm(Compiler::new(), program, dir)?).current_dir(dir),
    true,
  )
}

/// Every program, compiled natively: what it prints (and, for one that stops, what it writes
/// to stderr), and how much it allocates and that it frees all of it. Each is built once,
/// with the memory report on, and run once. Every program
/// must end with nothing live (globals are released before the count). Each line of the
/// snapshot is `name: live=... allocations=... bytes=...`; `allocations` and `bytes` are
/// the measuring stick for reusing memory in place (docs/design/memory-management.md).
/// A program with a `// memory-varies: reason` line is still checked for what it leaves, but
/// left out of the snapshot: what it allocates depends on the machine it runs on (its hosts
/// file, its network), so a count recorded on one would fail on another.
///
/// A loop that's made for wider processors too is gone to for any number of rounds, where this one
/// is such a processor, as the programs' arrays are mostly too short for it.
#[cfg(feature = "llvm")]
#[test]
fn programs_llvm() {
  let reports = std::sync::Mutex::new(Vec::new());
  check_all("llvm", |program, dir| {
    // A program that stops partway doesn't count what it was still using. (So it's built as others are: LLVM puts other
    // functions in place of calls where allocating counts, and a backtrace doesn't name those.)
    let fails = program.failure.is_some();
    let compiler = Compiler::new()
      .with_memory_report(!fails)
      .with_wide_loops(WideLoops::Any);
    let exe = build_llvm(compiler, program, dir)?;
    if fails {
      return run(program, Command::new(exe).current_dir(dir), true);
    }
    // In UTC, so what local time writes (`-05:00` or `Z`) is the same wherever it runs.
    let (stdout, stderr) = run_with_stderr(Command::new(exe).current_dir(dir).env("TZ", "UTC"))?;
    let counts = stderr
      .lines()
      .find_map(|l| l.strip_prefix("ds-memory: "))
      .ok_or_else(|| format!("no memory report on stderr:\n{}", stderr))?;
    if !counts.starts_with("live=0 ") {
      return Err(format!("memory still in use at exit: {}", counts));
    }
    if leading_comment(program, "// memory-varies:").is_some() {
      return Ok(stdout);
    }
    reports
      .lock()
      .unwrap()
      .push((program.name.clone(), counts.to_string()));
    Ok(stdout)
  });
  let mut reports: BTreeMap<String, String> = reports.into_inner().unwrap().into_iter().collect();
  if picked().is_some() {
    // (With debug info they can differ: see the top.)
    if std::env::var_os("DS_PROGRAMS_DEBUG").is_some() {
      eprintln!("DS_PROGRAMS and DS_PROGRAMS_DEBUG are set: the memory snapshot isn't checked");
      return;
    }
    // The other programs' lines are as they were.
    let path = Path::new(env!("CARGO_MANIFEST_DIR"));
    let path = path.join("tests/snapshots/programs__programs_llvm_memory.snap");
    let snapshot = fs::read_to_string(path).expect("read the memory snapshot");
    let lines = snapshot
      .splitn(3, "---\n")
      .nth(2)
      .expect("what's after its header");
    for (name, counts) in lines.lines().filter_map(|l| l.split_once(": ")) {
      let counts = || counts.to_string();
      reports.entry(name.to_string()).or_insert_with(counts);
    }
  }
  let lines: Vec<String> = reports
    .iter()
    .map(|(name, counts)| format!("{name}: {counts}"))
    .collect();
  insta::assert_snapshot!("programs_llvm_memory", lines.join("\n"));
}

/// The LLVM IR of the program in `tests/programs` called `name`, as `ds compile` makes it.
#[cfg(feature = "llvm")]
fn ir_of(name: &str) -> String {
  let programs = programs();
  let program = programs.iter().find(|p| p.name == name).expect("is there");
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), program, dir.path()).expect("builds");
  fs::read_to_string(exe.with_file_name("index.ll")).expect("read IR")
}

/// A task that keeps a vector while it waits has its frame where LLVM takes that to be: at a multiple of 64, for 16
/// `f32`s. Blocks start at one of 16, which every processor that a program's made for can do with, so what it does
/// wouldn't show it.
#[cfg(feature = "llvm")]
#[test]
fn tasks_with_vectors_have_frames_aligned_for_them() {
  let ir = ir_of("simd_held");
  let resumes = ir
    .lines()
    .find(|l| l.starts_with("define ") && l.contains("@f_later__") && l.contains(".resume("));
  assert!(resumes.expect("a task").contains(" align 64 "));
  // How far the next multiple is from the block's start.
  assert!(ir
    .lines()
    .any(|l| l.contains(" = sub ") && l.contains(" i64 64, ")));
}

/// A loop is made for wider processors where it reads something that holds a vector, but not where it's given a vector
/// that those have in other registers (docs/design/simd.md). LLVM mostly finds that the vector isn't used, so what
/// the program does wouldn't show it.
#[cfg(all(feature = "llvm", target_arch = "x86_64"))]
#[test]
fn loops_beside_vectors_are_made_for_wider_processors() {
  let ir = ir_of("simd_beside_loops");
  let made = |f: &str| {
    let mut lines = ir.lines().filter(|l| l.starts_with("define "));
    lines.any(|l| l.contains(&format!("@f_{f}__")) && l.contains(".wide1("))
  };
  for f in ["scaled", "moved", "total", "either"] {
    assert!(made(f), "{}", f);
  }
  assert!(!made("lent"));
}

/// A function with vectors is made for each kind of processor, and each calls its own kind (docs/design/simd.md). One
/// that a vector of more than 128 bits goes in or comes out of is only called by that, as another would have it in
/// other registers: `codegen` looks over every call, and makes such a program for any processor where it finds one.
#[cfg(all(feature = "llvm", target_arch = "x86_64"))]
#[test]
fn functions_with_vectors_are_made_for_each_processor() {
  let ir = ir_of("simd_versions");
  let made = |f: &str, kind: &str| {
    let mut lines = ir.lines().filter(|l| l.starts_with("define "));
    lines.any(|l| l.contains(&format!("f_{f}__")) && l.contains(&format!(".{kind}(")))
  };
  for f in ["dot", "outside", "folded", "run", "stored", "points"] {
    assert!(made(f, "wide"), "{}", f);
    assert!(made(f, "widest"), "{}", f);
  }
  // Small ones are part of what calls them, if that's of their kind.
  assert!(!made("square", "wide"));
  // Asking takes longer than anything it would save.
  assert!(!ir_of("simd_at_out_of_range").contains(".wide"));
  // It gives a vector to what's for any processor, which would look for it elsewhere.
  assert!(!made("two", "wide"));
  // A task there's one kind of has a vector where any processor would, so what gives it one is of one kind too.
  assert!(!made("started", "wide"));
  let ir = ir_of("simd_versions_top");
  assert!(ir.contains("@main.wide(") && ir.contains("@main.widest("));
  // One rounding where there's an instruction for it. Told to do the same without, LLVM would call C's for each number.
  assert!(ir.contains("@llvm.fma.v8f64(") && !ir.contains("@fma("));
}

/// Whether an array has room for each `store` is asked once, ahead of the loop, and the place isn't worked out from the
/// start in each round: the loop is one block that reads, writes and goes round.
#[cfg(all(feature = "llvm", target_arch = "x86_64"))]
#[test]
fn loops_that_store_vectors_have_no_checks() {
  let ir = ir_of("simd_store_loops");
  for f in ["axpy", "backwards", "in_u32"] {
    for kind in ["wide", "widest"] {
      let starts = |l: &str| {
        l.starts_with("define ")
          && l.contains(&format!("@f_{f}__"))
          && l.contains(&format!(".{kind}("))
      };
      let lines = ir.lines().skip_while(|l| !starts(l));
      let body: Vec<&str> = lines.take_while(|l| *l != "}").collect();
      let blocks = body.split(|l| l.is_empty());
      let quick = blocks.filter(|block| {
        let label = block[0].split(':').next().expect("its label");
        let again = format!("label %{label}");
        let ends = block.last().expect("its end");
        ends.split(", ").any(|to| to.trim() == again)
          && block.iter().any(|l| l.contains("store <8 x "))
          && !block
            .iter()
            .any(|l| l.contains(" = sext ") || l.contains(" = trunc "))
      });
      assert!(quick.count() > 0, "{f} {kind}:\n{}", body.join("\n"));
    }
  }
}

/// An operator of a vector of integers stops the program where one of its results doesn't fit, whichever it is, and only
/// there: for every type, at both of its ends, as made for each kind of processor. And shifts, where the amount is no
/// number of bits. One program does whichever it's told to.
#[cfg(feature = "llvm")]
#[test]
fn vectors_stop_where_a_number_does_not_fit() {
  // Each type's name and its number's, how many it has, and whether they can be below 0 and of how many bits.
  let mut types: Vec<(String, String, u32, bool, u32)> = Vec::new();
  for signed in [true, false] {
    for bits in [8, 16, 32, 64] {
      for count in [128 / bits, 256 / bits, 512 / bits] {
        let number = format!("{}{}", if signed { "i" } else { "u" }, bits);
        types.push((format!("{number}x{count}"), number, count, signed, bits));
      }
    }
  }
  let ends = |signed: bool, bits: u32| match signed {
    true => (-(1i128 << (bits - 1)), (1i128 << (bits - 1)) - 1),
    false => (0, (1i128 << bits) - 1),
  };
  let names: Vec<&str> = types.iter().map(|(name, ..)| name.as_str()).collect();
  let mut source = format!("use os::{{ args }}\nuse simd::{{ {} }}\n", names.join(", "));
  let mut calls = String::new();
  for (name, number, count, signed, bits) in &types {
    let (least, most) = ends(*signed, *bits);
    let (operators, value) = match signed {
      true => (
        "\"neg\" => -v,\n      \"abs\" => v.abs(),",
        format!("\"-1\" => -1{number},"),
      ),
      false => ("", String::new()),
    };
    source += &format!(
      "f {name}_does(op: string, at: i32, x: {number}, y: {number}, rest: {number}, by: i32) {{
  let xs = for i in 0..{count} {{ if i == at {{ x }} else {{ rest }} }}
  let ys = for i in 0..{count} {{ if i == at {{ y }} else {{ 1 }} }}
  for i in 0..1 |{name}::splat(0)| |r| {{
    let (v, w) = ({name}::load(xs, i), {name}::load(ys, i))
    match op {{
      \"add\" => v + w,
      \"sub\" => v - w,
      \"mul\" => v * w,
      \"sum\" => {name}::splat(v.sum()),
      \"left\" => v << by,
      \"right\" => v >> by,
      {operators}
      _ => r
    }}
  }}
}}
f {name}_of(text: string): {number} = match text {{
  \"least\" => {least}{number},
  \"most\" => {most}{number},
  \"2\" => 2{number},
  \"1\" => 1{number},
  {value}
  _ => 0{number}
}}
"
    );
    calls += &format!(
      "  \"{name}\" => print({name}_does(op, at, {name}_of(x), {name}_of(y), {name}_of(rest), by).at(at)),\n"
    );
  }
  source += &format!(
    "let (type, op, x, y, rest) = (args()[0], args()[1], args()[3], args()[4], args()[5])
f whole(text: string): i32 = match text.to_number() {{ Option::Some(value) => value as i32, _ => 0 }}
let (at, by) = (whole(args()[2]), whole(args()[6]))
match type {{\n{calls}  _ => print(\"none\")\n}}\n"
  );
  let program = Program {
    name: "vectors_that_stop".to_string(),
    source,
    expected: String::new(),
    failure: None,
    backtrace: None,
    modules: Vec::new(),
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
  let emulator = Command::new("qemu-x86_64").arg("--version").output();
  let emulates = emulator.is_ok_and(|o| o.status.success());

  // Each with the numbers at one place, the rest, and an amount to shift by: what it gives there, or nothing.
  // A type, its count, the program's input, and what it gives: a number, or a message.
  type Case = (String, u32, [String; 5], Result<i128, String>);
  let mut cases: Vec<Case> = Vec::new();
  for (name, number, count, signed, bits) in &types {
    let (least, most) = ends(*signed, *bits);
    let article = if *signed { "an" } else { "a" };
    let over = || {
      Err(format!(
        "integer overflow: the result doesn't fit in {article} {number}"
      ))
    };
    let mut add = |op: &str, x: &str, y: &str, rest: &str, by: i32, gives: Result<i128, String>| {
      let given = [op, x, y, rest, &by.to_string()].map(str::to_string);
      cases.push((name.clone(), *count, given, gives));
    };
    add("add", "most", "1", "1", 0, over());
    add("add", "most", "0", "1", 0, Ok(most));
    add("add", "most", "most", "1", 0, over());
    add("sub", "least", "1", "1", 0, over());
    add("sub", "least", "0", "1", 0, Ok(least));
    add("mul", "most", "2", "1", 0, over());
    add("mul", "most", "1", "1", 0, Ok(most));
    add("mul", "most", "most", "1", 0, over());
    add("mul", "most", "0", "1", 0, Ok(0));
    add("sum", "most", "0", "0", 0, Ok(most));
    add("sum", "most", "0", "1", 0, over());
    add("sum", "1", "0", "most", 0, over());
    if *signed {
      add("add", "least", "-1", "1", 0, over());
      add("add", "least", "most", "1", 0, Ok(-1));
      add("sub", "most", "-1", "1", 0, over());
      add("sub", "0", "least", "1", 0, over());
      add("sub", "-1", "least", "1", 0, Ok(most));
      add("mul", "least", "-1", "1", 0, over());
      add("mul", "-1", "least", "1", 0, over());
      add("mul", "least", "1", "1", 0, Ok(least));
      add("neg", "least", "0", "1", 0, over());
      add("neg", "most", "0", "1", 0, Ok(-most));
      add("abs", "least", "0", "1", 0, over());
      add("abs", "-1", "0", "least", 0, over());
      add("abs", "-1", "0", "1", 0, Ok(1));
      add("sum", "least", "0", "0", 0, Ok(least));
      add("sum", "least", "0", "-1", 0, over());
    }
    let last = *bits as i32 - 1;
    let range = format!("shift amount is out of range: {article} {number} shifts by 0 to {last}");
    let top = if *signed { least } else { 1i128 << last };
    add("left", "1", "0", "1", last, Ok(top));
    add("right", "most", "0", "1", last - 1, Ok(most >> (last - 1)));
    for op in &["left", "right"] {
      add(op, "1", "0", "1", last + 1, Err(range.clone()));
      add(op, "1", "0", "1", -1, Err(range.clone()));
    }
  }
  assert_eq!(cases.len(), 12 * 18 + 12 * 33);
  let failures = in_parallel(cases.len(), |i| {
    let (name, count, [op, x, y, rest, by], gives) = &cases[i];
    let mut wrong = Vec::new();
    let places = [0, count / 2, count - 1];
    let on = |cpu: Option<&str>| match cpu {
      Some(cpu) => {
        let mut cmd = Command::new("qemu-x86_64");
        cmd.args(["-cpu", cpu]).arg(&exe);
        cmd
      }
      None => Command::new(&exe),
    };
    let mut runs = vec![(None, places[0]), (None, places[1]), (None, places[2])];
    if emulates {
      // (One place each, as that's slower.)
      runs.push((Some("Nehalem"), places[i % 3]));
      runs.push((Some("max"), places[(i + 1) % 3]));
    }
    for (cpu, at) in runs {
      let mut cmd = on(cpu);
      let ran = cmd
        .args([name, op, &at.to_string(), x, y, rest, by])
        .output();
      let ran = ran.expect("it runs");
      let (out, err) = (
        String::from_utf8_lossy(&ran.stdout).trim().to_string(),
        String::from_utf8_lossy(&ran.stderr).to_string(),
      );
      let right = match gives {
        Ok(n) => ran.status.success() && out == n.to_string(),
        Err(why) => !ran.status.success() && err.lines().next() == Some(why) && out.is_empty(),
      };
      if !right {
        wrong.push(format!(
          "{name} {op} {x} {y} {rest} {by} at {at} on {cpu:?}: {out} {err}, not {gives:?}"
        ));
      }
    }
    wrong
  });
  let failures: Vec<String> = failures.into_iter().flatten().collect();
  assert!(failures.is_empty(), "{}", failures.join("\n"));
}

/// The programs with vectors do the same on a processor with AVX2 and no more, and on one with AVX-VNNI too, as told that
/// it's one of those: a test's own processor is only one kind, and no emulator has AVX-VNNI. On ARM, those with a `dot4`
/// do on one without `dotprod`, on one with it, and on one with `i8mm` too.
#[cfg(all(feature = "llvm", any(target_arch = "x86_64", target_arch = "aarch64")))]
#[test]
fn vectors_do_the_same_on_each_kind_of_processor() {
  // By their numbers in `cpu.c`, with what a program has if they're not all the same to it.
  #[cfg(target_arch = "x86_64")]
  let kinds = {
    let avx2 = is_x86_feature_detected!("avx2") && is_x86_feature_detected!("fma");
    let vnni = avx2 && is_x86_feature_detected!("avxvnni");
    [(2, avx2, "use simd"), (3, vnni, ".dot4(")]
  };
  #[cfg(target_arch = "aarch64")]
  let kinds = {
    use std::arch::is_aarch64_feature_detected;
    let dot = is_aarch64_feature_detected!("dotprod");
    let i8mm = dot && is_aarch64_feature_detected!("i8mm");
    [(1, true, ".dot4("), (2, dot, ".dot4("), (3, i8mm, ".dot4(")]
  };
  for (kind, has, needs) in kinds {
    if !has {
      eprintln!("this processor isn't one of kind {kind}: not run as one");
      continue;
    }
    check_all("llvm", |program, dir| {
      if !program.source.contains(needs) {
        return Ok(program.expected.clone());
      }
      let exe = build_llvm(Compiler::new().with_processor(kind), program, dir)?;
      run_whatever_is_inlined(program, Command::new(exe).current_dir(dir))
    });
  }
}

/// What comes to a `dot4` has a version for AVX-VNNI, which has its instruction, and nothing else has.
#[cfg(all(feature = "llvm", target_arch = "x86_64"))]
#[test]
fn products_of_bytes_are_made_for_vnni() {
  let ir = ir_of("simd_versions_products");
  let made = |name: &str| ir.contains(&format!("@{name}("));
  for (f, products) in [
    ("f_folded__u8x32i8x32i32", true),
    ("f_turned__i32x8i32", false),
    ("main", true),
  ] {
    assert!(
      made(&format!("{f}.wide")) && made(&format!("{f}.widest")),
      "{}",
      f
    );
    assert_eq!(made(&format!("{f}.vnni")), products, "{f}");
  }
  let vnni = ir
    .split("\ndefine ")
    .find(|f| f.contains("@f_folded__u8x32i8x32i32.vnni("));
  let vnni = vnni.expect("it's there");
  assert!(vnni.contains("vpdpbusd.256(") && !vnni.contains("pmadd"));
  // It has the one for AVX2 of what has no products.
  assert!(vnni.contains("@f_turned__i32x8i32.wide("));
  assert!(!ir_of("simd_versions").contains(".vnni"));
}

/// On ARM, only what comes to a `dot4` has versions, with an instruction for it each. The rest is there once.
#[cfg(all(feature = "llvm", target_arch = "aarch64"))]
#[test]
fn products_of_bytes_are_made_for_dotprod_and_i8mm() {
  let ir = ir_of("simd_versions_products");
  let made = |name: &str| {
    let mut functions = ir.split("\ndefine ").skip(1);
    functions.find(|f| f.contains(&format!("@{name}(")))
  };
  for (kind, does, not) in [
    ("dot", "neon.sdot", "usdot"),
    ("i8mm", "neon.usdot", ".sdot"),
  ] {
    let folded = made(&format!("f_folded__u8x32i8x32i32.{kind}")).expect("it's there");
    assert!(folded.contains(does) && !folded.contains(not), "{}", folded);
    assert!(folded.contains("@f_turned__i32x8i32("), "{}", folded);
    assert!(made(&format!("f_turned__i32x8i32.{kind}")).is_none());
    assert!(made(&format!("main.{kind}")).is_some());
    assert!(!ir_of("simd_versions").contains(&format!(".{kind}(")));
  }
}

/// The programs with vectors, made to stop where they use memory that isn't theirs (AddressSanitizer).
/// They're read and written where LLVM wouldn't put them by itself: in arrays' blocks, boxes, maps and
/// tasks' frames (docs/design/simd.md).
#[cfg(feature = "llvm")]
#[test]
fn vectors_use_their_own_memory() {
  let clang = Command::new("clang-22").arg("--version").output();
  if !clang.is_ok_and(|o| o.status.success()) {
    eprintln!("no clang-22, which has the AddressSanitizer for our LLVM: not run");
    return;
  }
  check_all("llvm", |program, dir| {
    if !program.source.contains("use simd") {
      return Ok(program.expected.clone());
    }
    let exe = build_llvm(Compiler::new().with_address_sanitizer(true), program, dir)?;
    // (`programs_llvm` counts what's left at the end.)
    let mut command = Command::new(exe);
    command
      .current_dir(dir)
      .env("ASAN_OPTIONS", "detect_leaks=0");
    run_whatever_is_inlined(program, &mut command)
  });
}

/// The programs with threads, made to stop where two of them use the same memory with nothing to say
/// which is first (ThreadSanitizer). They share values, whose counts all of them change
/// (docs/design/sharing.md): a count that's changed as if by one thread is mostly right anyway, so
/// comparing what's printed wouldn't show it.
#[cfg(feature = "llvm")]
#[test]
fn threads_race_nothing() {
  let clang = Command::new("clang-22").arg("--version").output();
  if !clang.is_ok_and(|o| o.status.success()) {
    eprintln!("no clang-22, which has the ThreadSanitizer for our LLVM: not run");
    return;
  }
  check_all("llvm", |program, dir| {
    if !program.source.contains("use thread") {
      return Ok(program.expected.clone());
    }
    let exe = build_llvm(Compiler::new().with_thread_sanitizer(true), program, dir)?;
    let output = run(program, Command::new(exe).current_dir(dir), true)?;
    // (How much memory it takes is the sanitizer's doing here.)
    if program.source.contains("VmRSS") {
      return Ok(program.expected.clone());
    }
    Ok(output)
  });
}

/// The programs with HTTP servers give the same with those on several threads (`Server.threads`), and
/// ThreadSanitizer finds nothing.
#[cfg(feature = "llvm")]
#[test]
fn servers_do_the_same_on_threads() {
  let clang = Command::new("clang-22").arg("--version").output();
  let watched = clang.is_ok_and(|o| o.status.success());
  check_all("llvm", |program, dir| {
    // (`http_handler_timeout`'s handler waits for a task of the main thread's, so it can't be on another.)
    let serves = program.source.contains(".listen_on(") && program.name != "http_handler_timeout";
    if !serves || program.source.contains("use thread") {
      return Ok(program.expected.clone());
    }
    let source = (program.source).replace(".listen_on(", ".threads(2).listen_on(");
    let program = Program {
      source,
      ..program.clone()
    };
    let exe = build_llvm(
      Compiler::new().with_thread_sanitizer(watched),
      &program,
      dir,
    )?;
    let started = std::time::Instant::now();
    let output = run(&program, Command::new(exe).current_dir(dir), true)?;
    // It doesn't wait for a connection that it has kept to itself (`let_threads_end`): that's 30 s.
    if started.elapsed().as_secs() >= 20 {
      return Err(format!("it took {:?} to end", started.elapsed()));
    }
    // What a handler prints and what the client does are on different threads, so either can be first.
    let lines = |text: &str| {
      let mut lines: Vec<String> = text.lines().map(str::to_string).collect();
      lines.sort();
      lines
    };
    if lines(&output) == lines(&program.expected) {
      return Ok(program.expected.clone());
    }
    Ok(output)
  });
}

/// The programs about loops that are made without checks, and those with vectors, do the same with nothing made for
/// wider processors, and as `ds compile` makes them, on this one, on one that has only what all
/// have, and on one with AVX2 and no more. (An emulator is those, `qemu-x86_64`, if it's installed.)
#[cfg(all(feature = "llvm", target_arch = "x86_64"))]
#[test]
fn loops_do_the_same_on_any_processor() {
  if !std::arch::is_x86_feature_detected!("avx2") {
    eprintln!("this processor has no AVX2: only an emulator runs a loop made for it, if any");
  }
  if !std::arch::is_x86_feature_detected!("avx512vbmi2") {
    eprintln!(
      "this processor hasn't the AVX-512 that's used: no loop made for it is run by any test"
    );
  }
  let emulator = Command::new("qemu-x86_64").arg("--version").output();
  let emulates = emulator.is_ok_and(|o| o.status.success());
  if !emulates {
    eprintln!("no qemu-x86_64: only running on this processor");
  }
  let names = [
    "arrays_made",
    "arrays_made_overflow",
    "counters",
    "loops_without_checks",
    "counters_overflow",
    "products",
    "products_overflow",
    "simd",
    "simd_as",
    "simd_beside_loops",
    "simd_bytes",
    "simd_held",
    "simd_integers",
    "simd_dot2_overflow",
    "simd_lookup_out_of_range",
    "simd_masks",
    "simd_products",
    "simd_store_into_shorter",
    "simd_store_loops",
    "simd_store_loop_out_of_range",
    "simd_sums_overflow",
    "simd_unsigned_sums_overflow",
    "simd_count_overflow",
    "simd_overflow",
    "simd_small_integers",
    "simd_versions",
    "simd_versions_out_of_range",
    "simd_versions_products",
    "simd_versions_out_of_range_by_data",
    "simd_versions_top",
    "sums",
    "sums_overflow",
    "sums_wrap",
    "totals",
    "totals_dip",
    "totals_index",
    "totals_overflow",
    "totals_room",
    "tables",
    "tables_borrow",
    "tables_out_of_range",
    "tables_overflow",
  ];
  let programs: Vec<Program> = programs()
    .into_iter()
    .filter(|p| names.contains(&p.name.as_str()))
    .collect();
  assert_eq!(programs.len(), names.len());
  // A total that has to be right for the wide loop to be right, and that is long enough for it.
  let long = Program {
    name: "long".to_string(),
    source: "use os::{ args }
let n = args().length() as i32 + 5000
let xs = for i in 0..n { i * 7 % 1000 }
print(xs[4999])
print(for x in xs |0| |a| a + x)
"
    .to_string(),
    expected: format!("993\n{}\n", (0..5000).map(|i| i * 7 % 1000).sum::<i32>()),
    failure: None,
    backtrace: None,
    modules: Vec::new(),
  };
  // Functions with vectors that call each other last, for longer than there's stack for. (Built to run fast, that
  // takes none.)
  let deep = Program {
    name: "deep".to_string(),
    source: "use os::{ args }
use simd::{ f32x8 }
f down(n: i32, xs: [f32], sum: f32): f32 {
  let v = for i in 0..1 |f32x8::splat(0)| |s| s + f32x8::load(xs, n % 8 + i)
  if n == 0 { sum + v.sum() } else { across(n - 1, xs, sum + v.at(0)) }
}
f across(n: i32, xs: [f32], sum: f32): f32 = down(n, xs, sum - 1)
let xs = for i in 0..16 { (i + 1) as f32 }
print(down(args().length() as i32 + 1000000, xs, 0))
"
    .to_string(),
    expected: "3500036\n".to_string(),
    ..long.clone()
  };
  let programs: Vec<Program> = programs.into_iter().chain([long, deep]).collect();
  let ways = [WideLoops::None, WideLoops::Long, WideLoops::Any];
  let failures = in_parallel(programs.len() * ways.len(), |i| {
    let (program, wide) = (&programs[i / ways.len()], ways[i % ways.len()]);
    let dir = tempfile::tempdir().expect("temp dir");
    let exe =
      build_llvm(Compiler::new().with_wide_loops(wide), program, dir.path()).expect("builds");
    let ir = fs::read_to_string(exe.with_file_name("index.ll")).expect("read IR");
    // (A `dot` of an array is one that's always made so, however loops are.)
    let mut made = ir
      .lines()
      .filter(|l| l.starts_with("define ") && !l.contains("@ds_"));
    let has = made.any(|l| l.contains(".wide"));
    assert_eq!(has, wide != WideLoops::None, "{} {:?}", program.name, wide);
    // (Without this, what's after one can be a lot slower. LLVM says it by itself of what has vectors.)
    if ir.contains(".wide1") {
      assert!(ir.contains("call void @llvm.x86.avx.vzeroupper"));
    }
    let on = |cpu: &str| {
      let mut cmd = Command::new("qemu-x86_64");
      cmd.args(["-cpu", cpu]).arg(&exe);
      cmd
    };
    let mut runs = vec![("here", Command::new(&exe))];
    if emulates && has {
      runs.push(("on an old one", on("Nehalem")));
      // (All that the emulator can do, which AVX2 is part of and AVX-512 isn't.)
      runs.push(("on one with AVX2", on("max")));
    }
    let differ = runs.iter_mut().filter_map(|(on, cmd)| {
      let how = format!("{} ({:?}) {}", program.name, wide, on);
      let cmd = cmd.current_dir(dir.path());
      // (Of the versions of a function, some are part of what calls them.)
      let ran = match program.source.contains("use simd") {
        true => run_whatever_is_inlined(program, cmd),
        false => run(program, cmd, true),
      };
      match ran {
        Ok(stdout) if stdout == program.expected => None,
        Ok(stdout) => Some(format!("{how}: prints\n{stdout}")),
        Err(e) => Some(format!("{how}: {e}")),
      }
    });
    differ.collect::<Vec<_>>()
  });
  let failures: Vec<String> = failures.into_iter().flatten().collect();
  assert!(failures.is_empty(), "{}", failures.join("\n\n"));
}

/// Programs with their object files made in several parts (`codegen::llvm::parts`), as only large
/// ones are otherwise: each does the same, and so do its backtraces, which need the last part to stay
/// last.
#[cfg(feature = "llvm")]
#[test]
fn programs_llvm_in_parts() {
  check_built_another_way(|program, dir| {
    let exe = build_llvm(Compiler::new().with_part_size(50), program, dir)?;
    let left: Vec<_> = fs::read_dir(dir.join("output/llvm"))
      .map_err(|e| e.to_string())?
      .filter_map(|e| e.ok().map(|e| e.file_name()))
      .filter(|name| name.to_string_lossy().ends_with(".0.o"))
      .collect();
    if !left.is_empty() {
      return Err(format!("{:?} left behind", left));
    }
    run(program, Command::new(exe).current_dir(dir), true)
  });
}

/// Programs optimized in units kept in a cache they share (`codegen::llvm::units`), as
/// only large ones are with `--incremental` otherwise. Much of what a program links was made for another.
/// Backtraces have other functions in them, as other ones are inlined.
#[cfg(feature = "llvm")]
#[test]
fn programs_llvm_incremental() {
  let cache = tempfile::tempdir().expect("temp dir");
  check_built_another_way(|program, dir| {
    let compiler = Compiler::new()
      .with_incremental_from(0)
      .reusing_builds_in(Some(cache.path().to_path_buf()));
    build_llvm(compiler, program, dir)?;
    let exe = dir.join("output/llvm-incremental/main");
    let stdout = run_whatever_is_inlined(program, Command::new(&exe).current_dir(dir))?;
    // What failed gives its own name, and the last frame is `main`'s, whatever's between them.
    if let Some(backtrace) = &program.backtrace {
      let mut cmd = Command::new(exe);
      let (_, stderr, _) = run_to_a_failure(cmd.current_dir(dir).env("TZ", "UTC"))?;
      let ends = |text: &str| {
        let mut frames = text.lines().filter(|l| l.starts_with("  in "));
        let first = frames.next().map(str::to_string);
        (
          first.clone(),
          frames.next_back().map(str::to_string).or(first),
        )
      };
      if ends(&stderr) != ends(backtrace) {
        return Err(format!(
          "expected the ends of:\n{}but got:\n{}",
          backtrace, stderr
        ));
      }
    }
    Ok(stdout)
  });
}

/// Programs built as `ds run` builds them: unoptimized, each function compiled on its
/// own and kept in a cache the programs share (`codegen::llvm::pieces`), so most of what
/// a program links was compiled for another. What it prints is what the optimized build
/// prints. A program that fails on purpose writes the same too, before its backtrace, which
/// has the functions an optimized build inlines.
#[cfg(feature = "llvm")]
#[test]
fn programs_llvm_dev() {
  let cache = tempfile::tempdir().expect("temp dir");
  check_built_another_way(|program, dir| {
    let compiler = Compiler::new()
      .with_profile(compile::manifest::Profile::Dev)
      .reusing_builds_in(Some(cache.path().to_path_buf()));
    build_llvm(compiler, program, dir)?;
    run_whatever_is_inlined(
      program,
      Command::new(dir.join("output/llvm-dev/main")).current_dir(dir),
    )
  });
  // (A build with debug info compiles everything every time, with no cache.)
  if std::env::var_os("DS_PROGRAMS_DEBUG").is_none() {
    let kept = fs::read_dir(cache.path().join("units")).map_or(0, |d| d.count());
    assert!(kept > 0, "no function was kept in the cache");
  }
}

/// What arrives just as a `within` gives up isn't lost. The program is kept busy after each
/// byte is sent, until the read's time is up, so it notices both at once. (It isn't one of
/// tests/programs, as how much it allocates depends on when things happen.)
#[cfg(feature = "llvm")]
#[test]
fn within_loses_nothing() {
  let program = Program {
    name: "within_loses_nothing".to_string(),
    modules: Vec::new(),
    source: r#"use net::{ connect, listen, Connection, Listener }
use time::{ now, sleep, within }

let count = 200

f send_slowly(server: Listener) = with let conn = server.accept().await? {
  for i in 0..count {
    conn.write([i % 251].to_bytes()).await?
    let start = now()
    while now() < start + 4 { }
    sleep(2).await
  }
  count
}

// One `within` in another, so that what's read has further to go. The one that's due first gives up.
f read_soon(conn: Connection, ms: number) = match within(ms, conn.read()).await {
  Result::Ok(value) => value?,
  Result::Err(error) => Option::Some(b""),
}

let server = listen("127.0.0.1:0").await?
let sent = send_slowly(server)
let conn = connect(server.address()).await?
let got = while true |{ bytes: b"", inner: 0, outer: 0, n: 0 }| |s| match within(1, read_soon(conn, if s.n % 2 == 0 { 1 } else { 3 })).await {
  Result::Ok(value) => match value? {
    Option::Some(value) => {
      bytes: s.bytes + value,
      inner: if value.length() == 0 { s.inner + 1 } else { s.inner },
      outer: s.outer,
      n: s.n + 1,
    },
    Option::None => break s,
  },
  Result::Err(error) => { bytes: s.bytes, inner: s.inner, outer: s.outer + 1, n: s.n + 1 },
}
print(sent.await?)
print(got.bytes.length())
print(got.bytes == (for i in 0..count { i % 251 }).to_bytes())
print(got.inner > 0)
print(got.outer > 0)
"#
    .to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let compiler = Compiler::new().with_memory_report(true);
  let exe = build_llvm(compiler, &program, dir.path()).expect("builds");
  let (stdout, stderr) = run_with_stderr(&mut Command::new(exe)).expect("runs");
  assert_eq!(stdout, "200\n200\ntrue\ntrue\ntrue\n");
  assert!(stderr.contains("ds-memory: live=0 "), "{}", stderr);
}

/// What `window` asks a Linux desktop of the user's preferences, over D-Bus, with stand-ins for it
/// (`tests/sdl/dbus.c`) and for SDL: how they are as the window opens and as they change; that X11, where
/// larger text is in the window's scale already, has none of its own; and a desktop that knows none, or never answers.
#[cfg(all(feature = "llvm", target_os = "linux"))]
#[test]
fn window_asks_the_desktop() {
  let program = Program {
    name: "window_asks_the_desktop".to_string(),
    modules: Vec::new(),
    source: r#"use window::{ Window, Event }

let win = Window::open("one", 32, 24)?
print(win.preferences())
for i in 0..6 {
  print(for e in win.events() where match e { Event::PreferencesChanged => true, _ => false } e)
}
print(win.preferences())
"#
    .to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
  for (source, library) in [("sdl3.c", "libSDL3.so.0"), ("dbus.c", "libdbus-1.so.3")] {
    let built = Command::new("cc")
      .args(["-shared", "-fPIC", "-o"])
      .arg(dir.path().join(library))
      .arg(
        Path::new(env!("CARGO_MANIFEST_DIR"))
          .join("tests/sdl")
          .join(source),
      )
      .status()
      .expect("run cc");
    assert!(built.success(), "{} doesn't compile", source);
  }
  let run = |system: &str, desktop: &str| {
    let log = dir.path().join("log.txt");
    let _ = fs::remove_file(&log);
    let out = Command::new(&exe)
      .env("LD_LIBRARY_PATH", dir.path())
      .env("SDL_LOG", &log)
      .env("SDL_SYSTEM", system)
      .env("DESKTOP", desktop)
      .env("DBUS_SESSION_BUS_ADDRESS", "unix:path=/nowhere")
      .output()
      .expect("run the program");
    let said = String::from_utf8_lossy(&out.stdout) + String::from_utf8_lossy(&out.stderr);
    let log = fs::read_to_string(&log).unwrap_or_default();
    let sdl = ["hint", "init", "window", "renderer", "destroy", "quit"];
    let log = log
      .lines()
      .filter(|l| !sdl.iter().any(|w| l.starts_with(w)));
    format!(
      "{}--- D-Bus ---\n{}",
      said,
      log.collect::<Vec<_>>().join("\n")
    )
  };
  insta::assert_snapshot!("window_asks_the_desktop", run("wayland", "gnome"));
  insta::assert_snapshot!("window_asks_the_desktop_on_x11", run("x11", "gnome"));
  for desktop in ["bare", "silent"] {
    let said = run("wayland", desktop);
    let usual = "Preferences { dark: false, high_contrast: false, text_scale: 1 }\n";
    assert!(
      said.starts_with(usual) && !said.contains("high_contrast: true"),
      "{}: {}",
      desktop,
      said
    );
  }
}

/// Runs `source` with a stand-in for the system's devices, `stand_in`, loaded before its own libraries. `class` is the folder that
/// `folder` names, for what the system says of them. It's the snapshot `name`, and with none it starts with `none`.
#[cfg(all(feature = "llvm", target_os = "linux"))]
fn uses_devices(name: &str, source: &str, stand_in: &str, folder: &str, class: &Path, none: &str) {
  let program = Program {
    name: name.to_string(),
    modules: Vec::new(),
    source: source.to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let library = dir.path().join("stand_in.so");
  let built = Command::new("cc")
    .args(["-shared", "-fPIC", "-pthread", "-o"])
    .arg(&library)
    .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join(stand_in))
    .arg("-ldl")
    .status()
    .expect("run cc");
  assert!(built.success(), "{} doesn't compile", stand_in);
  let run = |exe: &Path, class: &Path| {
    let out = Command::new(exe)
      .env("LD_PRELOAD", &library)
      .env(folder, class)
      // (It takes an empty array that a global has for a leak. The first build counts what's left.)
      .env("ASAN_OPTIONS", "detect_leaks=0")
      .output()
      .expect("run the program");
    (String::from_utf8_lossy(&out.stdout) + String::from_utf8_lossy(&out.stderr)).into_owned()
  };
  let build = |compiler| build_llvm(compiler, &program, dir.path()).expect("builds");
  let counted = run(&build(Compiler::new().with_memory_report(true)), &class);
  let (expected, counts) = counted.split_once("ds-memory: ").expect("a memory report");
  assert!(counts.starts_with("live=0 "), "{}", counts);
  let exe = build(Compiler::new());
  insta::assert_snapshot!(name, expected);
  // With no devices, nor a folder for them.
  let without = run(&exe, &dir.path().join("nowhere"));
  assert!(without.starts_with(none), "{}", without);
  // A device has a thread of its own: it and the program's share nothing that's not theirs to, and use nothing freed.
  let clang = Command::new("clang-22").arg("--version").output();
  if !clang.is_ok_and(|o| o.status.success()) {
    eprintln!("no clang-22, which has the sanitizers for our LLVM: not run with them");
    return;
  }
  for compiler in [
    Compiler::new().with_thread_sanitizer(true),
    Compiler::new().with_address_sanitizer(true),
  ] {
    assert_eq!(run(&build(compiler), &class), expected);
  }
}

/// `hid` with a stand-in for the system's devices (`tests/hid/hidraw.c`): listing them, reports and features to and from one,
/// giving up on a read, one that's taken out or closed while it's read, and why others can't be opened.
#[cfg(all(feature = "llvm", target_os = "linux"))]
#[test]
fn hid_uses_devices() {
  let dir = tempfile::tempdir().expect("temp dir");
  let class = dir.path().join("class");
  let mouse: &[u8] = b"\x05\x01\x09\x02\xa1\x01\xc0";
  for (n, says, about) in [
    (0, "HID_ID=0003:00001209:000005DC\nHID_NAME=Echo \u{1f}gadget 🦆\nHID_PHYS=usb-1/input0\nHID_UNIQ=A1\n", mouse),
    (1, "DRIVER=hid-generic\nHID_ID=0005:0000046D:0000C077\nHID_NAME=\n", mouse),
    (10, "HID_ID=0003:0000046D:00000001\nHID_NAME=The last", b""),
    (2, "HID_ID=0003:0000046D:00000002\nHID_NAME=In use\n", b""),
    (3, "HID_ID=0003:0000046D:00000003\nHID_NAME=Not one\n", b""),
    (4, "HID_NAME=It doesn't say\n", b""),
  ] {
    let at = class.join(format!("hidraw{n}")).join("device");
    fs::create_dir_all(&at).expect("a folder");
    fs::write(at.join("uevent"), says).expect("write");
    fs::write(at.join("report_descriptor"), about).expect("write");
  }
  fs::create_dir_all(class.join("hidraw")).expect("a folder");
  uses_devices(
    "hid_uses_devices",
    r#"use hid::{ devices, open, Device, DeviceInfo, Report, HidError }
use time::{ within, sleep }

f show(r: Result<Report, HidError>): string = match r { Result::Ok(value) => "${value.id} ${value.data.to_text_lossy()}", Result::Err(error) => error.message() }

let all = devices().await
for d in all { print((d.path, d.vendor, d.product, d.name, d.serial, d.usages, d.descriptor.length())) }
for d in all { match d.open().await { Result::Ok => print("${d.path} opened"), Result::Err(error) => print((error, error.message())) } }
match open(0x46d, 0xffff).await { Result::Ok => print("opened"), Result::Err(error) => print(error.message()) }

let gadget = open(0x1209, 0x5dc).await?
print(gadget.info().usages)
let read = gadget.read()
print(gadget.write(b"hello", id=1).await)
print(show(read.await))

// Many, both ways, with none lost.
let sent = for i in 0..300 { gadget.write([(i % 256) as u8, (i / 256) as u8].to_bytes(), id=1).await }
let came = for i in 0..300 |0| |came| match gadget.read().await {
  Result::Ok(value) => if value.id == 1 && value.data[0] == (i % 256) as u8 { came + 1 } else { came },
  Result::Err => came,
}
print((sent.all(f(r) = r == Result::Ok(true)), came))

print(gadget.feature(2).await)
gadget.set_feature(b"abcdef", id=2).await?
gadget.set_feature(b"!", id=3).await?
print((show(gadget.feature(2).await), show(gadget.feature(3).await)))

// Giving up on a read, and then all that has come at once.
print(within(20, gadget.read()).await)
gadget.write(b"twice", id=1).await?
let first = gadget.read().await
sleep(20).await
print((show(first), gadget.waiting().await, gadget.waiting().await))

// Taken out, while two wait.
let waits = [gadget.read(), gadget.read()]
gadget.write(b"unplug").await?
print((show(waits[0].await), show(waits[1].await), gadget.waiting().await))
print([gadget.close(), gadget.close()])

// Closed, while one waits; and one that's left open.
let again = open(0x1209, 0x5dc).await?
let read = again.read()
again.close()
print((show(read.await), again.write(b"x").await))
open(0x1209, 0x5dc).await?
"#,
    "tests/hid/hidraw.c",
    "HID_DIR",
    &class,
    "device 046d:ffff isn't connected\n",
  );
}

/// `usb` with a stand-in for the system's devices (`tests/usb/usbfs.c`): listing them, claiming, transfers, giving up on some, one
/// that stalls, one that's taken out or closed while it's read, and why others can't be opened.
#[cfg(all(feature = "llvm", target_os = "linux"))]
#[test]
fn usb_uses_devices() {
  let dir = tempfile::tempdir().expect("temp dir");
  let class = dir.path().join("class");
  // Of its two configurations it's in the second, which has an interface with two forms and a hidden one after something unknown.
  let gadget: &[u8] = &[
    18, 1, 0, 2, 0, 0, 0, 64, 0x09, 0x12, 0xdc, 0x05, 0, 1, 1, 2, 3, 2, //
    9, 2, 25, 0, 1, 1, 0, 0x80, 50, 9, 4, 0, 0, 1, 3, 1, 1, 0, 7, 5, 0x85, 3, 8, 0, 10, //
    9, 2, 71, 0, 2, 2, 0, 0x80, 50, 9, 4, 0, 0, 0, 255, 0, 0, 0, 9, 4, 0, 1, 2, 255, 0, 0,
    0, //
    7, 5, 0x81, 2, 0, 2, 0, 7, 5, 0x02, 2, 0, 2, 0, 5, 36, 1, 2, 3, //
    9, 4, 1, 0, 1, 3, 1, 1, 0, 7, 5, 0x83, 3, 64, 0, 1,
  ];
  let same_place: &[u8] = &[
    18, 1, 0, 2, 9, 0, 0, 64, 0x01, 0, 0x02, 0, 0, 1, 1, 2, 3, 1, 9, 2, 255,
  ];
  for (folder, says, about) in [
    ("1-1", "001/2 1209 05dc 2 Echo\u{1f}gadget Ducks A1", gadget),
    // The same place as the first, by the time it's opened.
    ("1-1.4", "001/2 0001 0002 1 Gone", same_place),
    ("1-2", "001/3 046d c077 1", b""),
    ("usb1", "001/1 1d6b 0002 1 A_hub Linux", same_place),
    ("2-1", "002/10 046d c078  ", b""),
    ("1-1:1.0", "001/9 1209 05dc 1", b""),
  ] {
    let at = class.join(folder);
    fs::create_dir_all(&at).expect("a folder");
    let mut says = says.split(' ');
    let (bus, number) = says.next().expect("a place").split_once('/').expect("two");
    fs::write(at.join("busnum"), format!("{bus}\n")).expect("write");
    fs::write(at.join("devnum"), format!("{number}\n")).expect("write");
    for file in [
      "idVendor",
      "idProduct",
      "bConfigurationValue",
      "product",
      "manufacturer",
      "serial",
    ] {
      if let Some(is) = says.next() {
        fs::write(at.join(file), format!("{is}\n")).expect("write");
      }
    }
    fs::write(at.join("descriptors"), about).expect("write");
  }
  fs::create_dir_all(class.join("not one")).expect("a folder");
  uses_devices(
    "usb_uses_devices",
    r#"use usb::{ devices, open, UsbError }
use time::{ within, sleep }

f show(r: Result<bytes, UsbError>): string = match r { Result::Ok(value) => value.to_text_lossy(), Result::Err(error) => error.message() }
match open(0x46d, 0xffff).await { Result::Ok => print("opened"), Result::Err(error) => print(error.message()) }
let every = devices().await
for d in every { print(d) }
for d in every { match d.open().await { Result::Ok(value) => print(("opened", value.close())), Result::Err(error) => print((error, error.message())) } }

let gadget = open(0x1209, 0x5dc).await?
print(show(gadget.read(0x81).await))
print((gadget.claim(2).await, gadget.claim(1).await, gadget.claim(1, force=true).await, gadget.claim().await, gadget.claim().await))
print((gadget.set_alternate(0, 1).await, gadget.set_alternate(0, 2).await))
print((gadget.control_in(1, 100, value=0x1234, index=0xfedc).await, gadget.control_in(1, 5).await, gadget.control_in(9, 5).await))

// A read that waits, and as many as there are.
let read = gadget.read(0x81)
print(gadget.write(0x02, b"hello").await)
print(show(read.await))
let reads = for i in 0..20 { gadget.read(0x81) }
for i in 0..20 { gadget.write(0x02, "${i}".to_bytes()).await? }
print(for r in reads { show(r.await) })
let large = (for i in 0..100000 { (i % 251) as u8 }).to_bytes()
print(gadget.write(0x02, large).await)
let none = b""
let got = for i in 0..2 |none| |got| { got + gadget.read(0x81, 100000).await? }
print(got == large)
gadget.write(0x02, b"too long").await?
print((gadget.read(0x81, 3).await, gadget.read(0x81, 3).await))

// Giving up on the first of two: what it had is the other's, and what comes then the next one's.
gadget.control_out(2).await?
let short = within(20, gadget.read(0x81, 100))
let long = gadget.read(0x81, 200)
print(short.await)
print(show(long.await))
gadget.write(0x02, b"after").await?
print(show(gadget.read(0x81).await))
print((within(5, gadget.read(0x81)).await, within(5, gadget.read(0x83)).await))

// An endpoint that stalls.
print((gadget.write(0x02, b"stall").await, gadget.write(0x02, b"x").await))
print((gadget.clear_halt(0x02).await, gadget.write(0x02, b"x").await, show(gadget.read(0x81).await)))

// Released while one waits, with what had come for it.
gadget.control_out(2).await?
let left = gadget.read(0x81)
sleep(5).await
print(gadget.release().await)
print(show(left.await))
gadget.claim().await?
print(within(20, gadget.read(0x81)).await)

// Closed while some wait. One that's opened again waits until it's done.
let waits = [gadget.read(0x81), gadget.read(0x81), gadget.read(0x81, 3)]
sleep(5).await
print([gadget.close(), gadget.close()])
print((for w in waits { show(w.await) }, gadget.write(0x02, b"").await))
let again = open(0x1209, 0x5dc).await?
again.claim().await?

// Taken out, while two wait.
let last = [again.read(0x81), again.read(0x81)]
again.control_out(3).await?
print((show(last[0].await), show(last[1].await), show(again.read(0x81).await), again.control_out(3).await))
print(again.close())
sleep(20).await
"#,
    "tests/usb/usbfs.c",
    "USB_DIR",
    &class,
    "device 046d:ffff isn't connected\n",
  );
}

/// What `window` makes of SDL's gamepads, by the same stand-in as `window_calls_sdl`: one that's used, in a window with the
/// keyboard and one without, and others that come and go. And that a program does without them where SDL can't have them.
#[cfg(all(feature = "llvm", target_os = "linux"))]
#[test]
fn window_reads_gamepads() {
  let program = Program {
    name: "window_reads_gamepads".to_string(),
    modules: Vec::new(),
    source: r#"use window::{ Window }

let win = Window::open("one", 320, 240)?
let other = Window::open("two", 64, 64)?
let _ = for n in 1..=8 {
  print("-- ${n}")
  for e in win.events() { print(e) }
  for pad in win.gamepads() { print((pad.id, pad.held, pad.left, pad.right, pad.right_trigger)) }
  if n == 2 { print([win.rumble(1, 1, 0.5, 250), win.rumble(1, 7, -1, -1), win.rumble(2, 1, 1, 1)]) }
}
print("-- the other")
for e in other.events() { print(e) }
print(for pad in other.gamepads() { pad.name })
"#
    .to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
  let built = Command::new("cc")
    .args(["-shared", "-fPIC", "-o"])
    .arg(dir.path().join("libSDL3.so.0"))
    .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/sdl/sdl3.c"))
    .status()
    .expect("run cc");
  assert!(built.success(), "sdl3.c doesn't compile");
  let log = dir.path().join("log.txt");
  let run = |env: &str| {
    let _ = fs::remove_file(&log);
    let out = Command::new(&exe)
      .env("LD_LIBRARY_PATH", dir.path())
      .env("SDL_LOG", &log)
      .env("SDL_PADS", "1")
      .env(env, "1")
      .env_remove("DBUS_SESSION_BUS_ADDRESS")
      .env_remove("XDG_RUNTIME_DIR")
      .output()
      .expect("run the program");
    let said = String::from_utf8_lossy(&out.stdout) + String::from_utf8_lossy(&out.stderr);
    let log = fs::read_to_string(&log).unwrap_or_default();
    let of_pads = |l: &&str| {
      ["gamepad", "rumble", "init", "quit"]
        .iter()
        .any(|w| l.contains(w))
    };
    let log: Vec<_> = log.lines().filter(of_pads).collect();
    format!("{}--- SDL ---\n{}", said, log.join("\n"))
  };
  insta::assert_snapshot!("window_reads_gamepads", run("SDL_PADS"));
  let none = run("SDL_NO_PADS");
  assert!(
    !none.contains("Pad") && none.contains("-- the other\n[]\n"),
    "{}",
    none
  );
}

/// `window` with a stand-in for SDL (`tests/sdl/sdl3.c`), which a program loads as it would the
/// real one: what it's asked for to open windows and show images in them, and what its events
/// become. Then what the program says with no screen, with an SDL that has too little, and on a
/// thread; and that it takes the SDL beside it before any other. (`tests/programs/window_hidden.ds` has the rest, with no SDL.)
#[cfg(all(feature = "llvm", target_os = "linux"))]
#[test]
fn window_calls_sdl() {
  let program = Program {
    name: "window_calls_sdl".to_string(),
    modules: Vec::new(),
    source: r#"use window::{ Window, Key, Cursor, Node, Role }
use gfx::{ Image }
use thread::{ thread }
use os::{ args }

f on_a_thread() = thread(f(stop) = match Window::open("thread's", 1, 1) {
  Result::Ok(value) => "opened",
  Result::Err(error) => error.message(),
})

f report(win: Window) {
  for e in win.events() { print(e) }
  print(for key in [Key::Left, Key::Shift, Key::Char { c: "q" }, Key::Enter] where win.is_down(key) key)
}

if args().length() > 0 { print(on_a_thread().await) } else {
  match Window::open("one 🦆", 320, 240, resizable=true) {
    Result::Ok(win) => {
      let other = Window::open("two", 64, 64)?
      print((win.size(), win.scale(), win.pixels()))
      win.text_input(true)
      win.text_input(false)
      win.set_title("renamed")
      print(win.clipboard())
      print([win.set_clipboard("🦆\n"), win.clipboard() == "🦆\n"])
      report(win)
      let pixels = b"\x01\x02\x03\xff\x04\x05\x06\xff"
      print(win.show(Image { width: 2, height: 1, rgba: pixels }))
      print(win.show(Image { width: 2, height: 1, rgba: pixels }, smooth=true))
      print(win.show(Image { width: 1, height: 2, rgba: pixels }))
      print(win.shown())
      report(win)
      print((win.size(), win.scale(), win.pixels()))
      report(win)
      print((win.size(), win.scale(), win.pixels()))
      print(other.events())
      print([win.text_input_at(10, 20.5, 16), win.set_cursor(Cursor::Text)])
      print(win.events())
      print([win.text_input(false), win.set_cursor(Cursor::Hand), other.set_cursor(Cursor::Wait), win.set_cursor(Cursor::Text)])
      print(win.events())
      print([win.set_visible(false), win.is_visible(), win.show(Image { width: 1, height: 2, rgba: pixels }), win.set_visible(true), win.is_visible()])
      let first = win.next_frame().await
      let took = for i in 0..20 |0.0| |sum| sum + win.next_frame().await
      print([first == 5.0, took >= 95.0, took < 200.0])
      let nodes = [Node { id: "n", role: Role::Label, name: "Hi", x: 0, y: 0, width: 1, height: 1 }]
      print([win.describe(nodes), win.described() == nodes, win.keep_described(), win.describe(nodes), win.described() == nodes])
      print((win.descriptions(), win.system()))
      let unseen = Window::open("three", 8, 8, visible=false)?
      print([unseen.is_visible(), unseen.set_visible(true), unseen.is_visible()])
      print([win.close(), win.is_open(), other.is_open()])
      print(win.system())
      print(other.preferences())
      print((other.events(), other.preferences(), unseen.events(), win.preferences()))
    },
    Result::Err(error) => print(error.message()),
  }
}
"#
    .to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
  // An SDL made of `source`, in a folder of its own.
  let sdl = |name: &str, source: &Path| {
    let at = dir.path().join(name);
    fs::create_dir_all(&at).expect("a folder");
    let built = Command::new("cc")
      .args(["-shared", "-fPIC", "-o"])
      .arg(at.join("libSDL3.so.0"))
      .arg(source)
      .status()
      .expect("run cc");
    assert!(built.success(), "{} doesn't compile", source.display());
    at
  };
  let stand_in = sdl(
    "sdl",
    &Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/sdl/sdl3.c"),
  );
  let empty = dir.path().join("empty.c");
  fs::write(&empty, "int SDL_nothing;\n").expect("write");
  let too_old = sdl("old", &empty);
  let log = dir.path().join("log.txt");
  let run_at = |exe: &Path, sdl: &Path, args: &[&str], env: &[(&str, &str)]| {
    let _ = fs::remove_file(&log);
    let out = Command::new(exe)
      .args(args)
      .env("LD_LIBRARY_PATH", sdl)
      .env("SDL_LOG", &log)
      .env("LC_ALL", "C.UTF-8")
      // (Not what the desktop here has.)
      .env_remove("DBUS_SESSION_BUS_ADDRESS")
      .env_remove("XDG_RUNTIME_DIR")
      .envs(env.iter().copied())
      .output()
      .expect("run the program");
    let text = String::from_utf8_lossy(&out.stdout) + String::from_utf8_lossy(&out.stderr);
    let log = fs::read_to_string(&log).unwrap_or_default();
    format!("{}--- SDL ---\n{}", text, log)
  };
  let run = |sdl: &Path, args: &[&str], env: &[(&str, &str)]| run_at(&exe, sdl, args, env);
  insta::assert_snapshot!("window_calls_sdl", run(&stand_in, &[], &[]));
  // On a Mac's Retina screen, and on X11 with everything twice as large: the same but for the pixels,
  // or for what SDL is asked for and says.
  let on = |density, content| {
    let screen = [("SDL_DENSITY", density), ("SDL_CONTENT", content)];
    let said = run(&stand_in, &[], &screen);
    let shown = |line: &&str| {
      !["KeyDown", "KeyUp", "Text", "Focus", "hint"]
        .iter()
        .any(|w| line.contains(w))
    };
    let (first, _) = said.split_once("\ndestroy window").unwrap_or((&said, ""));
    first
      .lines()
      .filter(shown)
      .take(47)
      .collect::<Vec<_>>()
      .join("\n")
  };
  insta::assert_snapshot!("window_on_a_retina_screen", on("2", "1"));
  insta::assert_snapshot!("window_on_a_scaled_x11", on("1", "2"));
  // What each system knows a window by.
  for (system, known) in [
    ("cocoa", "SystemWindow::Cocoa { window: 139637976727659 }"),
    (
      "wayland",
      "SystemWindow::Wayland { display: 139637976731755, surface: 139637976727659 }",
    ),
  ] {
    let said = run(&stand_in, &[], &[("SDL_SYSTEM", system)]);
    assert!(said.contains(known), "{}", said);
  }
  // Where the locale can't write what's composed, X11's SDL isn't asked for it, which would crash it.
  let plain = run(&stand_in, &[], &[("LC_ALL", "C")]);
  assert!(!plain.contains("SDL_IME_IMPLEMENTED_UI"), "{}", plain);
  let no_screen = run(&stand_in, &[], &[("SDL_NO_SCREEN", "1")]);
  assert!(
    no_screen.starts_with("the stand-in's error\n--- SDL"),
    "{}",
    no_screen
  );
  assert_eq!(
    run(&too_old, &[], &[]),
    "the SDL 3 that was found is too old: it has no SDL_GetError\n--- SDL ---\n"
  );
  assert_eq!(
    run(&stand_in, &["thread"], &[]),
    "a window can only be opened by the program's first thread\n--- SDL ---\n"
  );

  // An SDL in the program's own folder, here reached through a link from another: it's taken
  // before the one that's installed.
  let game = dir.path().join("game");
  fs::create_dir_all(&game).expect("a folder");
  fs::copy(&exe, game.join("game")).expect("copy the program");
  let link = dir.path().join("link");
  std::os::unix::fs::symlink(game.join("game"), &link).expect("a link");
  let beside = game.join("libSDL3.so.0");
  fs::copy(stand_in.join("libSDL3.so.0"), &beside).expect("copy the stand-in");
  let no_screen = &[("SDL_NO_SCREEN", "1")];
  let took_beside = run_at(&link, &too_old, &[], no_screen);
  assert!(
    took_beside.starts_with("the stand-in's error\n"),
    "{}",
    took_beside
  );
  // One there that can't be loaded: the one that's installed does, and with none, it says why.
  fs::write(&beside, "not a library").expect("write");
  let took_installed = run_at(&link, &stand_in, &[], no_screen);
  assert!(
    took_installed.starts_with("the stand-in's error\n"),
    "{}",
    took_installed
  );
  let neither = run_at(&link, &game.join("none"), &[], &[]);
  assert!(
    neither.starts_with("the SDL 3 beside the program can't be loaded: ")
      && neither.contains("game/libSDL3.so.0: "),
    "{}",
    neither
  );
}

/// `audio` with a stand-in for SDL (`tests/sdl/audio.c`): what it's asked for to open speakers and play sounds.
/// Then what the program says with no speakers, and on a thread; and that SDL is left running at the end when something else
/// has it open. (`tests/programs/audio_hidden.ds` has the rest, with no SDL.)
#[cfg(all(feature = "llvm", target_os = "linux"))]
#[test]
fn audio_calls_sdl() {
  let program = Program {
    name: "audio_calls_sdl".to_string(),
    modules: Vec::new(),
    source: r#"use audio::{ Microphone, Sound, Speakers, devices, microphones }
use thread::{ thread }
use os::{ args }

f open(name: string) = match Speakers::open(name) {
  Result::Ok(value) => "opened",
  Result::Err(error) => error.message(),
}

f listen(name: string) = match Microphone::open(name, rate=16000).await {
  Result::Ok(value) => {
    print((value.listen(0.25).await, value.read().duration()))
    print([value.hear([0.5]), value.is_open(), value.close(), value.is_open()])
  },
  Result::Err(error) => print(error.message()),
}

if args().length() > 0 { print(thread(f(stop) = open("")).await) } else {
  print(devices())
  print(open("Another"))
  let speakers = Speakers::open("Headphones 🎧")?
  let sound = Sound::of(8000, [0.5, -0.5, 0.25])
  let once = speakers.play(sound)
  // What's waiting in SDL, and then what it has taken and hasn't been heard yet.
  print(once.left())
  print([once.left() > 0.0, once.left() <= 20.0, once.is_playing()])
  let left = speakers.play(sound, volume=0.5, speed=2, pan=-0.5)
  let stereo = speakers.play(Sound::of(44100, [0.5, 0.5], channels=2), pan=1)
  print(once.finished().await)
  print([once.is_playing(), once.stop(), once.set_volume(1)])
  let music = speakers.play(sound, repeat=true)
  print([music.pause(), music.resume(), music.set_volume(0.25), music.set_speed(1.5), music.stop(), music.stop()])
  // Its place is another's now.
  let made = speakers.feed(22050)
  print([made.push([0.5]), made.is_playing(), music.is_playing()])
  print([speakers.set_volume(0.75), speakers.pass(1), speakers.close(), made.is_playing()])
  print(microphones())
  listen("Another").await
  listen("Microphone").await
  listen("").await
  print(open(""))
}
"#
    .to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");
  let built = Command::new("cc")
    .args(["-shared", "-fPIC", "-o"])
    .arg(dir.path().join("libSDL3.so.0"))
    .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/sdl/audio.c"))
    .status()
    .expect("run cc");
  assert!(built.success(), "the stand-in doesn't compile");
  let log = dir.path().join("log.txt");
  let run = |args: &[&str], env: &[(&str, &str)]| {
    let _ = fs::remove_file(&log);
    let out = Command::new(&exe)
      .args(args)
      .env("LD_LIBRARY_PATH", dir.path())
      .env("SDL_LOG", &log)
      .envs(env.iter().copied())
      .output()
      .expect("run the program");
    let text = String::from_utf8_lossy(&out.stdout) + String::from_utf8_lossy(&out.stderr);
    let log = fs::read_to_string(&log).unwrap_or_default();
    format!("{}--- SDL ---\n{}", text, log)
  };
  let said = run(&[], &[]);
  insta::assert_snapshot!("audio_calls_sdl", said);
  assert_eq!(
    run(&[], &[("SDL_ALSO", "1")]),
    said.strip_suffix("quit\n").expect("SDL is ended")
  );
  let no_device = run(&[], &[("SDL_NO_DEVICE", "1")]);
  assert!(no_device.contains("the stand-in's error"), "{}", no_device);
  let no_audio = run(&[], &[("SDL_NO_AUDIO", "1")]);
  assert!(
    no_audio.starts_with("[]\nthe stand-in's error\n"),
    "{}",
    no_audio
  );
  assert_eq!(
    run(&["thread"], &[]),
    "speakers and microphones can only be opened by the program's first thread\n--- SDL ---\n"
  );
}

/// `term` on a real terminal (docs/design/terminal.md), a pseudo-terminal of 24 rows and 80
/// columns: its size; raw mode, in which each key comes as it's pressed, unshown, and Ctrl-C is
/// a key; `restore()`; and the terminal put back when the program ends in raw mode, by `exit`
/// and by a signal. (`tests/programs/term_keys.ds` has the rest, with no terminal.)
#[cfg(all(feature = "llvm", unix))]
#[test]
fn term_drives_a_real_terminal() {
  use std::io::Read;
  use std::os::fd::{FromRawFd, OwnedFd};
  use std::process::Stdio;
  use std::time::Duration;

  let program = Program {
    name: "term_on_a_terminal".to_string(),
    modules: Vec::new(),
    source: r#"use term::{ raw, keys, size, Key }
use os::{ args, exit }
use time::{ sleep }

f echo_keys(): Task<number> = match keys().await {
  Option::Some(value) => if value.contains(Key::Ctrl { c: "q" }) { 0 } else {
    print(value)
    echo_keys().await
  },
  Option::None => 1,
}

print(size())
match raw() {
  Result::Ok(value) => {
    print("raw")
    if args().length() == 0 {
      let _ = echo_keys().await
      print(value.restore())
      print(value.restore())
    } else if args()[0] == "exit" {
      sleep(1000).await
      exit(3)
    } else {
      sleep(60000).await
    }
  },
  Result::Err(error) => print(error.message()),
}
"#
    .to_string(),
    expected: String::new(),
    failure: None,
    backtrace: None,
  };
  let dir = tempfile::tempdir().expect("temp dir");
  let exe = build_llvm(Compiler::new(), &program, dir.path()).expect("builds");

  // A pseudo-terminal: what the program writes, and whether the terminal echoes.
  struct Terminal {
    master: std::fs::File,
    slave: OwnedFd,
  }
  // Opened by hand rather than with `openpty`, which leaves both ends to any program started
  // meanwhile: tests on other threads start theirs all the time, and one that has them open
  // keeps the terminal from ending when this program does (`os_run_alone` sees them too).
  let open = || {
    let cloexec = |path: &std::ffi::CStr| {
      let fd = unsafe {
        libc::open(
          path.as_ptr(),
          libc::O_RDWR | libc::O_NOCTTY | libc::O_CLOEXEC,
        )
      };
      assert!(
        fd >= 0,
        "open {:?}: {}",
        path,
        std::io::Error::last_os_error()
      );
      unsafe { OwnedFd::from_raw_fd(fd) }
    };
    use std::os::fd::AsRawFd;
    let master = cloexec(std::ffi::CStr::from_bytes_with_nul(b"/dev/ptmx\0").unwrap());
    let fd = master.as_raw_fd();
    assert_eq!(unsafe { libc::grantpt(fd) }, 0, "grantpt");
    assert_eq!(unsafe { libc::unlockpt(fd) }, 0, "unlockpt");
    // Nothing else in the tests asks for a terminal's name, so `ptsname`'s buffer is ours.
    let name = unsafe { libc::ptsname(fd) };
    assert!(!name.is_null(), "ptsname");
    let slave = cloexec(unsafe { std::ffi::CStr::from_ptr(name) });
    let size = libc::winsize {
      ws_row: 24,
      ws_col: 80,
      ws_xpixel: 0,
      ws_ypixel: 0,
    };
    assert_eq!(
      unsafe { libc::ioctl(fd, libc::TIOCSWINSZ, &size) },
      0,
      "size"
    );
    Terminal {
      master: std::fs::File::from(master),
      slave,
    }
  };
  let echoes = |t: &Terminal| {
    use std::os::fd::AsRawFd;
    let mut settings: libc::termios = unsafe { std::mem::zeroed() };
    assert_eq!(
      unsafe { libc::tcgetattr(t.master.as_raw_fd(), &mut settings) },
      0
    );
    settings.c_lflag & libc::ECHO != 0
  };
  let start = |t: &Terminal, arg: Option<&str>| {
    let mut command = Command::new(&exe);
    command
      .args(arg)
      .stdin(Stdio::from(t.slave.try_clone().expect("slave")))
      .stdout(Stdio::from(t.slave.try_clone().expect("slave")))
      .stderr(Stdio::piped());
    command.spawn().expect("starts")
  };
  // Everything the terminal shows until the program has ended.
  let shown = |t: &Terminal| {
    let mut master = t.master.try_clone().expect("master");
    std::thread::spawn(move || {
      let mut all = Vec::new();
      let mut buf = [0u8; 4096];
      // Ends with an error (EIO) once nothing has the terminal open.
      while let Ok(n) = master.read(&mut buf) {
        if n == 0 {
          break;
        }
        all.extend_from_slice(&buf[..n]);
      }
      String::from_utf8_lossy(&all).replace('\r', "")
    })
  };

  // Keys, one at a time.
  let t = open();
  let mut child = start(&t, None);
  let output = shown(&t);
  std::thread::sleep(Duration::from_millis(300));
  assert!(!echoes(&t), "raw mode doesn't echo");
  let mut master = t.master.try_clone().expect("master");
  for key in [
    &b"a"[..],
    b"\x1b[A",
    b"\x03",
    b"\x1b",
    "é".as_bytes(),
    // A paste whose end comes in a later read, and a mouse report cut in two: each comes whole.
    b"\x1b[200~pas",
    b"te\x1b[201~",
    b"\x1b[<0;3",
    b";2M",
    b"\x1b[1;5A",
    b"\x11",
  ] {
    std::io::Write::write_all(&mut master, key).expect("types");
    std::thread::sleep(Duration::from_millis(100));
  }
  let status = child.wait().expect("ends");
  assert!(echoes(&t), "restore() puts it back");
  drop(t.slave);
  assert!(status.success(), "{:?}", status);
  assert_eq!(
    output.join().expect("reads"),
    "Option::Some(Size { rows: 24, cols: 80 })\nraw\n[Key::Char { c: \"a\" }]\n[Key::Up]\n[Key::Ctrl { c: \"c\" }]\n[Key::Esc]\n[Key::Char { c: \"é\" }]\n[Key::Paste { text: \"paste\" }]\n[Key::Mouse { mouse: Mouse { action: MouseAction::Press, button: 0, row: 1, col: 2, shift: false, ctrl: false, alt: false } }]\n[Key::Mod { key: Key::Up, shift: false, ctrl: true, alt: false }]\ntrue\nfalse\n"
  );

  // Put back when it exits in raw mode, and when a signal ends it, with the mouse and marked
  // pastes turned off.
  for how in ["exit", "signal"] {
    let t = open();
    let mut child = start(&t, Some(how));
    let output = shown(&t);
    std::thread::sleep(Duration::from_millis(300));
    assert!(!echoes(&t), "{}: raw", how);
    if how == "signal" {
      unsafe { libc::kill(child.id() as i32, libc::SIGTERM) };
    }
    let status = child.wait().expect("ends");
    assert!(echoes(&t), "{}: put back", how);
    drop(t.slave);
    assert!(
      output
        .join()
        .expect("reads")
        .ends_with("\x1b[?1006l\x1b[?1002l\x1b[?1000l\x1b[?2004l"),
      "{}: mouse and pastes off",
      how
    );
    match how {
      "exit" => assert_eq!(status.code(), Some(3)),
      _ => {
        use std::os::unix::process::ExitStatusExt;
        assert_eq!(status.signal(), Some(libc::SIGTERM))
      }
    }
  }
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
