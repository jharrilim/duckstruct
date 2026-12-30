//! `ds run` builds a program and becomes it: only the program's output, its input and its
//! exit status.

use std::path::Path;
use std::process::{Command, Output};

fn ds(dir: &Path, args: &[&str]) -> Command {
  let mut command = Command::new(env!("CARGO_BIN_EXE_ds"));
  command
    .args(args)
    .current_dir(dir)
    .env("NO_COLOR", "1")
    .env("DUCKSTRUCT_CACHE", dir.join("cache"));
  command
}

fn run(dir: &Path, args: &[&str]) -> Output {
  ds(dir, args).output().unwrap()
}

fn text(bytes: &[u8]) -> String {
  String::from_utf8_lossy(bytes).into_owned()
}

/// What programs can be built for and run here: JavaScript with Node, and natively with LLVM.
fn targets() -> Vec<&'static str> {
  let node = Command::new("node").arg("--version").output();
  let mut targets = Vec::new();
  if node.is_ok_and(|o| o.status.success()) {
    targets.push("js");
  }
  if cfg!(feature = "llvm") {
    targets.push("llvm");
  }
  targets
}

/// A project of one file, for `target`.
fn project(target: &str, main: &str) -> tempfile::TempDir {
  let dir = tempfile::tempdir().unwrap();
  std::fs::create_dir(dir.path().join("src")).unwrap();
  std::fs::write(
    dir.path().join("duckstruct.toml"),
    format!("entrypoint = \"src/main.ds\"\n\n[target]\nbackend = \"{target}\"\n"),
  )
  .unwrap();
  std::fs::write(dir.path().join("src/main.ds"), main).unwrap();
  dir
}

#[test]
fn a_file_runs_with_only_its_own_output() {
  let dir = tempfile::tempdir().unwrap();
  std::fs::write(dir.path().join("hello.ds"), "print(\"hello\")\n").unwrap();
  for target in targets() {
    for _ in 0..2 {
      let out = run(dir.path(), &["run", "hello.ds", "--target", target]);
      assert_eq!(text(&out.stdout), "hello\n", "{}", text(&out.stderr));
      assert_eq!(text(&out.stderr), "");
      assert!(out.status.success());
    }
  }
  // Nothing beside it.
  assert!(!dir.path().join("hello.js").exists());
}

/// Two modules of the same name are told apart by where they are, whatever the folder the
/// program is in is called.
#[test]
fn a_file_with_modules_of_the_same_name_runs() {
  let dir = tempfile::tempdir().unwrap();
  let app = dir.path().join("2-my app.v1");
  std::fs::create_dir_all(app.join("geometry")).unwrap();
  let files = [
    ("shapes.ds", "pub let sides = 3\n"),
    ("geometry/shapes.ds", "pub let sides = 4\n"),
    (
      "geometry/units.ds",
      "use shapes::{ sides }\npub f all(n) = n * sides\n",
    ),
    (
      "main.ds",
      "use shapes::{ sides }\nuse geometry::units::{ all }\nprint(all(10) + sides)\n",
    ),
  ];
  for (name, source) in files {
    std::fs::write(app.join(name), source).unwrap();
  }
  for target in targets() {
    let out = run(&app, &["run", "main.ds", "--target", target]);
    assert_eq!(text(&out.stdout), "43\n", "{}", text(&out.stderr));
  }
}

/// A function that's given to a module's, or that a module has, works on integers as one
/// that's called by its name does.
#[test]
fn functions_given_between_modules_work_on_integers() {
  let dir = tempfile::tempdir().unwrap();
  let files = [
    (
      "ops.ds",
      "use time::{ sleep }\n\
       pub f apply(by, a) = by(a)\n\
       pub f half(a) = a / 2\n\
       pub f twice(by) = f(a) = by(by(a))\n\
       pub let third = f(a) = a / 3\n\
       pub f later(by, a) = {\n  sleep(1).await\n  by(a)\n}\n\
       pub struct Op { run: f(i32): i32 }\n\
       pub let ops = [Op { run: half }, Op { run: f(a) = a / 3 }]\n\
       pub f run_all(a: i32) = for op in ops { op.run(a) }\n",
    ),
    (
      "main.ds",
      "use ops::{ apply, half, twice, third, later, run_all, Op }\n\
       struct Input { n: i32, big: i64 }\n\
       let input = Input::decode(\"{\\\"n\\\": 47, \\\"big\\\": 48}\")?\n\
       let n = input.n\n\
       print(\"${apply(half, n)} ${apply(half, input.big)} ${apply(half, 47.0)}\")\n\
       print(\"${apply(f(a) = a / 4, n)} ${apply(third, n)} ${third(input.big)}\")\n\
       print(\"${twice(half)(n)} ${later(half, n).await} ${sync later(third, n)}\")\n\
       let mine = Op { run: f(a) = a / 10 }\n\
       print(mine.run(n))\n\
       print(run_all(n))\n",
    ),
  ];
  for (name, source) in files {
    std::fs::write(dir.path().join(name), source).unwrap();
  }
  for target in targets() {
    let out = run(dir.path(), &["run", "main.ds", "--target", target]);
    assert_eq!(
      text(&out.stdout),
      "23 24 23.5\n11 15 16\n11 23 15\n4\n[23, 15]\n",
      "{}",
      text(&out.stderr)
    );
  }
}

#[test]
fn a_project_runs_from_anywhere_inside_it() {
  for target in targets() {
    let dir = project(target, "print(\"from the project\")\n");
    for (from, args) in [
      ("", vec!["run"]),
      ("src", vec!["run"]),
      ("", vec!["run", "."]),
      ("", vec!["run", "src/main.ds"]),
      ("src", vec!["run", "main.ds"]),
    ] {
      let out = run(&dir.path().join(from), &args);
      assert_eq!(
        text(&out.stdout),
        "from the project\n",
        "{:?} in {:?}: {}",
        args,
        from,
        text(&out.stderr)
      );
    }
    assert!(dir.path().join("output/run-dev").is_dir());
    assert!(!dir.path().join("output/js").exists());
  }
}

#[test]
fn the_exit_status_is_the_programs() {
  for target in targets() {
    let dir = project(
      target,
      "let xs = [1, 2, 3]\nf at(i: number) = xs[i]\nprint(at(5))\n",
    );
    let out = run(dir.path(), &["run"]);
    assert_eq!(out.status.code(), Some(1));
  }
}

/// What follows `--` is the program's. A stand-in for `node` says what it was given.
#[cfg(unix)]
#[test]
fn arguments_after_two_dashes_are_the_programs() {
  use std::os::unix::fs::PermissionsExt;
  let dir = project("js", "print(1)\n");
  let node = dir.path().join("node");
  std::fs::write(
    &node,
    "#!/bin/sh\nshift\nfor a in \"$@\"; do echo \"<$a>\"; done\n",
  )
  .unwrap();
  std::fs::set_permissions(&node, std::fs::Permissions::from_mode(0o755)).unwrap();
  for (args, given) in [
    (vec!["run"], ""),
    (vec!["run", "--"], ""),
    (
      vec!["run", "--", "a b", "", "--target"],
      "<a b>\n<>\n<--target>\n",
    ),
    (vec!["run", ".", "--target", "js", "--", "a"], "<a>\n"),
  ] {
    let out = ds(dir.path(), &args)
      .env("PATH", dir.path())
      .output()
      .unwrap();
    assert_eq!(
      text(&out.stdout),
      given,
      "{:?}: {}",
      args,
      text(&out.stderr)
    );
  }
  let out = run(dir.path(), &["run", ".", "a"]);
  assert!(!out.status.success(), "only after `--`");
}

#[test]
fn a_program_that_doesnt_compile_isnt_run() {
  for target in targets() {
    let dir = project(target, "print(\"first\")\nprint(1 - \"a\")\n");
    let out = run(dir.path(), &["run"]);
    assert_eq!(out.status.code(), Some(1));
    assert_eq!(text(&out.stdout), "");
    assert!(
      text(&out.stderr).contains("--> src/main.ds:2:7"),
      "{}",
      text(&out.stderr)
    );
  }
}

#[test]
fn warnings_go_to_stderr() {
  for target in targets() {
    let dir = project(
      target,
      "if 1 == \"a\" { print(\"never\") }\nprint(\"ran\")\n",
    );
    let out = run(dir.path(), &["run"]);
    assert_eq!(text(&out.stdout), "ran\n");
    assert!(
      text(&out.stderr).contains("warning["),
      "{}",
      text(&out.stderr)
    );
  }
}

#[test]
fn what_cant_be_run_says_why() {
  let dir = tempfile::tempdir().unwrap();
  let out = run(dir.path(), &["run", "missing.ds"]);
  assert_eq!(out.status.code(), Some(1));
  assert!(text(&out.stderr).contains("no missing.ds"));
  let out = run(dir.path(), &["run"]);
  assert!(
    text(&out.stderr).contains("or name a file"),
    "{}",
    text(&out.stderr)
  );
  // Without Node.
  std::fs::write(dir.path().join("a.ds"), "print(1)\n").unwrap();
  let out = ds(dir.path(), &["run", "a.ds", "--target", "js"])
    .env("PATH", dir.path())
    .output()
    .unwrap();
  assert_eq!(out.status.code(), Some(1));
  assert!(
    text(&out.stderr).contains("no `node` on the PATH"),
    "{}",
    text(&out.stderr)
  );
}

/// One that uses the page it's in has none here.
#[test]
fn a_page_is_said_to_be_needed() {
  let dir = tempfile::tempdir().unwrap();
  let write = |text: &str| std::fs::write(dir.path().join("page.ds"), text).unwrap();
  write("use browser::{ document }\nprint(document.title)\n");
  let out = run(dir.path(), &["run", "page.ds", "--target", "js"]);
  let error = text(&out.stderr);
  assert!(error.contains("page.ds uses the page it's in"), "{}", error);
  assert_eq!(out.status.code(), Some(1));
  // What Node has too runs.
  write("use browser::{ Event }\nprint(Event::new(\"go\").type)\n");
  if targets().contains(&"js") {
    let out = run(dir.path(), &["run", "page.ds", "--target", "js"]);
    assert_eq!(text(&out.stdout), "go\n", "{}", text(&out.stderr));
  }
}

#[cfg(feature = "llvm")]
#[test]
fn a_native_program_runs() {
  let dir = tempfile::tempdir().unwrap();
  std::fs::write(
    dir.path().join("a.ds"),
    "use os::{ env }\nprint(match env(\"DUCK\") { Option::Some(value) => value, Option::None => \"none\" })\n",
  )
  .unwrap();
  let out = ds(dir.path(), &["run", "a.ds"])
    .env("DUCK", "quack")
    .output()
    .unwrap();
  assert_eq!(text(&out.stdout), "quack\n", "{}", text(&out.stderr));
}

#[cfg(feature = "llvm")]
#[test]
fn a_native_program_gets_its_arguments_and_gives_its_status() {
  let dir = tempfile::tempdir().unwrap();
  std::fs::write(
    dir.path().join("a.ds"),
    "use os::{ args, exit }\nprint(args())\nexit(args().length())\n",
  )
  .unwrap();
  let out = run(dir.path(), &["run", "a.ds", "--", "a b", "--c"]);
  assert_eq!(
    text(&out.stdout),
    "[\"a b\", \"--c\"]\n",
    "{}",
    text(&out.stderr)
  );
  assert_eq!(out.status.code(), Some(2));
}

/// The IR `ds run` built in `dir`'s project for `purpose` (`run-dev`, `run-release`).
#[cfg(feature = "llvm")]
fn built_ir(dir: &Path, purpose: &str) -> String {
  let builds = dir.join("output").join(purpose);
  let build = std::fs::read_dir(&builds).unwrap().next().unwrap().unwrap();
  std::fs::read_to_string(build.path().join("index.ll")).unwrap()
}

#[cfg(feature = "llvm")]
#[test]
fn a_native_program_runs_unoptimized_unless_released() {
  let main = "f twice(n) = n * 2\nprint(for x in [1, 2, 3] |0| |acc, i| acc + twice(x))\n";
  let dir = project("llvm", main);
  for args in [vec!["run"], vec!["run", "--release"], vec!["run"]] {
    let out = run(dir.path(), &args);
    assert_eq!(text(&out.stdout), "12\n", "{}", text(&out.stderr));
  }
  // Each profile has a build of its own, and the dev one isn't optimized.
  let dev = built_ir(dir.path(), "run-dev");
  let release = built_ir(dir.path(), "run-release");
  assert_ne!(dev, release);
  assert!(dev.len() > release.len());

  // The manifest can have dev optimize fully, which builds as release does.
  let manifest = dir.path().join("duckstruct.toml");
  let toml = std::fs::read_to_string(&manifest).unwrap();
  std::fs::write(
    &manifest,
    format!("{toml}\n[profile.dev]\noptimize = \"full\"\n"),
  )
  .unwrap();
  let out = run(dir.path(), &["run"]);
  assert_eq!(text(&out.stdout), "12\n", "{}", text(&out.stderr));
  assert_eq!(built_ir(dir.path(), "run-dev"), release);

  // And a level it doesn't know fails the build.
  std::fs::write(
    &manifest,
    format!("{toml}\n[profile.dev]\noptimize = \"O2\"\n"),
  )
  .unwrap();
  let out = run(dir.path(), &["run"]);
  assert!(!out.status.success());
  assert!(
    text(&out.stderr).contains("expected 'none' or 'full'"),
    "{}",
    text(&out.stderr)
  );
}

/// LLVM leaves loops over an array of its one-bit numbers as they are, so booleans are bytes there.
#[cfg(feature = "llvm")]
#[test]
fn loops_over_booleans_are_done_several_at_a_time() {
  let main = r#"struct Input { n: i32 }
let input = Input::decode("{\"n\": 1000}")?
f none(n: i32): [boolean] = for _ in 0..n { false }
f count(xs: [boolean]): i32 = for x in xs |0i32| |sum| if x { sum + 1i32 } else { sum }
print(count(none(input.n)))
"#;
  let dir = project("llvm", main);
  let out = run(dir.path(), &["run", "--release"]);
  assert_eq!(text(&out.stdout), "0\n", "{}", text(&out.stderr));
  let ir = built_ir(dir.path(), "run-release");
  assert!(ir.contains("call void @llvm.memset"), "{}", ir);
  assert!(ir.contains("x i8>"), "{}", ir);
}

/// A function that's small but for its failures is put where it's called, and the numbers of their
/// messages are worked out only there.
#[cfg(feature = "llvm")]
#[test]
fn swapping_in_a_loop_calls_nothing() {
  let main = r#"struct Input { n: i32 }
let input = Input::decode("{\"n\": 5}")?
f reversed(xs: [i32]): [i32] = for i in 0..xs.length() / 2 |xs| |xs| xs.swap(i, xs.length() - 1 - i)
f mixed(xs: [i32]): [i32] = for i in 1..xs.length() |xs| |xs| xs.swap(i, i * 7 % (i + 1))
print(mixed(reversed(for i in 0..input.n { i })))
"#;
  let dir = project("llvm", main);
  let out = run(dir.path(), &["run", "--release"]);
  assert_eq!(
    text(&out.stdout),
    "[4, 1, 2, 0, 3]\n",
    "{}",
    text(&out.stderr)
  );
  let ir = built_ir(dir.path(), "run-release");
  let is_call = |line: &&str| line.contains("call ") && line.contains("swap_impl");
  assert_eq!(ir.lines().find(is_call), None);
}

#[cfg(feature = "llvm")]
#[test]
fn a_dev_compile_goes_beside_the_release_one() {
  let dir = project("llvm", "print(\"hi\")\n");
  for args in [vec!["compile", "."], vec!["compile", "--dev", "."]] {
    let out = run(dir.path(), &args);
    assert!(out.status.success(), "{}", text(&out.stderr));
  }
  let release = std::fs::read_to_string(dir.path().join("output/llvm/index.ll")).unwrap();
  let dev = std::fs::read_to_string(dir.path().join("output/llvm-dev/index.ll")).unwrap();
  assert_ne!(dev, release);
}

#[cfg(feature = "llvm")]
#[test]
fn an_incremental_build_goes_beside_the_release_one() {
  let dir = project("llvm", "print(\"hi\")\n");
  let out = run(dir.path(), &["compile", "--incremental", "."]);
  assert!(out.status.success(), "{}", text(&out.stderr));
  assert!(dir.path().join("output/llvm-incremental").is_dir());
  assert!(!dir.path().join("output/llvm").exists());
  let out = run(dir.path(), &["run", "--release", "--incremental"]);
  assert_eq!(text(&out.stdout), "hi\n", "{}", text(&out.stderr));
  assert!(dir.path().join("output/run-release-incremental").is_dir());

  // It's for what's optimized, and has no debug info.
  for args in [
    vec!["run", "--incremental"],
    vec!["compile", "--incremental", "--dev", "."],
    vec!["compile", "--incremental", "--debug", "."],
  ] {
    let out = run(dir.path(), &args);
    assert!(!out.status.success(), "{:?}", args);
    assert!(text(&out.stderr).contains("--incremental"), "{:?}", args);
  }
}

/// `ds compile --target` builds a project for the other backend than its own, beside what's there.
#[test]
fn a_project_compiles_for_either_target() {
  let dir = project("llvm", "print(\"hello\")\n");
  let out = run(dir.path(), &["compile", "--target", "js"]);
  assert!(out.status.success(), "{}", text(&out.stderr));
  assert!(dir.path().join("output/js/index.js").exists());
  assert!(!dir.path().join("output/llvm").exists());
  if cfg!(feature = "llvm") {
    let dir = project("js", "print(\"hello\")\n");
    let out = run(dir.path(), &["compile", "--target", "llvm"]);
    assert!(out.status.success(), "{}", text(&out.stderr));
    assert!(dir.path().join("output/llvm/index.ll").exists());
    assert!(!dir.path().join("output/js").exists());
  }
}

/// What the backend can't build says where it is, in the program's own code.
#[cfg(feature = "llvm")]
#[test]
fn what_cannot_be_built_says_where_it_is() {
  let main = "let by = (for n in [1, 2] { n * 2 })[1]\nlet step = f(x: number): number = x\n\
              let all = for n in [1, by] |step| |g, n| f(x: number): number = g(x) + n\nprint(all(1))\n";
  let dir = project("llvm", main);
  let out = run(dir.path(), &["run"]);
  let error = text(&out.stderr);
  assert!(
    error.contains("isn't supported yet") && error.contains("(at src/main.ds:3:11)"),
    "{}",
    error
  );
}
