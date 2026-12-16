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
    assert!(dir.path().join("output/run").is_dir());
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

#[cfg(feature = "llvm")]
#[test]
fn a_native_program_runs() {
  let dir = tempfile::tempdir().unwrap();
  std::fs::write(
    dir.path().join("a.ds"),
    "use os::{ env }\nprint(match env(\"DUCK\") { Option::Some { value } => value, Option::None => \"none\" })\n",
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
