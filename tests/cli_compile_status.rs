//! `ds compile` reports its outcome in the exit status: a failed compile exits non-zero,
//! writes nothing and prints no `<input> => <output>` line.

use std::path::Path;
use std::process::{Command, Output};

fn compile(file: &Path) -> Output {
  Command::new(env!("CARGO_BIN_EXE_ds"))
    .arg("compile")
    .arg(file)
    .env("NO_COLOR", "1")
    .output()
    .unwrap()
}

fn assert_fails(source: &str, expected_error: &str) {
  let dir = tempfile::tempdir().unwrap();
  let file = dir.path().join("main.ds");
  std::fs::write(&file, source).unwrap();
  let out = compile(&file);
  let stdout = String::from_utf8_lossy(&out.stdout);
  let stderr = String::from_utf8_lossy(&out.stderr);
  assert!(
    !out.status.success(),
    "stdout: {}\nstderr: {}",
    stdout,
    stderr
  );
  assert!(!stdout.contains("=>"), "{}", stdout);
  assert!(!dir.path().join("main.js").exists(), "no output is written");
  assert!(stderr.contains(expected_error), "{}", stderr);
}

#[test]
fn a_type_error_fails_the_compile() {
  assert_fails("let x = 1 - \"a\"\n", "error[type::operand]");
}

#[test]
fn a_parse_error_fails_the_compile() {
  assert_fails("let = \n", "error[parse::expected]");
}

#[test]
fn a_missing_file_fails_the_compile() {
  let dir = tempfile::tempdir().unwrap();
  let out = compile(&dir.path().join("missing.ds"));
  assert!(!out.status.success());
  assert!(!String::from_utf8_lossy(&out.stdout).contains("=>"));
}

#[test]
fn a_successful_compile_prints_where_it_wrote() {
  let dir = tempfile::tempdir().unwrap();
  let file = dir.path().join("main.ds");
  std::fs::write(&file, "print(1 + 2)\n").unwrap();
  let out = compile(&file);
  let stdout = String::from_utf8_lossy(&out.stdout);
  assert!(
    out.status.success(),
    "{}",
    String::from_utf8_lossy(&out.stderr)
  );
  let output = dir.path().join("main.js");
  assert!(output.exists());
  assert!(
    stdout.contains(&format!("{} => {}", file.display(), output.display())),
    "{}",
    stdout
  );
}
