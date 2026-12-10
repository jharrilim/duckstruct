//! A compile that succeeds still shows its warnings (on stderr, with a summary line).

use std::process::Command;

#[test]
fn a_successful_compile_shows_its_warnings() {
  let dir = tempfile::tempdir().unwrap();
  let file = dir.path().join("main.ds");
  std::fs::write(&file, "print(1 == \"a\")\n").unwrap();
  let out = Command::new(env!("CARGO_BIN_EXE_ds"))
    .arg("compile")
    .arg(&file)
    .env("NO_COLOR", "1")
    .output()
    .unwrap();
  let stderr = String::from_utf8_lossy(&out.stderr);
  assert!(out.status.success(), "{}", stderr);
  assert!(
    dir.path().join("main.js").exists(),
    "the program was compiled"
  );
  assert!(
    stderr.contains("warning[type::never_equal]: this comparison is always false"),
    "{}",
    stderr
  );
  assert!(stderr.contains("generated 1 warning"), "{}", stderr);
}
