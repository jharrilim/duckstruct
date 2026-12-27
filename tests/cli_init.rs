//! `ds init`: a new project in a fresh folder, and never at the cost of files already there.

use std::path::Path;
use std::process::{Command, Output};

const MANIFEST: &str = "entrypoint = \"src/main.ds\"\n";

fn init(dir: &Path) -> Output {
  Command::new(env!("CARGO_BIN_EXE_ds"))
    .arg("init")
    .arg(dir)
    .env("NO_COLOR", "1")
    .output()
    .unwrap()
}

fn text(bytes: &[u8]) -> String {
  String::from_utf8_lossy(bytes).into_owned()
}

fn read(dir: &Path, path: &str) -> String {
  std::fs::read_to_string(dir.join(path)).unwrap()
}

/// `files` written under `dir`, making folders as needed.
fn write(dir: &Path, files: &[(&str, &str)]) {
  for (path, content) in files {
    let path = dir.join(path);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, content).unwrap();
  }
}

#[test]
fn a_fresh_folder_gets_a_project() {
  let tmp = tempfile::tempdir().unwrap();
  let dir = tmp.path().join("new/app");
  let out = init(&dir);
  assert!(out.status.success(), "{}", text(&out.stderr));
  assert!(text(&out.stdout).contains("Initialized Duckstruct project"));
  assert_eq!(read(&dir, "duckstruct.toml"), MANIFEST);
  assert_eq!(read(&dir, "src/main.ds"), "");
  assert_eq!(read(&dir, ".gitignore"), "output/\n");
}

#[test]
fn an_existing_project_is_an_error_and_unchanged() {
  let tmp = tempfile::tempdir().unwrap();
  let dir = tmp.path();
  let manifest = "entrypoint = \"src/app.ds\"\n";
  write(
    dir,
    &[
      ("duckstruct.toml", manifest),
      ("src/app.ds", "print(\"mine\")\n"),
    ],
  );
  let out = init(dir);
  assert!(!out.status.success(), "it worked: {}", text(&out.stdout));
  let err = text(&out.stderr);
  assert!(err.contains("duckstruct.toml already exists"), "{}", err);
  assert_eq!(text(&out.stdout), "");
  assert_eq!(read(dir, "duckstruct.toml"), manifest);
  assert_eq!(read(dir, "src/app.ds"), "print(\"mine\")\n");
  // Nor is anything added.
  assert!(!dir.join("src/main.ds").exists());
  assert!(!dir.join(".gitignore").exists());
}

#[test]
fn existing_files_without_a_manifest_are_kept() {
  let tmp = tempfile::tempdir().unwrap();
  let dir = tmp.path();
  write(
    dir,
    &[
      ("src/main.ds", "print(\"mine\")\n"),
      (".gitignore", "secrets/\n"),
    ],
  );
  let out = init(dir);
  assert!(out.status.success(), "{}", text(&out.stderr));
  assert_eq!(read(dir, "src/main.ds"), "print(\"mine\")\n");
  assert_eq!(read(dir, ".gitignore"), "secrets/\n");
  assert_eq!(read(dir, "duckstruct.toml"), MANIFEST);
}
