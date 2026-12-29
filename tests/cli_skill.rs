//! `ds skill`: the agent skill, written where asked and never over another without `--force`.

use std::path::Path;
use std::process::{Command, Output};

const PATH: &str = ".claude/skills/duckstruct/SKILL.md";

fn ds(dir: &Path, args: &[&str]) -> Output {
  Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(args)
    .current_dir(dir)
    .env("HOME", dir.join("home"))
    .output()
    .unwrap()
}

fn read(path: &Path) -> String {
  std::fs::read_to_string(path).unwrap()
}

fn shown(dir: &Path) -> String {
  let out = ds(dir, &["skill", "show"]);
  assert!(out.status.success());
  String::from_utf8(out.stdout).unwrap()
}

#[test]
fn it_installs_what_it_shows() {
  let tmp = tempfile::tempdir().unwrap();
  let dir = tmp.path();
  let skill = shown(dir);
  assert!(skill.starts_with("---\nname: duckstruct\n"), "{}", skill);
  assert!(ds(dir, &["skill", "install"]).status.success());
  assert_eq!(read(&dir.join(PATH)), skill);
  // Again changes nothing.
  assert!(ds(dir, &["skill", "install"]).status.success());
  assert!(ds(dir, &["skill", "install", "--dir", "other"])
    .status
    .success());
  assert_eq!(read(&dir.join("other/duckstruct/SKILL.md")), skill);
}

#[cfg(unix)]
#[test]
fn for_the_user_it_goes_in_the_home_folder() {
  let tmp = tempfile::tempdir().unwrap();
  let dir = tmp.path();
  assert!(ds(dir, &["skill", "install", "--user"]).status.success());
  assert_eq!(read(&dir.join("home").join(PATH)), shown(dir));
  assert!(!dir.join(".claude").exists());
}

#[test]
fn a_changed_skill_is_kept_unless_forced() {
  let tmp = tempfile::tempdir().unwrap();
  let dir = tmp.path();
  let path = dir.join(PATH);
  std::fs::create_dir_all(path.parent().unwrap()).unwrap();
  std::fs::write(&path, "mine").unwrap();
  let out = ds(dir, &["skill", "install"]);
  assert!(!out.status.success());
  assert!(String::from_utf8_lossy(&out.stderr).contains("--force"));
  assert_eq!(read(&path), "mine");
  assert!(ds(dir, &["skill", "install", "--force"]).status.success());
  assert_eq!(read(&path), shown(dir));
}
