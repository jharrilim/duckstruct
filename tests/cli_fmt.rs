//! `ds fmt`: which files it formats, with which settings, and what it says and returns.

use std::io::Write;
use std::path::Path;
use std::process::{Command, Output, Stdio};

const MESSY: &str = "let  a=1;\nf g() = { a }\n";
const TIDY: &str = "let a = 1\nf g() { a }\n";
const MANIFEST: &str = "entrypoint = \"src/main.ds\"\n";

/// A directory with these files in it.
fn project(files: &[(&str, &str)]) -> tempfile::TempDir {
  let dir = tempfile::tempdir().unwrap();
  for (name, text) in files {
    let path = dir.path().join(name);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, text).unwrap();
  }
  dir
}

fn fmt(dir: &Path, args: &[&str]) -> Output {
  command(dir, args).output().unwrap()
}

fn fmt_stdin(dir: &Path, args: &[&str], source: &str) -> Output {
  let mut child = command(dir, args)
    .stdin(Stdio::piped())
    .stdout(Stdio::piped())
    .stderr(Stdio::piped())
    .spawn()
    .unwrap();
  // It may end without reading this, when the arguments are wrong.
  let _ = child.stdin.take().unwrap().write_all(source.as_bytes());
  child.wait_with_output().unwrap()
}

fn command(dir: &Path, args: &[&str]) -> Command {
  let mut command = Command::new(env!("CARGO_BIN_EXE_ds"));
  command
    .arg("fmt")
    .args(args)
    .current_dir(dir)
    .env("NO_COLOR", "1");
  command
}

fn read(dir: &tempfile::TempDir, name: &str) -> String {
  std::fs::read_to_string(dir.path().join(name)).unwrap()
}

fn stdout(out: &Output) -> String {
  String::from_utf8_lossy(&out.stdout).into_owned()
}

fn stderr(out: &Output) -> String {
  String::from_utf8_lossy(&out.stderr).into_owned()
}

#[test]
fn formats_the_files_it_is_given() {
  let dir = project(&[("a.ds", MESSY), ("b.ds", MESSY)]);
  let out = fmt(dir.path(), &["a.ds", "./a.ds"]);
  assert!(out.status.success(), "{}", stderr(&out));
  assert_eq!(stdout(&out), "a.ds\n");
  assert_eq!(stderr(&out), "formatted 1 file\n");
  assert_eq!(read(&dir, "a.ds"), TIDY);
  assert_eq!(read(&dir, "b.ds"), MESSY);

  let again = fmt(dir.path(), &["a.ds"]);
  assert!(again.status.success());
  assert_eq!((stdout(&again), stderr(&again)), Default::default());
}

#[test]
fn formats_the_whole_project_from_anywhere_in_it() {
  let dir = project(&[
    ("duckstruct.toml", MANIFEST),
    ("src/main.ds", MESSY),
    ("lib/deep/util.ds", MESSY),
    ("lib/notes.txt", MESSY),
    (".hidden/a.ds", MESSY),
    ("node_modules/a.ds", MESSY),
  ]);
  let out = fmt(&dir.path().join("src"), &[]);
  assert!(out.status.success(), "{}", stderr(&out));
  assert_eq!(read(&dir, "src/main.ds"), TIDY);
  assert_eq!(read(&dir, "lib/deep/util.ds"), TIDY);
  for skipped in ["lib/notes.txt", ".hidden/a.ds", "node_modules/a.ds"] {
    assert_eq!(read(&dir, skipped), MESSY, "{skipped}");
  }
}

#[test]
fn check_lists_files_and_changes_none() {
  let dir = project(&[("a.ds", TIDY), ("b.ds", MESSY), ("c/d.ds", MESSY)]);
  let out = fmt(dir.path(), &["--check"]);
  assert!(!out.status.success());
  assert_eq!(
    stdout(&out).lines().map(Path::new).collect::<Vec<_>>(),
    [Path::new("b.ds"), Path::new("c/d.ds")]
  );
  assert_eq!(stderr(&out), "2 files to format: run `ds fmt`\n");
  assert_eq!(read(&dir, "b.ds"), MESSY);

  assert!(fmt(dir.path(), &["--check", "a.ds"]).status.success());
}

#[test]
fn a_syntax_error_leaves_its_file_and_formats_the_rest() {
  let broken = "let  a = \n";
  let dir = project(&[("a.ds", broken), ("b.ds", MESSY)]);
  let out = fmt(dir.path(), &["."]);
  assert!(!out.status.success());
  assert!(
    stderr(&out).contains("error[parse::expected]"),
    "{}",
    stderr(&out)
  );
  assert!(stderr(&out).contains("a.ds:1"), "{}", stderr(&out));
  assert_eq!(read(&dir, "a.ds"), broken);
  assert_eq!(read(&dir, "b.ds"), TIDY);
}

#[test]
fn each_file_uses_the_nearest_projects_settings() {
  let wants_semicolons = format!("{MANIFEST}[fmt]\nsemicolons = true\nwidth = 30\n");
  let source = "let names = [\"Daisy\", \"Donald\"]\n";
  let dir = project(&[
    ("one/duckstruct.toml", &wants_semicolons),
    ("one/src/a.ds", source),
    ("two/duckstruct.toml", MANIFEST),
    ("two/a.ds", source),
    ("a.ds", source),
  ]);
  let out = fmt(dir.path(), &["."]);
  assert!(out.status.success(), "{}", stderr(&out));
  assert_eq!(
    read(&dir, "one/src/a.ds"),
    "let names = [\n  \"Daisy\",\n  \"Donald\",\n];\n"
  );
  assert_eq!(read(&dir, "two/a.ds"), source);
  assert_eq!(read(&dir, "a.ds"), source);
}

#[test]
fn a_mistake_in_the_settings_is_reported_once() {
  let typo = format!("{MANIFEST}[fmt]\nsemicolon = true\n");
  let dir = project(&[
    ("duckstruct.toml", &typo),
    ("src/main.ds", MESSY),
    ("src/b.ds", MESSY),
  ]);
  let out = fmt(dir.path(), &[]);
  assert!(!out.status.success());
  let message = stderr(&out);
  assert_eq!(message.matches("unknown field").count(), 1, "{message}");
  assert!(message.contains("duckstruct.toml"), "{}", message);
  assert_eq!(read(&dir, "src/main.ds"), MESSY);

  // It's no mistake in the program.
  let compiled = Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(["compile", "."])
    .current_dir(dir.path())
    .output()
    .unwrap();
  assert!(compiled.status.success(), "{}", stderr(&compiled));
}

#[test]
fn stdin_is_formatted_to_stdout() {
  let dir = project(&[]);
  let out = fmt_stdin(dir.path(), &["-"], MESSY);
  assert!(out.status.success(), "{}", stderr(&out));
  assert_eq!(stdout(&out), TIDY);

  let broken = fmt_stdin(dir.path(), &["-"], "let a = ");
  assert!(!broken.status.success());
  assert_eq!(stdout(&broken), "");
  assert!(stderr(&broken).contains("<stdin>"), "{}", stderr(&broken));

  let check = |source| fmt_stdin(dir.path(), &["-", "--check"], source);
  assert!(check(TIDY).status.success());
  assert!(!check(MESSY).status.success());
  assert_eq!(stdout(&check(MESSY)), "");
}

#[test]
fn stdin_uses_the_settings_for_its_path() {
  let wants_semicolons = format!("{MANIFEST}[fmt]\nsemicolons = true\n");
  let dir = project(&[("one/duckstruct.toml", &wants_semicolons)]);
  // The file needn't exist yet, or its directory.
  let args = ["-", "--stdin-path", "one/src/new.ds"];
  let out = fmt_stdin(dir.path(), &args, "let a = 1");
  assert_eq!(stdout(&out), "let a = 1;\n", "{}", stderr(&out));
}

#[test]
fn wrong_arguments_are_errors() {
  let dir = project(&[("a.ds", MESSY)]);
  for args in [
    &["missing.ds"][..],
    &["-", "a.ds"],
    &["a.ds", "--stdin-path", "a.ds"],
  ] {
    let out = fmt_stdin(dir.path(), args, "");
    assert!(!out.status.success(), "{:?}", args);
    assert!(stderr(&out).starts_with("error: "), "{}", stderr(&out));
  }
  assert_eq!(read(&dir, "a.ds"), MESSY);
}
