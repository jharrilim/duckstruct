//! `ds check --json`, what the editor extension runs on the open file: the file is checked
//! linked with the modules it uses, so their mistakes show at its calls.

use std::path::Path;
use std::process::Command;

/// `ds check --json` on `main.ds` in a project of `files` (path, source), read from stdin
/// as the editor sends it: the diagnostics.
fn check(files: &[(&str, &str)], main: &str) -> Vec<serde_json::Value> {
  let dir = tempfile::tempdir().unwrap();
  let root = dir.path();
  std::fs::write(root.join("duckstruct.toml"), "entrypoint = \"main.ds\"\n").unwrap();
  for (path, source) in files {
    let path = root.join(path);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, source).unwrap();
  }
  let main_path = root.join("main.ds");
  std::fs::write(&main_path, main).unwrap();
  let out = run_check(&main_path, main);
  serde_json::from_str(&out).unwrap_or_else(|e| panic!("{}: {}", e, out))
}

fn run_check(path: &Path, source: &str) -> String {
  use std::io::Write;
  let mut child = Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(["check", "--json"])
    .env(
      "DUCKSTRUCT_LSP_DOCUMENT_URI",
      format!("file://{}", path.display()),
    )
    .stdin(std::process::Stdio::piped())
    .stdout(std::process::Stdio::piped())
    .spawn()
    .unwrap();
  child
    .stdin
    .take()
    .unwrap()
    .write_all(source.as_bytes())
    .unwrap();
  let out = child.wait_with_output().unwrap();
  String::from_utf8(out.stdout).unwrap()
}

const SHAPES: &str =
  "f square(x) = x * x\npub f ring(outer, inner) = square(outer) - square(inner)\n";

#[test]
fn a_correct_call_into_a_module_has_no_diagnostics() {
  let d = check(
    &[("shapes.ds", SHAPES)],
    "use shapes::{ ring }\nprint(ring(3, 2))\n",
  );
  assert!(d.is_empty(), "{:?}", d);
}

#[test]
fn a_mistake_in_a_modules_code_shows_at_the_call_and_in_the_module() {
  let d = check(
    &[("shapes.ds", SHAPES)],
    "use shapes::{ ring }\nprint(ring(\"a\", 2))\n",
  );
  assert_eq!(d.len(), 1, "{:?}", d);
  assert_eq!(d[0]["code"], "type::operand");
  assert_eq!(d[0]["range"]["start"]["line"], 1);
  let related = d[0]["related_information"].as_array().expect("related");
  assert!(
    related.iter().any(|r| r["location"]["uri"]
      .as_str()
      .is_some_and(|u| u.ends_with("/shapes.ds"))),
    "{:?}",
    related
  );
}

#[test]
fn a_module_that_cant_be_loaded_is_an_error_on_its_use() {
  let d = check(&[], "print(1)\nuse missing::{ x }\nprint(x)\n");
  assert_eq!(d.len(), 1, "{:?}", d);
  assert_eq!(d[0]["code"], "module::load");
  assert_eq!(d[0]["range"]["start"]["line"], 1);
  let message = d[0]["message"].as_str().unwrap();
  assert!(!message.contains('\u{1b}'), "no color codes: {:?}", message);
}
