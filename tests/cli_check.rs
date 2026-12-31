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

/// A file is in the same project whichever way its path is written: from the project's folder, or from
/// one in it.
#[test]
fn a_path_from_the_working_directory_finds_the_project() {
  let dir = tempfile::tempdir().unwrap();
  let files = [
    (
      "shapes/duckstruct.toml",
      "name = \"shapes\"\nentrypoint = \"src/lib.ds\"\n",
    ),
    ("shapes/src/lib.ds", "pub f square(x: number) = x * x\n"),
    (
      "app/duckstruct.toml",
      "entrypoint = \"src/main.ds\"\n[dependencies]\nshapes = { path = \"../shapes\" }\n",
    ),
    (
      "app/src/main.ds",
      "use shapes::{ square }\nprint(square(2))\n",
    ),
  ];
  for (path, source) in files {
    let path = dir.path().join(path);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, source).unwrap();
  }
  for (from, path) in [
    ("app", "src/main.ds"),
    ("app", "./src/main.ds"),
    ("app/src", "main.ds"),
    ("app/src", "./main.ds"),
    ("", "app/src/main.ds"),
  ] {
    let out = Command::new(env!("CARGO_BIN_EXE_ds"))
      .args(["check", "--json", path])
      .current_dir(dir.path().join(from))
      .output()
      .unwrap();
    let out = String::from_utf8_lossy(&out.stdout).into_owned();
    assert_eq!(out.trim(), "[]", "{path} from {from}");
  }
}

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

#[test]
fn json_encode_of_what_json_cant_hold_is_an_error_at_the_call() {
  for (value, what, at) in [
    ("{ on: f(x) = x }", "a function", "`.on`"),
    ("[{ data: b\"x\" }]", "bytes", "`[].data`"),
    // (Not what the opaque type is made of.)
    ("{ n: BigInt::of(5) }", "a `BigInt`", "`.n`"),
    ("[1: \"a\"]", "a map whose keys aren't strings", ""),
  ] {
    let uses = match value.contains("BigInt") {
      true => "use big::{ BigInt }\nuse json::{ encode }",
      false => "use json::{ encode }",
    };
    let main = format!("{}\nprint(encode({}))\n", uses, value);
    let d = check(&[], &main);
    assert_eq!(d.len(), 1, "{}: {:?}", value, d);
    assert_eq!(d[0]["code"], "type::not_json", "{}", value);
    let line = uses.lines().count();
    assert_eq!(d[0]["range"]["start"]["line"], line, "{}", value);
    // The note says where in the value, from the `json` module's call it's written by.
    let message = d[0]["message"].as_str().unwrap_or_default();
    assert!(message.contains(what), "{}: {}", value, message);
    assert!(message.contains(at), "{}: {}", value, message);
  }
}

#[test]
fn json_encode_of_what_json_can_hold_has_no_diagnostics() {
  let d = check(
    &[],
    "use json::{ encode, to_json }\nstruct P { x: number }\nprint(encode({ p: P { x: 1 }, xs: [\"a\"], m: [\"k\": Option::Some(1)] }))\nprint(to_json(1))\n",
  );
  assert!(d.is_empty(), "{:?}", d);
}

/// What the `tensor` module is written with has names that nobody would know.
#[test]
fn tensors_that_cant_be_multiplied_are_said_to_be_for_matmul() {
  let of = |numbers: &str, other: &str| {
    let d = check(
      &[],
      &format!(
        "use tensor::{{ Tensor }}\nlet t = Tensor::new({numbers}, [2, 2])\nprint(t.matmul({other}).numbers())\n"
      ),
    );
    assert_eq!(d.len(), 1, "{:?}", d);
    assert_eq!(d[0]["range"]["start"]["line"], 2);
    d[0].to_string()
  };
  let ints = of("[1, 2, 3, 4]", "t");
  assert!(ints.contains("`[i32]` has no method `matmul`"), "{}", ints);
  let two = of("[1.0, 2.0, 3.0, 4.0]", "t.map(f(x) = x as f32)");
  let expected = "`ys` doesn't fit `matmul`'s second parameter";
  assert!(two.contains(expected), "{}", two);
}
