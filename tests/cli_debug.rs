//! Debug info (docs/design/debug-info.md): a profile's `debug = "lines"` gives a native
//! program DWARF line tables that debuggers follow into its own files, its modules and the
//! standard library's sources, written beside the build; `"full"`, and `--debug`, its
//! variables and their types too. Without it, a build has none.
#![cfg(feature = "llvm")]

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

fn ds(dir: &Path, args: &[&str]) -> Output {
  Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(args)
    .current_dir(dir)
    .env("NO_COLOR", "1")
    .env("DUCKSTRUCT_CACHE", dir.join("cache"))
    .output()
    .unwrap()
}

fn text(bytes: &[u8]) -> String {
  String::from_utf8_lossy(bytes).into_owned()
}

const MAIN_DS: &str = r#"use json
use shapes
use time::{ sleep }

struct Input { w: number, h: number, label: string }

f twice(n) {
  let add = f(x) = x + n
  add(n)
}

f later(n) {
  let before = n + 1
  sleep(1).await
  before * 3
}

let input = match Input::decode("{\"w\": 3, \"h\": 4, \"label\": \"box\"}") {
  Result::Ok { value } => value,
  Result::Err { error } => Input { w: 0, h: 0, label: "" },
}
let sides = [input.w, input.h, input.w]
let unread = [input.w, input.h]
let size = unread.length()
let a = shapes::area(input.w, input.h)
print("area " + a + " " + input.label + " " + sides[1])
print("twice " + twice(input.w))
print("later " + later(input.h).await)
"#;

const SHAPES_DS: &str = "pub f area(w, h) {\n  let a = w * h\n  a + 0\n}\n";

/// A project of two files that uses `json` and `time`, with a closure and an async
/// function, and the `[profile.dev]` section `dev`.
fn project(dir: &Path, dev: &str) -> PathBuf {
  let root = dir.join("shapes");
  std::fs::create_dir_all(root.join("src")).unwrap();
  std::fs::write(
    root.join("duckstruct.toml"),
    format!(
      "name = \"shapes\"\nentrypoint = \"src/main.ds\"\n\n[target]\nbackend = \"llvm\"\nlink = true\n{dev}"
    ),
  )
  .unwrap();
  std::fs::write(root.join("src/main.ds"), MAIN_DS).unwrap();
  std::fs::write(root.join("src/shapes.ds"), SHAPES_DS).unwrap();
  root
}

/// Builds the project in `root` with `args`, and gives its folder of output (`llvm-dev`).
fn built(root: &Path, args: &[&str]) -> PathBuf {
  let out = ds(root, &[&["build", "--dev"], args, &["."]].concat());
  assert!(out.status.success(), "{}", text(&out.stderr));
  let output = root.join("output").join("llvm-dev");
  let ran = Command::new(output.join("shapes")).output().unwrap();
  assert_eq!(text(&ran.stdout), "area 12 box 4\ntwice 6\nlater 15\n");
  output
}

/// The first of `names` that runs, if any does.
fn tool(names: &[&'static str]) -> Option<&'static str> {
  names.iter().copied().find(|name| {
    Command::new(name)
      .arg("--version")
      .output()
      .is_ok_and(|out| out.status.success())
  })
}

#[test]
fn a_debug_build_says_where_each_function_and_line_is() {
  let dir = tempfile::tempdir().unwrap();
  let root = project(dir.path(), "");
  let output = built(&root, &["--debug"]);
  let ir = std::fs::read_to_string(output.join("index.ll")).unwrap();
  // Functions go by their names in the source: a module's as it's written.
  for name in ["twice", "later", "shapes::area", "json::parse"] {
    assert!(
      ir.contains(&format!(
        "!DISubprogram(name: \"{name}\", linkageName: \"{name}\""
      )),
      "{}: {}",
      name,
      ir
    );
  }
  // Each file has its path: the program's own, and the standard library's written out.
  let sources = output.join("index-sources");
  for (file, directory) in [
    ("main.ds", root.join("src")),
    ("shapes.ds", root.join("src")),
    ("json.ds", sources.join("std")),
    ("prelude.ds", sources.clone()),
  ] {
    let directory = std::path::absolute(&directory).unwrap();
    let entry = format!(
      "!DIFile(filename: \"{file}\", directory: \"{}\")",
      directory.display()
    );
    assert!(ir.contains(&entry), "{}: {}", entry, ir);
  }
  let json = std::fs::read_to_string(sources.join("std/json.ds")).unwrap();
  assert!(json.contains("pub f parse("), "{}", json);
  // `area`'s body is on its lines 2 and 3.
  assert!(ir.contains("!DILocation(line: 2, column: "), "{}", ir);
  assert!(ir.contains("!DILocation(line: 3, column: "), "{}", ir);

  if let Some(dwarfdump) = tool(&["llvm-dwarfdump", "llvm-dwarfdump-22"]) {
    let verified = Command::new(dwarfdump)
      .arg("--verify")
      .arg(output.join("shapes"))
      .output()
      .unwrap();
    assert!(
      verified.status.success(),
      "{}{}",
      text(&verified.stdout),
      text(&verified.stderr)
    );
  }
}

#[test]
fn gdb_stops_at_a_line_and_follows_the_calls_to_it() {
  let Some(gdb) = tool(&["gdb"]) else {
    eprintln!("no gdb on the PATH: not run");
    return;
  };
  let dir = tempfile::tempdir().unwrap();
  let root = project(dir.path(), "");
  let output = built(&root, &["--debug"]);
  let out = Command::new(gdb)
    .args([
      "-batch",
      "-nx",
      "-ex",
      "break shapes.ds:3",
      "-ex",
      "run",
      "-ex",
      "bt",
    ])
    .arg(output.join("shapes"))
    .output()
    .unwrap();
  let said = text(&out.stdout);
  assert!(said.contains("shapes::area (w=3, h=4) at "), "{}", said);
  assert!(said.contains("shapes.ds:3"), "{}", said);
  assert!(said.contains("main.ds:25"), "{}", said);
}

/// What gdb says, given `commands`, to the program built in `output`: on stdout, then
/// stderr.
fn gdb_says(gdb: &str, output: &Path, commands: &[&str]) -> String {
  let mut args = vec!["-batch", "-nx"];
  for command in commands {
    args.extend(["-ex", command]);
  }
  let out = Command::new(gdb)
    .args(args)
    .arg(output.join("shapes"))
    .output()
    .unwrap();
  // (What it can't show, it says on stderr.)
  text(&out.stdout) + &text(&out.stderr)
}

#[test]
fn gdb_shows_variables_by_their_names() {
  let Some(gdb) = tool(&["gdb"]) else {
    eprintln!("no gdb on the PATH: not run");
    return;
  };
  let dir = tempfile::tempdir().unwrap();
  let root = project(dir.path(), "");
  let output = built(&root, &["--debug"]);
  // Parameters and locals, and at a function's first line, its parameters as given.
  let said = gdb_says(
    gdb,
    &output,
    &[
      "break shapes.ds:3",
      "break twice",
      "run",
      "info locals",
      "continue",
      "info args",
    ],
  );
  assert!(said.contains("shapes::area (w=3, h=4)"), "{}", said);
  assert!(said.contains("a = 12"), "{}", said);
  assert!(said.contains("n = 3"), "{}", said);
  // Top-level variables, a struct with a string in it, and an array's elements.
  let said = gdb_says(
    gdb,
    &output,
    &[
      "break main.ds:27",
      "run",
      "print input",
      "print input.label",
      "print sides.length",
      "print unread",
      "print *sides.data@sides.length",
    ],
  );
  assert!(said.contains("h = 4, label = 0x"), "{}", said);
  assert!(said.contains("\"box\", w = 3}"), "{}", said);
  assert!(said.contains("= 3\n"), "{}", said);
  assert!(said.contains("No symbol \"unread\""), "{}", said);
  assert!(said.contains("{3, 4, 3}"), "{}", said);
  // A variable of an async function, after it waited.
  let said = gdb_says(gdb, &output, &["break main.ds:15", "run", "info locals"]);
  assert!(said.contains("before = 5"), "{}", said);
}

#[test]
fn variables_are_described_with_their_types() {
  let dir = tempfile::tempdir().unwrap();
  let root = project(dir.path(), "");
  let output = built(&root, &["--debug"]);
  let ir = std::fs::read_to_string(output.join("index.ll")).unwrap();
  for described in [
    "!DILocalVariable(name: \"n\", arg: 1,",
    "!DILocalVariable(name: \"before\",",
    "!DIGlobalVariable(name: \"input\", linkageName: \"input\",",
    "!DIGlobalVariable(name: \"sides\",",
    "!DICompositeType(tag: DW_TAG_structure_type, name: \"Input\",",
    "!DICompositeType(tag: DW_TAG_structure_type, name: \"[number]\",",
    "!DIDerivedType(tag: DW_TAG_typedef, name: \"string\",",
    "!DIBasicType(name: \"number\", size: 64, encoding: DW_ATE_float",
  ] {
    assert!(ir.contains(described), "{}: {}", described, ir);
  }
  // A top-level variable whose every use was folded isn't in the program to show.
  assert!(!ir.contains("!DIGlobalVariable(name: \"unread\""), "{}", ir);
  // Names lowering makes up aren't the program's.
  assert!(!ir.contains("name: \"__ds_"), "{}", ir);
}

/// Checks that fail with the same message, or with one joined by a function of its own, are
/// each at their own line in a dev build.
#[test]
fn gdb_shows_the_line_of_the_check_that_failed() {
  let Some(gdb) = tool(&["gdb"]) else {
    eprintln!("no gdb on the PATH: not run");
    return;
  };
  for (n, line) in [(2147483647, 4), (2147483646, 5), (5, 6)] {
    let dir = tempfile::tempdir().unwrap();
    let root = project(dir.path(), "");
    let main = r#"struct Input { n: i32, xs: [i32] }

f check(n: i32, xs: [i32]): i32 {
  let a = n + 1
  let b = a + 1
  let c = xs[n]
  b + c
}

let input = Input::decode("{\"n\": N, \"xs\": [1, 2]}")?
print(check(input.n, input.xs))
"#;
    std::fs::write(root.join("src/main.ds"), main.replace('N', &n.to_string())).unwrap();
    let out = ds(&root, &["build", "--dev", "--debug", "."]);
    assert!(out.status.success(), "{}", text(&out.stderr));
    let out = Command::new(gdb)
      .args([
        "-batch",
        "-nx",
        "-ex",
        "break _exit",
        "-ex",
        "run",
        "-ex",
        "bt",
      ])
      .arg(root.join("output/llvm-dev/shapes"))
      .output()
      .unwrap();
    let said = text(&out.stdout);
    assert!(
      said.contains(&format!("main.ds:{line}\n")),
      "{}: {}",
      line,
      said
    );
  }
}

#[test]
fn a_profile_can_ask_for_debug_info() {
  let dir = tempfile::tempdir().unwrap();
  let root = project(dir.path(), "\n[profile.dev]\ndebug = \"lines\"\n");
  let output = built(&root, &[]);
  let ir = std::fs::read_to_string(output.join("index.ll")).unwrap();
  assert!(ir.contains("!DICompileUnit("), "{}", ir);
  // Lines only: no variables.
  assert!(!ir.contains("DILocalVariable"), "{}", ir);
  assert!(!ir.contains("DIGlobalVariable"), "{}", ir);
  let root = project(dir.path(), "\n[profile.dev]\ndebug = \"full\"\n");
  let output = built(&root, &[]);
  let ir = std::fs::read_to_string(output.join("index.ll")).unwrap();
  assert!(ir.contains("DILocalVariable"), "{}", ir);
}

#[test]
fn a_build_without_debug_info_has_none() {
  let dir = tempfile::tempdir().unwrap();
  let root = project(dir.path(), "\n[profile.dev]\ndebug = \"none\"\n");
  let output = built(&root, &[]);
  let ir = std::fs::read_to_string(output.join("index.ll")).unwrap();
  assert!(!ir.contains("!dbg"), "{}", ir);
  assert!(!output.join("index-sources").exists());
}

#[test]
fn a_profile_asking_for_unknown_debug_info_is_refused() {
  let dir = tempfile::tempdir().unwrap();
  let root = project(dir.path(), "\n[profile.dev]\ndebug = \"all\"\n");
  let out = ds(&root, &["build", "--dev", "."]);
  assert!(!out.status.success());
  assert!(
    text(&out.stderr).contains("`debug` is \"none\", \"lines\" or \"full\", not \"all\""),
    "{}",
    text(&out.stderr)
  );
}
