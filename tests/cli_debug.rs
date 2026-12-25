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
print("area " + a + " " + input.label.replace("-", " ") + " " + sides[1])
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
  // (In the order they're declared.)
  assert!(said.contains("{w = 3, h = 4, label = 0x"), "{}", said);
  assert!(said.contains("\"box\"}"), "{}", said);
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

const SHELVES_DS: &str = r#"use shelf
use time::{ sleep }

struct Input { n: number }
let n = match Input::decode("{\"n\": 7}") {
  Result::Ok { value } => value.n,
  Result::Err { error } => 1,
}

f deeper(xs, i, depth) =
  if depth == 0 { shelf::pick(xs, i) } else { deeper(xs, i, depth - 1) + 0 }

f later(xs, i) {
  sleep(1).await
  let each = f(d) = deeper(xs, i, d)
  each(2)
}

print(shelf::pick([1, 2, 3], 1))
print(later([1, 2, 3], n).await)
"#;

const SHELF_DS: &str = r#"pub f pick(items: [number], i: number): number {
  let found = items[i]
  found + 0
}
"#;

/// A project that fails in a module, called from a recursion in a closure in an async
/// function.
fn shelves(dir: &Path) -> PathBuf {
  let root = dir.join("shelves");
  std::fs::create_dir_all(root.join("src")).unwrap();
  std::fs::write(
    root.join("duckstruct.toml"),
    "name = \"shelves\"\nentrypoint = \"src/main.ds\"\n\n[target]\nbackend = \"llvm\"\nlink = true\n",
  )
  .unwrap();
  std::fs::write(root.join("src/main.ds"), SHELVES_DS).unwrap();
  std::fs::write(root.join("src/shelf.ds"), SHELF_DS).unwrap();
  root
}

/// With debug info, a backtrace says where each frame was, and the functions inlined into
/// one are frames of their own (the closure, inlined into `later`). Without, it's the names
/// of the frames there are.
#[test]
fn a_debug_build_says_where_each_frame_was() {
  let dir = tempfile::tempdir().unwrap();
  let root = shelves(dir.path());
  let with_lines = "index 7 is out of range: the array's length is 3
  at ./src/shelf.ds:2:15
backtrace:
  in shelf/pick
  in deeper at ./src/main.ds:11:19
  in deeper at ./src/main.ds:11:47 (2 calls)
  in a closure at ./src/main.ds:15:21
  in later at ./src/main.ds:16:3
  in the top level
";
  for (args, output, expected) in [
    (&["--debug"][..], "llvm", with_lines),
    (&["--dev", "--debug"][..], "llvm-dev", with_lines),
    (
      &[][..],
      "llvm",
      "index 7 is out of range: the array's length is 3
  at ./src/shelf.ds:2:15
backtrace:
  in shelf/pick
  in deeper (3 calls)
  in later
  in the top level
",
    ),
  ] {
    let out = ds(&root, &[&["build"], args, &["."]].concat());
    assert!(out.status.success(), "{}", text(&out.stderr));
    let ran = Command::new(root.join("output").join(output).join("shelves"))
      .current_dir(&root)
      .output()
      .unwrap();
    assert_eq!(text(&ran.stdout), "2\n");
    assert_eq!(text(&ran.stderr), expected, "{:?}", args);
  }
}

/// `ds test --debug` gives a failing test's frames their places, down to the test.
#[test]
fn a_debug_test_says_where_each_frame_was() {
  let dir = tempfile::tempdir().unwrap();
  let root = shelves(dir.path());
  std::fs::write(
    root.join("src/twice.ds"),
    "use shelf\nstruct Input { n: number }\nf twice(xs, i) = shelf::pick(xs, i) * 2\ntest \"picks too far\" {\n  let input = Input::decode(\"{\\\"n\\\": 7}\")?\n  print(twice([1, 2], input.n))\n}\n",
  )
  .unwrap();
  let out = ds(&root, &["test", "--debug", "src/twice.ds"]);
  let said = text(&out.stdout);
  assert!(
    said.contains(
      "          at src/shelf.ds:2:15
        backtrace:
          in shelf/pick
          in twice at src/twice.ds:3:18
"
    ),
    "{}",
    said
  );
}

const KINDS_DS: &str = r#"use time::{ sleep }
enum Color { Red, Rgb { r: number }, Named { on: boolean, at: i16, name: string }, Many { all: [i32] } }
struct P { x: number, name: string }
struct Node { value: number, next: Option<Node> }
struct Input { n: number, text: string }
let input = match Input::decode("{\"n\": 3, \"text\": \"a\\u0000b\\n\"}") {
  Result::Ok { value } => value,
  Result::Err { error } => Input { n: 0, text: "" },
}
f wait(n: number) {
  sleep(1).await
  n
}
f show(n: number, text: string) {
  let counts = ["a": n, "gone": 0, "b": n + 1].remove("gone")
  let xs = [1, 2.5, n]
  let names = ["x", text]
  let p = P { x: n, name: "n" }
  let colors = [Color::Red, Color::Rgb { r: n }, Color::Named { on: n > 2, at: (0 - 5) as i16, name: "z" }, Color::Many { all: [7, 8] }]
  let maybe = if n > 2 { Option::Some { value: n } } else { Option::None }
  let data = text.to_bytes()
  let empty: [number] = []
  let none: Map<string, number> = [:]
  let pair = (n, "two")
  let anon = { a: n }
  let seen = Set::of([n, n + 1])
  let add = f(x, y) = x + y + n
  let node = Node { value: n, next: Option::Some { value: Node { value: n + 1, next: Option::None } } }
  let big = n > 2
  let task = wait(n)
  print(counts)
  print(xs)
  print(names)
  print(p)
  print(colors)
  print(maybe)
  print(data.length())
  print(empty)
  print(none)
  print(pair)
  print(anon)
  print(seen)
  print(add(1, 2))
  print(node)
  print(big)
  print(task.await)
}
show(input.n, input.text)
"#;

/// The line of `KINDS_DS` where all of `show`'s variables are alive.
const KINDS_LINE: &str = "main.ds:31";

/// What `KINDS_DS` prints, which the debuggers show its values as. (A string's control
/// characters are escaped there.)
const KINDS_SHOWN: &[(&str, &str)] = &[
  ("counts", r#"["a": 3, "b": 4]"#),
  ("xs", "[1, 2.5, 3]"),
  ("names", r#"["x", "a\0b\n"]"#),
  ("p", r#"P { x: 3, name: "n" }"#),
  (
    "colors",
    r#"[Color::Red, Color::Rgb { r: 3 }, Color::Named { on: true, at: -5, name: "z" }, Color::Many { all: [7, 8] }]"#,
  ),
  ("maybe", "Option::Some { value: 3 }"),
  ("data", r#"b"a\x00b\n""#),
  ("empty", "[]"),
  ("none", "[:]"),
  ("pair", r#"(3, "two")"#),
  ("anon", "{ a: 3 }"),
  ("seen", "Set {3, 4}"),
  ("add", "f(_, _)"),
  (
    "node",
    "Node { value: 3, next: Option::Some { value: Node { value: 4, next: Option::None } } }",
  ),
  ("big", "true"),
  ("task", "Task"),
];

/// A project whose `show` has a variable of each kind, built with `args`: its folder of
/// output.
fn kinds(dir: &Path, args: &[&str]) -> PathBuf {
  let root = dir.join("kinds");
  std::fs::create_dir_all(root.join("src")).unwrap();
  std::fs::write(
    root.join("duckstruct.toml"),
    "name = \"kinds\"\nentrypoint = \"src/main.ds\"\n\n[target]\nbackend = \"llvm\"\nlink = true\n",
  )
  .unwrap();
  std::fs::write(root.join("src/main.ds"), KINDS_DS).unwrap();
  let out = ds(&root, &[&["build", "--dev"], args, &["."]].concat());
  assert!(out.status.success(), "{}", text(&out.stderr));
  root.join("output/llvm-dev")
}

/// A debug build has gdb's script beside it, which gdb loads from a folder it trusts, and
/// shows each kind of value as `print` writes it; `print/r` as it's laid out.
#[test]
fn gdb_shows_values_as_print_writes_them() {
  let Some(gdb) = tool(&["gdb"]) else {
    eprintln!("no gdb on the PATH: not run");
    return;
  };
  let dir = tempfile::tempdir().unwrap();
  let output = kinds(dir.path(), &["--debug"]);
  let script = output.join("kinds-gdb.py");
  assert!(script.exists());
  let mut args = vec![
    "-batch".to_string(),
    "-nx".to_string(),
    "-iex".to_string(),
    format!("add-auto-load-safe-path {}", script.display()),
    "-ex".to_string(),
    format!("break {KINDS_LINE}"),
    "-ex".to_string(),
    "run".to_string(),
  ];
  for (name, _) in KINDS_SHOWN {
    args.extend(["-ex".to_string(), format!("print {name}")]);
  }
  args.extend(["-ex".to_string(), "print/r p".to_string()]);
  let out = Command::new(gdb)
    .args(&args)
    .arg(output.join("kinds"))
    .output()
    .unwrap();
  let said = text(&out.stdout);
  let shown: Vec<&str> = said
    .lines()
    .filter_map(|l| l.strip_prefix('$').and_then(|l| l.split_once(" = ")))
    .map(|(_, v)| v)
    .collect();
  let mut expected: Vec<&str> = KINDS_SHOWN.iter().map(|(_, v)| *v).collect();
  expected.push("{x = 3, name = 0x");
  assert_eq!(shown.len(), expected.len(), "{}", said);
  for (got, want) in shown.iter().zip(&expected) {
    assert!(got.starts_with(want), "{} isn't {}\n{}", got, want, said);
  }
  assert_eq!(
    shown[..KINDS_SHOWN.len()],
    expected[..KINDS_SHOWN.len()],
    "{}",
    said
  );
}

/// lldb, with the script beside a debug build imported, shows each kind of value as `print`
/// writes it.
#[test]
fn lldb_shows_values_as_print_writes_them() {
  let Some(lldb) = tool(&[
    "lldb", "lldb-22", "lldb-21", "lldb-20", "lldb-19", "lldb-18",
  ]) else {
    eprintln!("no lldb on the PATH: not run");
    return;
  };
  let dir = tempfile::tempdir().unwrap();
  let output = kinds(dir.path(), &["--debug"]);
  let script = output.join("duckstruct_lldb.py");
  let line = KINDS_LINE.rsplit(':').next().unwrap();
  let mut args = vec![
    "-b".to_string(),
    "-o".to_string(),
    format!("command script import \"{}\"", script.display()),
    "-o".to_string(),
    format!("breakpoint set -f main.ds -l {line}"),
    "-o".to_string(),
    "process launch -i /dev/null".to_string(),
  ];
  for (name, _) in KINDS_SHOWN {
    args.extend(["-o".to_string(), format!("frame variable {name}")]);
  }
  let out = Command::new(lldb)
    .args(&args)
    .arg(output.join("kinds"))
    .output()
    .unwrap();
  let said = text(&out.stdout);
  for (name, value) in KINDS_SHOWN {
    // `(P) p = P { ... }`, or for a pointer, its address first: `(...) node = 0x... Node {`.
    let shown = said
      .lines()
      .find_map(|l| l.split_once(&format!(") {name} = ")).map(|(_, v)| v))
      .unwrap_or_else(|| panic!("no {}:\n{}", name, said));
    // A null map is `NULL` to lldb, which shows no summary of it.
    let shown = shown
      .strip_prefix("0x")
      .map_or(shown, |v| v.split_once(' ').map_or(v, |(_, v)| v));
    if *name == "none" {
      assert!(
        shown == "NULL" || shown == *value,
        "{}: {}\n{}",
        name,
        shown,
        said
      );
    } else {
      assert_eq!(shown, *value, "{}\n{}", name, said);
    }
  }
}

/// `ds debug` builds with debug info and starts gdb on the program, with its script loaded.
#[test]
fn ds_debug_starts_gdb_with_the_printers() {
  if tool(&["gdb"]).is_none() {
    eprintln!("no gdb on the PATH: not run");
    return;
  }
  let dir = tempfile::tempdir().unwrap();
  kinds(dir.path(), &[]);
  let root = dir.path().join("kinds");
  let mut debug = Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(["debug", "--gdb", "."])
    .current_dir(&root)
    .env("NO_COLOR", "1")
    .env("DUCKSTRUCT_CACHE", root.join("cache"))
    .stdin(std::process::Stdio::piped())
    .stdout(std::process::Stdio::piped())
    .stderr(std::process::Stdio::piped())
    .spawn()
    .unwrap();
  use std::io::Write;
  let commands = format!("break {KINDS_LINE}\nrun\nprint colors\nprint seen\nkill\nquit\n");
  debug
    .stdin
    .take()
    .unwrap()
    .write_all(commands.as_bytes())
    .unwrap();
  let out = debug.wait_with_output().unwrap();
  let said = text(&out.stdout) + &text(&out.stderr);
  assert!(
    said.contains(
      "= [Color::Red, Color::Rgb { r: 3 }, Color::Named { on: true, at: -5, name: \"z\" }"
    ),
    "{}",
    said
  );
  assert!(said.contains("= Set {3, 4}"), "{}", said);
  assert!(!said.contains("auto-load"), "{}", said);
}

/// `ds debug --lldb` starts lldb with its script imported.
#[test]
fn ds_debug_starts_lldb_with_the_printers() {
  // `ds debug` starts `lldb`: one named for its version is put on the PATH as `lldb`.
  let Some(lldb) = tool(&[
    "lldb", "lldb-22", "lldb-21", "lldb-20", "lldb-19", "lldb-18",
  ]) else {
    eprintln!("no lldb on the PATH: not run");
    return;
  };
  let dir = tempfile::tempdir().unwrap();
  kinds(dir.path(), &[]);
  let root = dir.path().join("kinds");
  let bin = dir.path().join("bin");
  std::fs::create_dir_all(&bin).unwrap();
  let found = Command::new("sh")
    .args(["-c", &format!("command -v {lldb}")])
    .output()
    .unwrap();
  #[cfg(unix)]
  std::os::unix::fs::symlink(text(&found.stdout).trim(), bin.join("lldb")).unwrap();
  let path = format!(
    "{}:{}",
    bin.display(),
    std::env::var("PATH").unwrap_or_default()
  );
  let mut debug = Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(["debug", "--lldb", "."])
    .current_dir(&root)
    .env("PATH", path)
    .env("NO_COLOR", "1")
    .env("DUCKSTRUCT_CACHE", root.join("cache"))
    .stdin(std::process::Stdio::piped())
    .stdout(std::process::Stdio::piped())
    .stderr(std::process::Stdio::piped())
    .spawn()
    .unwrap();
  use std::io::Write;
  debug
    .stdin
    .take()
    .unwrap()
    .write_all(b"type summary list --category duckstruct\nquit\n")
    .unwrap();
  let out = debug.wait_with_output().unwrap();
  let said = text(&out.stdout) + &text(&out.stderr);
  assert!(said.contains("duckstruct_lldb.py"), "{}", said);
  assert!(said.contains("is_duckstruct"), "{}", said);
  assert!(!said.contains("error:"), "{}", said);
}

/// The scripts are written only where the types they read are described.
#[test]
fn a_build_with_lines_only_has_no_debugger_scripts() {
  let dir = tempfile::tempdir().unwrap();
  let output = kinds(dir.path(), &[]);
  assert!(!output.join("kinds-gdb.py").exists());
  std::fs::write(
    dir.path().join("kinds/duckstruct.toml"),
    "name = \"kinds\"\nentrypoint = \"src/main.ds\"\n\n[target]\nbackend = \"llvm\"\nlink = true\n\n[profile.dev]\ndebug = \"lines\"\n",
  )
  .unwrap();
  let out = ds(&dir.path().join("kinds"), &["build", "--dev", "."]);
  assert!(out.status.success(), "{}", text(&out.stderr));
  assert!(!output.join("kinds-gdb.py").exists());
  assert!(!output.join("duckstruct_lldb.py").exists());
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
