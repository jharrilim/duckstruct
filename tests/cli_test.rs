//! `ds test`: which tests it runs, what it says of each, and what it exits with. Run by Node
//! here, and as native programs too with LLVM: both say the same.

use std::path::Path;
use std::process::Command;

/// What `ds test` writes to stdout and stderr, without the time it took, and its status.
fn ds_test(dir: &Path, target: &str, args: &[&str]) -> (String, i32) {
  let out = Command::new(env!("CARGO_BIN_EXE_ds"))
    .arg("test")
    .args(args)
    .args(["--target", target])
    .current_dir(dir)
    .env("NO_COLOR", "1")
    .env("DUCKSTRUCT_CACHE", dir.join("cache"))
    .output()
    .unwrap();
  let text = String::from_utf8_lossy(&out.stderr) + String::from_utf8_lossy(&out.stdout);
  let untimed: String = text
    .lines()
    .map(|l| match (l.rfind(" ("), l.ends_with(" s)")) {
      (Some(at), true) => format!("{}\n", &l[..at]),
      _ => format!("{}\n", l),
    })
    .collect();
  (untimed, out.status.code().unwrap_or(-1))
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

fn dir(files: &[(&str, &str)]) -> tempfile::TempDir {
  let dir = tempfile::tempdir().unwrap();
  for (name, source) in files {
    let path = dir.path().join(name);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, source).unwrap();
  }
  dir
}

/// Runs `ds test` with `args` on each target, expecting `expected`, where a line ending in
/// `[native]` is one only a native build writes (where a failure is).
#[track_caller]
fn check(files: &[(&str, &str)], args: &[&str], expected: &str, status: i32) {
  let dir = dir(files);
  for target in targets() {
    let (text, code) = ds_test(dir.path(), target, args);
    let expected: String = expected
      .lines()
      .filter_map(|l| match l.strip_suffix(" [native]") {
        Some(l) => (target == "llvm").then_some(l),
        None => Some(l),
      })
      .map(|l| format!("{l}\n"))
      .collect();
    assert_eq!(text.trim(), expected.trim(), "\non {}:\n{}", target, text);
    assert_eq!(code, status, "on {}", target);
  }
}

#[test]
fn tests_pass_and_fail_each_on_their_own() {
  check(
    &[(
      "math.ds",
      r#"
struct Input { n: number }
f half(n: number) = n / 2
let base = 10
print("a statement of the program's own, which isn't run")
test "halves" { assert(half(4) == 2) }
test "shows what was compared" {
  print("printed")
  assert(half(3) == 1, "of three")
}
test "goes on after one that failed, with the file's lets" { assert(half(base) == 5) }
test "stops on its own" {
  let i = Input::decode("{\"n\": 5}")?
  print([1, 2][i.n])
}
test "gives an error" { Input::decode("{}")? }
test "finds nothing" { "x".to_number()? }
test "nothing in it" {}
"#,
    )],
    &["math.ds"],
    r#"
math.ds
  ok  halves
  FAIL  shows what was compared
        printed
        assertion failed: half(3) == 1
          of three
          left:  1.5
          right: 1
          at math.ds:9:3
  ok  goes on after one that failed, with the file's lets
  FAIL  stops on its own
        index 5 is out of range: the array's length is 2
          at math.ds:14:9 [native]
  FAIL  gives an error
        missing field `n`
  FAIL  finds nothing
        the test gave `Option::None`, as a `?` does that finds nothing
  ok  nothing in it

3 passed, 4 failed
"#,
    1,
  );
}

const SPEC: &str = r#"
use testing::{ case, group, fail, here }
pub f it(name: string, body: f(): _) = case(name, body)
pub f describe(name: string, body: f(_): _) = group(name, f() = body(it))

pub struct Expect<T> { value: T }
pub f expect<T>(value: T): Expect<T> = Expect { value }
pub trait Checks { f to_equal(self, other, at: string = here()); }
impl Checks for Expect {
  f to_equal(self, other, at) = if self.value != other { fail("they aren't equal", at) }
}
"#;

#[test]
fn a_library_gives_describe_it_and_expect() {
  let tests = r#"
use spec::{ describe, expect, Checks }
use testing::{ after }
use time::{ sleep }
f half(n: number) = n / 2
test "before the groups" { assert(half(2) == 1) }
test describe("half", f(it) {
  let four = 4
  print("set up")
  after(f() { print("added first, runs last") })
  after(f() { sleep(1).await; print("cleaned up") })
  it("halves", f() { expect(half(four)).to_equal(2) })
  it("waits", f() { sleep(5).await; expect(four).to_equal(4) })
  describe("of an odd number", f(it) {
    sleep(1).await
    let three = four - 1
    it("has a fraction", f() { expect(half(three)).to_equal(1.5) })
    it("isn't whole", f() { expect(half(three)).to_equal(1) })
    it("is made again after a failure", f() { expect(three).to_equal(3) })
  })
  for n in [10, 20] { it("halves ${n}", f() { expect(half(n) * 2).to_equal(n) }) }
})
test "after the groups" { sleep(1).await }
"#;
  let files = [("spec.ds", SPEC), ("half.ds", tests)];
  check(
    &files,
    &["half.ds"],
    r#"
half.ds
  ok  before the groups
  ok  half > halves
  ok  half > waits
  ok  half > of an odd number > has a fraction
  FAIL  half > of an odd number > isn't whole
        they aren't equal
          at half.ds:18:29
  ok  half > of an odd number > is made again after a failure
  ok  half > halves 10
  ok  half > halves 20
  ok  after the groups

8 passed, 1 failed
"#,
    1,
  );
  check(
    &files,
    &["half.ds", "--only", "odd number > has"],
    r#"
half.ds
  ok  half > of an odd number > has a fraction

1 passed with "odd number > has" in their names
"#,
    0,
  );
}

#[test]
fn tests_added_where_they_cant_be_say_so() {
  check(
    &[(
      "a.ds",
      r#"
use testing::{ case, group, after }
struct Door { name: string }
trait Closes { f close(self) }
impl Closes for Door { f close(self) = print("closed " + self.name) }
f open(name: string) = Door { name }
test "adds one" { case("inner", f() { assert(true) }) }
test "cleans up" { after(f() {}) }
test "has a with let" { with let d = open("a") { assert(d.name == "a") } }
test group("doors", f() {
  let name = with let d = open("b") { d.name }
  case("after a with let", f() { assert(name == "b") })
})
test group("more", f() { with let d = open("c") { case("in one", f() { print(d.name) }) } })
"#,
    )],
    &["a.ds"],
    r#"
a.ds
  FAIL  adds one
        `inner` is added by a test that's running: add it in its group
  FAIL  cleans up
        `after` is called by a test that's running: call it in the test's group
  ok  has a with let
  ok  doors > after a with let
  FAIL  more (outside its tests)
        `in one` is added inside `with let`, which closes its value before the test runs: use `let`, and close it in `after`

2 passed, 3 failed
"#,
    1,
  );
}

/// Benchmarks are part of neither a program nor its tests, and the editor checks them.
#[test]
fn benchmarks_are_left_out() {
  let dir = dir(&[
    (
      "a.ds",
      "use bench::{ hidden }
f half(n: i32) = hidden(n) / 2
print(\"ran\")
bench \"with a mistake\" { half(nope) }
bench half(\"four\")
test \"halves\" { assert(half(4) == 2) }
",
    ),
    ("b.ds", "bench \"alone\" { 1 + 1 }\n"),
  ]);
  for target in targets() {
    let (text, code) = ds_test(dir.path(), target, &[]);
    assert!(text.contains("a.ds\n  ok  halves\n"), "{}", text);
    assert!(
      text.contains("1 passed") && !text.contains("b.ds"),
      "{}",
      text
    );
    assert_eq!(code, 0, "{}", text);
  }
  let run = |args: &[&str]| {
    let out = Command::new(env!("CARGO_BIN_EXE_ds"))
      .args(args)
      .current_dir(dir.path())
      .env("NO_COLOR", "1")
      .env("DUCKSTRUCT_CACHE", dir.path().join("cache"))
      .output()
      .unwrap();
    String::from_utf8(out.stdout).unwrap()
  };
  for target in targets() {
    assert_eq!(run(&["run", "a.ds", "--target", target]), "ran\n");
  }
  let said = run(&["check", "--json", "a.ds"]);
  assert!(said.contains("`nope`"), "{}", said);
  assert!(said.contains("type::argument"), "{}", said);
}

#[test]
fn a_project_has_its_tests_found() {
  let project = "entrypoint = \"src/main.ds\"\n";
  let files = [
    ("duckstruct.toml", project),
    (
      "src/main.ds",
      "use lib::{ one }\nprint(one())\nwhile true { 1 }\n",
    ),
    (
      "src/lib.ds",
      "pub f one() = 1\nf private() = 2\ntest \"private ones too\" { assert(private() == one() + 1) }\n",
    ),
    ("src/broken.ds", "test \"a mistake\" { assert(1 - \"a\" == 1) }\n"),
    ("output/old.ds", "test \"what was built\" { assert(false) }\n"),
  ];
  let dir = dir(&files);
  for target in targets() {
    let (text, code) = ds_test(dir.path(), target, &[]);
    assert!(
      text.contains("src/lib.ds\n  ok  private ones too\n"),
      "{}",
      text
    );
    assert!(text.contains("--> src/broken.ds:1:"), "{}", text);
    assert!(text.contains("1 passed, 1 file didn't compile"), "{}", text);
    assert!(!text.contains("what was built"), "{}", text);
    assert_eq!(code, 1);
  }
}

#[test]
fn a_test_has_so_long() {
  check(
    &[(
      "slow.ds",
      "use time::{ sleep }\ntest \"slow\" { print(\"waiting\"); sleep(60000).await }\ntest \"quick\" { assert(true) }\n",
    )],
    &["slow.ds", "--timeout", "1"],
    r#"
slow.ds
  FAIL  slow
        waiting
        took longer than 1 second
  ok  quick

1 passed, 1 failed
"#,
    1,
  );
}

#[test]
fn no_tests_is_said() {
  let dir = dir(&[("a.ds", "let test = 1\nprint(test)\n")]);
  for target in targets() {
    let (text, code) = ds_test(dir.path(), target, &[]);
    assert!(text.starts_with("No tests found."), "{}", text);
    assert_eq!(code, 0);
  }
}

#[test]
fn a_program_is_built_without_its_tests() {
  let dir = dir(&[(
    "a.ds",
    "print(\"ran\")\ntest \"with a mistake\" { assert(1 - \"a\" == nope) }\n",
  )]);
  let run = |args: &[&str]| {
    Command::new(env!("CARGO_BIN_EXE_ds"))
      .args(args)
      .current_dir(dir.path())
      .env("NO_COLOR", "1")
      .env("DUCKSTRUCT_CACHE", dir.path().join("cache"))
      .output()
      .unwrap()
  };
  for target in targets() {
    let out = run(&["run", "a.ds", "--target", target]);
    assert_eq!(String::from_utf8_lossy(&out.stdout), "ran\n");
  }
  // The editor says so, though.
  let out = run(&["check", "--json", "a.ds"]);
  assert!(String::from_utf8_lossy(&out.stdout).contains("type::operand"));
}

/// A native test that fails inside a function prints where, and the functions it was in,
/// down to the test: the runner that called it isn't named.
#[cfg(feature = "llvm")]
#[test]
fn a_native_test_says_what_it_failed_in() {
  let dir = dir(&[(
    "deep.ds",
    r#"
struct Input { n: number }
let n = match Input::decode("{\"n\": 5}") {
  Result::Ok(value) => value.n,
  Result::Err(error) => 4,
}
f dig(xs, d) = if d == 0 { xs[n] } else { dig(xs, d - 1) + 1 }

test "digs too deep" {
  print(dig([1, 2], n))
}
"#,
  )]);
  let (text, code) = ds_test(dir.path(), "llvm", &[]);
  assert_eq!(
    text.trim(),
    r#"
deep.ds
  FAIL  digs too deep
        index 5 is out of range: the array's length is 2
          at deep.ds:7:28
        backtrace:
          in dig (6 calls)

0 passed, 1 failed
"#
    .trim()
  );
  assert_eq!(code, 1);
}

/// `ds bench` runs benchmarks, and `ds test` tests: one that a function adds to the other's says
/// so.
#[test]
fn a_benchmark_isnt_a_test() {
  check(
    &[(
      "a.ds",
      "use bench::{ case, group, hidden }\ntest group(\"g\", f() { case(\"adds\", f() = hidden(1) + 1) })\n",
    )],
    &["a.ds"],
    r#"
a.ds
  FAIL  g (outside its tests)
        `adds` is a benchmark, which only `ds bench` runs: add a test, with `testing::case`

0 passed, 1 failed
"#,
    1,
  );
}

/// Benchmarks are for native programs, which this `ds` can't make.
#[cfg(not(feature = "llvm"))]
#[test]
fn benchmarks_need_llvm() {
  let dir = dir(&[("a.ds", "bench \"adds\" { 1 + 1 }\n")]);
  let out = Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(["bench", "a.ds"])
    .current_dir(dir.path())
    .output()
    .unwrap();
  let said = String::from_utf8_lossy(&out.stderr);
  assert!(said.contains("needs a `ds` built with LLVM"), "{}", said);
  assert_eq!(out.status.code(), Some(1));
}

/// `with let` counts where a test may be added, which is the main thread's: a thread's own aren't.
#[cfg(feature = "llvm")]
#[test]
fn a_tests_threads_can_use_with() {
  let dir = tempfile::tempdir().unwrap();
  let code = "use thread::{ thread }\nuse file\n\
              f size(path: string): Task<Result<number, FileError>> = with let from = file::open(path).await? { from.size().await? }\n\
              test \"a thread's\" {\n  let sizes = for _ in 0..4 { thread(f(_) = size(\"t.ds\").await) }\n  \
              for one in sizes.await { assert(one? > 10) }\n}\n\
              test \"one after\" { assert(size(\"t.ds\").await? > 10) }\n";
  std::fs::write(dir.path().join("t.ds"), code).unwrap();
  let out = Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(["test", "t.ds", "--target", "llvm"])
    .current_dir(dir.path())
    .env("NO_COLOR", "1")
    .env("DUCKSTRUCT_CACHE", dir.path().join("cache"))
    .output()
    .unwrap();
  let said = String::from_utf8_lossy(&out.stdout);
  let errors = String::from_utf8_lossy(&out.stderr);
  assert!(said.contains("2 passed"), "{}{}", said, errors);
}
