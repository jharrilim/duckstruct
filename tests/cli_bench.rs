//! `ds bench`: which benchmarks it runs, what it says of each, and what it exits with. Never how
//! long one took: that's the machine's.
#![cfg(feature = "llvm")]

use std::path::Path;
use std::process::Command;

fn dir(files: &[(&str, &str)]) -> tempfile::TempDir {
  let dir = tempfile::tempdir().unwrap();
  for (name, source) in files {
    let path = dir.path().join(name);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, source).unwrap();
  }
  dir
}

/// What `ds bench` writes to stdout and to stderr, and its status.
fn ds_bench(dir: &Path, args: &[&str]) -> (String, String, i32) {
  let out = Command::new(env!("CARGO_BIN_EXE_ds"))
    .arg("bench")
    .args(args)
    .current_dir(dir)
    .env("NO_COLOR", "1")
    .env("DUCKSTRUCT_CACHE", dir.join("cache"))
    .output()
    .unwrap();
  let text = |bytes: &[u8]| String::from_utf8_lossy(bytes).into_owned();
  (
    text(&out.stdout),
    text(&out.stderr),
    out.status.code().unwrap_or(-1),
  )
}

/// `text` without the times in it: a benchmark's line is its name, and then `...`.
fn untimed(text: &str) -> String {
  text
    .lines()
    .map(
      |l| match (l.find("   (min "), l.strip_suffix("under 1 ns")) {
        (Some(at), _) => {
          // (The time and its unit.)
          let words = l[..at].trim_end().rsplitn(3, ' ').nth(2).unwrap_or("");
          format!("{} ...\n", words.trim_end())
        }
        (_, Some(name)) => format!("{} ...\n", name.trim_end()),
        _ => match (l.rfind(" ("), l.ends_with(" s)")) {
          (Some(at), true) => format!("{}\n", &l[..at]),
          _ => format!("{}\n", l),
        },
      },
    )
    .collect()
}

#[test]
fn benchmarks_are_timed_and_fail_each_on_their_own() {
  let dir = dir(&[(
    "a.ds",
    r#"
use bench::{ hidden, case, group, after }
use time::{ sleep }
f half(n: i32) = n / 2
let base = hidden(10)
print("a statement of the program's own, which isn't run")
bench "halves" { half(base) }
bench "waits for a round of its own" { sleep(12).await }
bench "gives up" { hidden("x").to_number()? }
bench "stops" { print([1, 2][base]) }
bench group("sorts", f() {
  let xs = hidden([3, 1, 2])
  after(f() { print("cleaned up") })
  for n in [1, 2] { case("some ${n}", f() = xs.sort()) }
  group("inner", f() { case("adds one", f() { case("no", f() = base) }) })
})
test "isn't run" { assert(false) }
"#,
  )]);
  let (text, err, code) = ds_bench(dir.path(), &["a.ds"]);
  assert_eq!(
    untimed(&text).trim(),
    r#"
a.ds
  halves ...
  waits for a round of its own ...
  FAIL  gives up
        the benchmark gave `Option::None`, as a `?` does that finds nothing
  FAIL  stops
        index 10 is out of range: the array's length is 2
          at a.ds:10:23
  sorts > some 1 ...
  sorts > some 2 ...
  FAIL  sorts > inner > adds one
        `no` is added by a test that's running: add it in its group

4 timed, 3 failed
"#
    .trim(),
    "{text}\n{err}"
  );
  assert_eq!((err.as_str(), code), ("", 1));
  let (text, _, code) = ds_bench(dir.path(), &["a.ds", "--dev", "--only", "some 2"]);
  assert_eq!(
    untimed(&text).trim(),
    "a.ds\n  sorts > some 2 ...\n\n1 timed with \"some 2\" in their names"
  );
  assert_eq!(code, 0);
}

#[test]
fn json_has_every_sample() {
  let dir = dir(&[
    (
      "a.ds",
      "use bench::{ hidden }\nbench \"adds \\\"one\\\"\" { hidden(1) + 1 }\nbench \"stops\" { __nothing(hidden([1])[hidden(4)]) }\nf __nothing(n: i32) = n\n",
    ),
  ]);
  let (text, err, code) = ds_bench(dir.path(), &["--json", "a.ds"]);
  let said: serde_json::Value =
    serde_json::from_str(&text).unwrap_or_else(|e| panic!("{}: {}{}", e, text, err));
  let timed = &said["benchmarks"][0];
  assert_eq!(
    (&timed["file"], &timed["name"]),
    (&"a.ds".into(), &"adds \"one\"".into())
  );
  assert_eq!(timed["ns"].as_array().unwrap().len(), 50, "{text}");
  assert!(timed["rounds"].as_f64().unwrap() > 1000.0, "{}", text);
  assert_eq!(said["failed"][0]["name"], "stops");
  assert!(said["failed"][0]["output"]
    .as_str()
    .unwrap()
    .contains("out of range"));
  assert_eq!(code, 1);
}

/// Native, whatever the project is for, and with its warnings: each file with a benchmark, and no
/// others.
#[test]
fn a_project_has_its_benchmarks_found() {
  let dir = dir(&[
    (
      "duckstruct.toml",
      "entrypoint = \"src/main.ds\"\n[target]\nbackend = \"js\"\n",
    ),
    ("src/main.ds", "while true { 1 }\n"),
    ("src/known.ds", "bench \"known\" { [2, 1].sort() }\n"),
    ("src/tested.ds", "test \"a\" { assert(true) }\n"),
    ("src/broken.ds", "bench \"a mistake\" { nope }\n"),
  ]);
  let (text, err, code) = ds_bench(dir.path(), &[]);
  assert_eq!(
    untimed(&text).trim(),
    "src/known.ds\n  known ...\n\n1 timed, 1 file didn't compile"
  );
  assert!(err.contains("warning[bench::known]"), "{}", err);
  assert!(err.contains("cannot find `nope`"), "{}", err);
  assert_eq!(code, 1);
  let none = ds_bench(dir.path(), &["src/tested.ds"]);
  assert!(none.0.starts_with("No benchmarks found."), "{}", none.0);
  assert_eq!(none.2, 0);
}

#[test]
fn a_test_or_a_long_round_fails() {
  let dir = dir(&[
    (
      "test.ds",
      "use testing\nbench testing::case(\"checks\", f() { assert(true) })\n",
    ),
    (
      "long.ds",
      "use time::{ sleep }\nbench \"long\" { sleep(60000).await }\nbench \"next\" { sleep(1).await }\n",
    ),
  ]);
  let (text, _, code) = ds_bench(dir.path(), &["test.ds"]);
  assert!(
    text.contains(
      "`checks` is a test, which `ds bench` doesn't run: add a benchmark, with `bench::case`"
    ),
    "{}",
    text
  );
  assert_eq!(code, 1);
  let (text, _, code) = ds_bench(dir.path(), &["long.ds", "--timeout", "1"]);
  assert_eq!(
    untimed(&text).trim(),
    "long.ds\n  FAIL  long\n        took longer than 1 second\n  next ...\n\n1 timed, 1 failed",
    "{text}"
  );
  assert_eq!(code, 1);
}
