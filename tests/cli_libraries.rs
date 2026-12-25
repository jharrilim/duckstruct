//! A project's own C libraries (`[libraries]` in duckstruct.toml): built from sources, found
//! by pkg-config, brought by a dependency, and what's said when one can't be linked.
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

fn copy_dir(from: &Path, to: &Path) {
  std::fs::create_dir_all(to).unwrap();
  for entry in std::fs::read_dir(from).unwrap() {
    let entry = entry.unwrap();
    let path = entry.path();
    if path.file_name().is_some_and(|n| n == "output") {
      continue;
    }
    if path.is_dir() {
      copy_dir(&path, &to.join(entry.file_name()));
    } else {
      std::fs::copy(&path, to.join(entry.file_name())).unwrap();
    }
  }
}

/// A copy of the moofile project, in `dir`: a document store in C, and a module binding it.
fn moofile(dir: &Path) -> PathBuf {
  let root = dir.join("moofile");
  copy_dir(
    &Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/projects/moofile"),
    &root,
  );
  root
}

/// A native project of `files` (path and text, `src/main.ds` its entry) with `libraries`.
fn project(dir: &Path, libraries: &str, files: &[(&str, &str)]) -> PathBuf {
  let root = dir.join("app");
  std::fs::create_dir_all(root.join("src")).unwrap();
  std::fs::write(
    root.join("duckstruct.toml"),
    format!("entrypoint = \"src/main.ds\"\n\n[target]\nbackend = \"llvm\"\n\n{libraries}"),
  )
  .unwrap();
  for (path, text) in files {
    let path = root.join(path);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, text).unwrap();
  }
  root
}

const MOOFILE_OUTPUT: &str = "a collection needs a name, not ``
Result::Ok { value: true }
Result::Ok { value: true }
there's already a document at `mallard`
2
Option::Some { value: \"blue wing\" }
Option::None
";

/// A project whose C library has a function of the name `fib` gets in the compiled program, built
/// in parts, and in units, if it may be: what its binding `theirs` of the C function `symbol` prints.
fn with_the_same_name(symbol: &str) -> Result<String, String> {
  let dir = tempfile::tempdir().unwrap();
  let root = project(
    dir.path(),
    "[libraries.clash]\nsources = [\"c/clash.c\"]\n",
    &[
      (
        "c/clash.c",
        "int f_fib__i32(int n) { return n + 100; }\nint c_fib(int n) { return f_fib__i32(n); }\n",
      ),
      (
        "src/main.ds",
        &r#"
extern "c" from "clash" { f theirs(n: i32): i32 = "SYMBOL" }
f fib(n: i32): i32 = if n < 2 { n } else { fib(n - 1) + fib(n - 2) }
for i in 9i32..11i32 { print("${fib(i)} ${theirs(i)}") }
"#
        .replace("SYMBOL", symbol),
      ),
    ],
  );
  let built = |how: compile::Compiler, to: &str| {
    let entry = root.join("src/main.ds");
    let exe = how.compile_to_run(
      entry,
      Some(root.clone()),
      compile::TargetLang::Llvm,
      &dir.path().join(to),
    )?;
    Ok::<_, String>(text(&Command::new(exe).output().unwrap().stdout))
  };
  let parts = built(compile::Compiler::new().with_part_size(20), "parts")?;
  let cache = dir.path().join("cache");
  let units = compile::Compiler::new()
    .with_incremental_from(0)
    .reusing_builds_in(Some(cache.clone()));
  assert_eq!(built(units, "units")?, parts);
  assert!(!cache.join("units").exists(), "it was made in units");
  Ok(parts)
}

/// The program's own functions stay its own, whatever a library calls its: a program that links
/// one isn't made in parts, as the linker sees the names of what goes between them.
#[test]
fn a_librarys_names_dont_clash_with_the_programs() {
  assert_eq!(with_the_same_name("c_fib").unwrap(), "34 109\n55 110\n");
}

/// Binding a C function by a name that's taken says so, rather than call the program's.
#[test]
fn a_c_function_with_the_name_of_the_programs_own() {
  let error = with_the_same_name("f_fib__i32").unwrap_err();
  assert!(
    error.contains("`f_fib__i32` has the name of one the compiled program defines itself"),
    "{}",
    error
  );
}

/// C's layout of a struct, with the padding C puts between fields and a struct inside it,
/// is the one Duckstruct reads and writes: C checks each field it's given, fills one in, and
/// reads the second of an array of them Duckstruct wrote through a `Ptr`.
#[test]
fn a_structs_layout_matches_cs() {
  let dir = tempfile::tempdir().unwrap();
  let root = project(
    dir.path(),
    "[libraries.awkward]\nsources = [\"c/awkward.c\"]\n",
    &[
      (
        "c/awkward.c",
        r#"#include <stdint.h>
#include <stdlib.h>
#include <string.h>
struct inner { uint8_t x; int64_t y; };
struct awkward { char a; double b; int16_t c; struct inner in; uint8_t tag[3]; int32_t d; uint8_t *name; };
static int same(const struct awkward *s) {
  int wrong = 0;
  if (s->a != 'a') wrong |= 1;
  if (s->b != 2.5) wrong |= 2;
  if (s->c != -3) wrong |= 4;
  if (s->in.x != 4 || s->in.y != 5000000000LL) wrong |= 8;
  if (s->tag[0] != 6 || s->tag[1] != 7 || s->tag[2] != 0) wrong |= 16;
  if (s->d != -8) wrong |= 32;
  if (s->name != NULL) wrong |= 64;
  return wrong;
}
int awkward_check(const struct awkward *s) { return same(s); }
int awkward_check_second(const struct awkward *s) { return same(&s[1]) | (sizeof *s == 56 ? 0 : 128); }
void awkward_fill(struct awkward *s) {
  s->a = 'z'; s->b = -0.5; s->c = 300; s->in.x = 255; s->in.y = -1;
  memcpy(s->tag, "ok!", 3); s->d = 123456; s->name = (uint8_t *)"goose";
}
"#,
      ),
      (
        "src/main.ds",
        r#"extern "c" from "awkward" {
  struct Inner { x: u8, y: i64 }
  struct Awkward { a: u8, b: f64, c: i16, inside: Inner, tag: [u8; 3], d: i32, name: Option<Ptr<u8>> }
  f awkward_check(s: Awkward): i32
  f awkward_check_second(s: Ptr<Awkward>): i32
  f awkward_fill(s: out Awkward)
}
extern "c" {
  f calloc(count: u64, size: u64): Ptr<Awkward>
  f free(p: Ptr<Awkward>)
}
let given = Awkward { a: 97, b: 2.5, c: -3, inside: Inner { x: 4, y: 5000000000 }, tag: [6, 7], d: -8, name: Option::None }
print(awkward_check(given))
let filled = awkward_fill()
print(filled.a)
print(filled.b)
print(filled.c)
print(filled.inside)
print(filled.tag.to_bytes().to_text_lossy())
print(filled.d)
print(match filled.name { Option::Some { value } => unsafe { value.text() }, Option::None => "NULL" })
let two = calloc(2, 56)
unsafe { two.offset(1).write(given) }
print(awkward_check_second(two))
print(unsafe { two.offset(1).read() }.tag)
free(two)
"#,
      ),
    ],
  );
  let out = ds(&root, &["run"]);
  assert_eq!(
    text(&out.stdout),
    "0\n122\n-0.5\n300\nInner { x: 255, y: -1 }\nok!\n123456\ngoose\n0\n[6, 7, 0]\n",
    "{}",
    text(&out.stderr)
  );
}

const BELL_C: &str = r#"#include <stdint.h>
#include <stddef.h>
static void (*heard)(void *, int32_t);
static void *heard_data;
void bell_on_ring(void (*listener)(void *, int32_t), void *data) { heard = listener; heard_data = data; }
void bell_ring(int32_t times) { for (int32_t i = 1; i <= times; i++) if (heard) heard(heard_data, i); }
static int32_t (*later)(int32_t);
int32_t bell_apply(int32_t (*apply)(int32_t), int32_t x) { later = apply; return apply(x); }
int32_t bell_apply_again(int32_t x) { return later(x); }
"#;

const BELL_DS: &str = r#"extern "c" from "bell" {
  f bell_on_ring(listener: keep extern f(context, i32), data: context)
  f bell_ring(times: i32)
  f bell_apply(apply: extern f(i32): i32, x: i32): i32
  f bell_apply_again(x: i32): i32
}
"#;

/// A callback C keeps (`keep`) is called after the call that gave it, with what it
/// captured; one C was only lent stops the program when C calls it after.
#[test]
fn a_callback_c_keeps_and_one_it_was_lent() {
  let dir = tempfile::tempdir().unwrap();
  let main = format!(
    "{BELL_DS}{}",
    r#"f listen(name: string) = bell_on_ring(f(n: i32) = print("${name} ${n}"))
listen("ding" + "!")
bell_ring(2)
print("between")
bell_ring(1)
print(bell_apply(f(x: i32) = x * 2, 21))
print(bell_apply_again(5))
"#
  );
  let root = project(
    dir.path(),
    "[libraries.bell]\nsources = [\"c/bell.c\"]\n",
    &[("c/bell.c", BELL_C), ("src/main.ds", &main)],
  );
  let out = ds(&root, &["run"]);
  assert_eq!(
    text(&out.stdout),
    "ding! 1\nding! 2\nbetween\nding! 1\n42\n"
  );
  let stderr = text(&out.stderr);
  assert!(
    stderr.contains(
      "C called the callback given to `bell_apply` as `apply` after the call it was given to returned, or on another thread: declare it `keep` if C keeps it"
    ) && stderr.contains("in bell_apply_again"),
    "{}",
    stderr
  );
  assert_eq!(out.status.code(), Some(1));
}

/// A callback that captures something can't be given without a `context` to carry it.
#[test]
fn a_callback_capturing_without_a_context() {
  let dir = tempfile::tempdir().unwrap();
  let main = format!(
    "{BELL_DS}{}",
    "f times(by: i32) = bell_apply(f(x: i32) = x * by, 2)\nprint(times(3))\n"
  );
  let root = project(
    dir.path(),
    "[libraries.bell]\nsources = [\"c/bell.c\"]\n",
    &[("c/bell.c", BELL_C), ("src/main.ds", &main)],
  );
  let out = ds(&root, &["run"]);
  assert!(
    text(&out.stderr).contains(
      "the function given to `bell_apply` as `apply` captures `by`, which C has nowhere to keep: give it a function that captures nothing, or declare a `context` for C to hand back"
    ),
    "{}",
    text(&out.stderr)
  );
  assert!(!out.status.success());
}

/// A callback C gives a pointer to a C struct: made a value of the struct as C laid it out.
#[test]
fn a_callback_given_a_c_struct() {
  let dir = tempfile::tempdir().unwrap();
  let root = project(
    dir.path(),
    "[libraries.points]\nsources = [\"c/points.c\"]\n",
    &[
      (
        "c/points.c",
        r#"#include <stdint.h>
struct point { int32_t x, y; };
int32_t each_point(int32_t (*visit)(const struct point *), int32_t n) {
  int32_t sum = 0;
  for (int32_t i = 0; i < n; i++) {
    struct point p = {i, i * 10};
    sum += visit(&p);
  }
  return sum;
}
"#,
      ),
      (
        "src/main.ds",
        r#"extern "c" from "points" {
  struct Point { x: i32, y: i32 }
  f each_point(visit: extern f(Point): i32, n: i32): i32
}
print(each_point(f(p: Point): i32 = p.x + p.y, 3))
"#,
      ),
    ],
  );
  let out = ds(&root, &["run"]);
  assert_eq!(text(&out.stdout), "33\n", "{}", text(&out.stderr));
}

/// A table of C function pointers, as ONNX Runtime's API is: read out of the struct C gives,
/// each called through in `unsafe`, with an `out` handle and a `take` through a pointer, and
/// a NULL one as `Option::None`.
#[test]
fn a_table_of_c_function_pointers() {
  let dir = tempfile::tempdir().unwrap();
  let root = project(
    dir.path(),
    "[libraries.calc]\nsources = [\"c/calc.c\"]\n",
    &[("c/calc.c", CALC_C), ("src/main.ds", CALC_DS)],
  );
  let out = ds(&root, &["run"]);
  assert_eq!(
    text(&out.stdout),
    "3\n42\ncalc 1.0\nOption::None\n0\n15\ntrue\n(1, Option::None)\nOption::None\n",
    "{}",
    text(&out.stderr)
  );
}

const CALC_C: &str = r#"#include <stdint.h>
#include <stddef.h>
#include <stdlib.h>
#include <string.h>
typedef struct session { int32_t base; } session;
struct calc_api {
  uint32_t version;
  int32_t (*add)(int32_t, int32_t);
  const char *(*name)(void);
  int32_t (*open)(int32_t base, session **out);
  int32_t (*plus)(const session *, int32_t);
  void (*close)(session *);
  void (*missing)(void);
};
static int32_t add(int32_t a, int32_t b) { return a + b; }
static const char *name(void) { return "calc 1.0"; }
static int32_t open_session(int32_t base, session **out) {
  if (base < 0) return 1;
  *out = malloc(sizeof **out); (*out)->base = base; return 0;
}
static int32_t plus(const session *s, int32_t n) { return s->base + n; }
static void close_session(session *s) { free(s); }
static const struct calc_api api = {3, add, name, open_session, plus, close_session, NULL};
const struct calc_api *calc_get_api(uint32_t version) { return version == 3 ? &api : NULL; }
"#;

const CALC_DS: &str = r#"extern "c" from "calc" {
  type Session
  type Add = f(a: i32, b: i32): i32
  type Name = f(): string
  type Open = f(base: i32, session: out Option<Session>): i32
  type Plus = f(session: Session, n: i32): i32
  type Close = f(session: take Session)
  type Missing = f()
  struct CalcApi { version: u32, add: Add, name: Name, open: Open, plus: Plus, close: Close, missing: Option<Missing> }
  f calc_get_api(version: u32): Option<Ptr<CalcApi>>
}
match calc_get_api(3) {
  Option::Some { value } => {
    let api = unsafe { value.read() }
    print(api.version)
    print(unsafe { api.add.call(40, 2) })
    print(unsafe { api.name.call() })
    print(api.missing)
    let (status, session) = unsafe { api.open.call(10) }
    print(status)
    match session {
      Option::Some { value } => {
        print(unsafe { api.plus.call(value, 5) })
        unsafe { api.close.call(value) }
        print(value.taken())
      },
      Option::None => print("no session"),
    }
    print(unsafe { api.open.call(-1) })
  },
  Option::None => print("no api"),
}
print(calc_get_api(2))
"#;

/// A GUI toolkit's event loop and the task scheduler, sharing the program's one thread
/// (#19): a task pumps the toolkit between the others' turns, so its events reach their
/// listener while the program waits for the network. The request is answered only after
/// the toolkit's third event, which only the pump delivers.
#[test]
fn a_toolkits_events_pumped_while_tasks_wait() {
  let dir = tempfile::tempdir().unwrap();
  let root = project(
    dir.path(),
    "[libraries.toolkit]\nsources = [\"c/toolkit.c\"]\n",
    &[("c/toolkit.c", TOOLKIT_C), ("src/main.ds", TOOLKIT_DS)],
  );
  let out = ds(&root, &["run"]);
  assert_eq!(
    text(&out.stdout),
    "requesting\nclicked 1\nclicked 2\nclicked 3\nanswered after click 3\ntrue\n",
    "{}",
    text(&out.stderr)
  );
}

const TOOLKIT_C: &str = r#"/* A stand-in for a GUI toolkit's event loop: events queued, delivered to a listener when
   the program pumps them, as Qt's processEvents() does. */
#include <stdint.h>
#include <stdbool.h>
static void (*listener)(void *, int32_t);
static void *listener_data;
static int32_t queue[64];
static int32_t head, tail, pumps;
static bool running = true;
void toolkit_on_event(void (*f)(void *, int32_t), void *data) { listener = f; listener_data = data; }
void toolkit_post(int32_t code) { queue[tail++ % 64] = code; }
int32_t toolkit_process_events(void) {
  int32_t n = 0;
  pumps++;
  while (head < tail) { int32_t code = queue[head++ % 64]; if (listener) listener(listener_data, code); n++; }
  return n;
}
void toolkit_quit(void) { running = false; }
bool toolkit_running(void) { return running; }
int32_t toolkit_pumps(void) { return pumps; }
"#;

const TOOLKIT_DS: &str = r#"use net::{ listen }
use http::{ Server, Client, text, Request }
use task::{ channel }
use time::{ sleep }

extern "c" from "toolkit" {
  f toolkit_on_event(listener: keep extern f(context, i32), data: context)
  f toolkit_post(code: i32)
  f toolkit_process_events(): i32
  f toolkit_quit()
  f toolkit_running(): boolean
  f toolkit_pumps(): i32
}

// The toolkit's events, pumped between the other tasks' turns.
f pump() = {
  while toolkit_running() {
    toolkit_process_events()
    sleep(5).await
  }
}

// Events arriving later, as clicks would.
f clicks(codes: [i32]) = {
  for code in codes {
    sleep(20).await
    toolkit_post(code)
  }
}

// What the toolkit's listener sees, and the third click sent on.
f listen_to(clicked: Channel<i32>) = toolkit_on_event(f(code: i32) = {
  print("clicked ${code}")
  if code == 3 { clicked.send(code) }
})

let clicked: Channel<i32> = channel()
listen_to(clicked)
let listener = listen("127.0.0.1:0").await?
let address = listener.address()
// A server that answers once the toolkit has had its third click.
let serving = Server {}
  .get("/wait", f(req: Request) = match clicked.recv().await {
    Option::Some { value } => text(200, "answered after click ${value}"),
    Option::None => text(500, "no click"),
  })
  .listen_on(listener)
let pumping = pump()
let clicking = clicks([1, 2, 3])
// The top level waits here for the network, in the scheduler, while the toolkit is pumped.
print("requesting")
let res = Client { base: "http://" + address }.get("/wait").await?
print(res.body.to_text_lossy())
toolkit_quit()
listener.close()
pumping.await
clicking.await
print(toolkit_pumps() > 3)
"#;

/// Its source is compiled the first time; the next build is the same build, until a header
/// it includes changes.
#[test]
fn a_library_built_from_its_sources() {
  let dir = tempfile::tempdir().unwrap();
  let root = moofile(dir.path());
  let first = ds(&root, &["run"]);
  assert_eq!(
    text(&first.stdout),
    MOOFILE_OUTPUT,
    "{}",
    text(&first.stderr)
  );
  assert_eq!(
    text(&first.stderr),
    "Compiling moofile/moofile.c (library `moofile`)\n"
  );
  let again = ds(&root, &["run"]);
  assert_eq!(text(&again.stdout), MOOFILE_OUTPUT);
  assert_eq!(text(&again.stderr), "");

  let header = root.join("moofile/moofile.h");
  let mut changed = std::fs::read_to_string(&header).unwrap();
  changed.push_str("/* a comment */\n");
  std::fs::write(&header, changed).unwrap();
  let rebuilt = ds(&root, &["run"]);
  assert_eq!(text(&rebuilt.stdout), MOOFILE_OUTPUT);
  assert_eq!(
    text(&rebuilt.stderr),
    "Compiling moofile/moofile.c (library `moofile`)\n"
  );
}

/// The binding's handle, after `close` took it, stops the program rather than reach C.
#[test]
fn a_bindings_handle_used_after_its_closed() {
  let dir = tempfile::tempdir().unwrap();
  let root = moofile(dir.path());
  std::fs::write(
    root.join("src/main.ds"),
    "use moofile::{ open, Documents }\nmatch open(\"ducks\") {\n  Result::Ok { value } => {\n    value.close()\n    print(value.count())\n  },\n  Result::Err { error } => print(error),\n}\n",
  )
  .unwrap();
  let out = ds(&root, &["run"]);
  assert!(!out.status.success());
  assert!(
    text(&out.stderr).contains("a `MooCollection` given to `moo_count` after `moo_close` took it"),
    "{}",
    text(&out.stderr)
  );
}

/// A dependency's `extern` blocks name its own libraries, its paths from its folder.
#[test]
fn a_dependency_brings_its_library() {
  let dir = tempfile::tempdir().unwrap();
  let moofile = moofile(dir.path());
  let root = project(
    dir.path(),
    &format!("[dependencies]\nmoofile = {{ path = \"{}\" }}\n", moofile.display()),
    &[(
      "src/main.ds",
      "use moofile::moofile::{ open, Documents }\nmatch open(\"geese\") {\n  Result::Ok { value } => with let geese = value {\n    geese.insert(\"canada\", \"honk\")\n    print(geese.find(\"canada\"))\n  },\n  Result::Err { error } => print(error),\n}\n",
    )],
  );
  let out = ds(&root, &["run"]);
  assert_eq!(
    text(&out.stdout),
    "Option::Some { value: \"honk\" }\n",
    "{}",
    text(&out.stderr)
  );
}

/// The same library prebuilt: shared, found in a `search` folder (and found there again when
/// the program runs), and as an archive in `objects`.
#[test]
fn a_prebuilt_library() {
  let dir = tempfile::tempdir().unwrap();
  let root = moofile(dir.path());
  let vendor = root.join("vendor");
  std::fs::create_dir_all(&vendor).unwrap();
  let cc = |args: &[&str]| {
    let ok = Command::new("cc")
      .args(args)
      .current_dir(&root)
      .status()
      .unwrap()
      .success();
    assert!(ok, "{:?}", args);
  };
  cc(&[
    "-shared",
    "-fPIC",
    "-DMOO_MAX_KEY=64",
    "moofile/moofile.c",
    "-o",
    "vendor/libmoofile.so",
  ]);
  cc(&[
    "-c",
    "-DMOO_MAX_KEY=64",
    "moofile/moofile.c",
    "-o",
    "vendor/moofile.o",
  ]);
  let archived = Command::new("ar")
    .args(["rcs", "vendor/libmoofile.a", "vendor/moofile.o"])
    .current_dir(&root)
    .status()
    .unwrap();
  assert!(archived.success());
  for table in [
    "lib = \"moofile\"\nsearch = [\"vendor\"]\n",
    "objects = [\"vendor/libmoofile.a\"]\n",
  ] {
    let manifest = root.join("duckstruct.toml");
    let written = std::fs::read_to_string(&manifest).unwrap();
    let at = written.find("[libraries.moofile]").unwrap();
    std::fs::write(
      &manifest,
      format!("{}[libraries.moofile]\n{table}", &written[..at]),
    )
    .unwrap();
    let out = ds(&root, &["run"]);
    assert_eq!(
      text(&out.stdout),
      MOOFILE_OUTPUT,
      "{}{}",
      table,
      text(&out.stderr)
    );
  }
}

/// A C++ source is compiled as C++, and the program links C++'s standard library.
#[test]
fn a_cplusplus_source() {
  let dir = tempfile::tempdir().unwrap();
  let root = project(
    dir.path(),
    "[libraries.shim]\nsources = [\"shim/shim.cpp\"]\n",
    &[
      (
        "shim/shim.cpp",
        "#include <string>\nextern \"C\" long shim_length(const char *text) { return (long)std::string(text).append(\"!\").size(); }\n",
      ),
      (
        "src/main.ds",
        "extern \"c\" from \"shim\" {\n  f shim_length(text: string): i64\n}\nprint(shim_length(\"duck\"))\n",
      ),
    ],
  );
  let out = ds(&root, &["run"]);
  assert_eq!(text(&out.stdout), "5\n", "{}", text(&out.stderr));
}

/// A library found by pkg-config, here the terminfo library where it's installed.
#[test]
fn a_library_found_by_pkg_config() {
  let there = Command::new("pkg-config")
    .args(["--exists", "tinfo"])
    .status()
    .is_ok_and(|s| s.success());
  if !there {
    return;
  }
  let dir = tempfile::tempdir().unwrap();
  let root = project(
    dir.path(),
    "[libraries.terminfo]\npkg-config = \"tinfo\"\n",
    &[(
      "src/main.ds",
      "extern \"c\" from \"terminfo\" {\n  f curses_version(): string\n}\nprint(curses_version().split(\" \")[0])\n",
    )],
  );
  let out = ds(&root, &["run"]);
  assert_eq!(text(&out.stdout), "ncurses\n", "{}", text(&out.stderr));
}

/// What can't be linked is said naming the library, before the link.
#[test]
fn what_cant_be_linked_names_the_library() {
  let dir = tempfile::tempdir().unwrap();
  let main = |library: &str| {
    format!("extern \"c\" from \"{library}\" {{\n  f nothing(): i32\n}}\nprint(nothing())\n")
  };
  let cases = [
    (
      "[libraries.gone]\nlib = \"no_such_library_anywhere\"\n",
      "gone",
      "library `gone`: `lib = \"no_such_library_anywhere\"` isn't found: there's no libno_such_library_anywhere.so or libno_such_library_anywhere.a or where",
    ),
    (
      "[libraries.qt]\npkg-config = \"NoSuchPackageAnywhere\"\n",
      "qt",
      "library `qt`: pkg-config doesn't know `NoSuchPackageAnywhere`",
    ),
    (
      "[libraries.broken]\nsources = [\"broken.c\"]\n",
      "broken",
      "broken.c doesn't compile",
    ),
    (
      "[libraries.prebuilt]\nobjects = [\"vendor/libprebuilt.a\"]\n",
      "prebuilt",
      "library `prebuilt`: there's no object",
    ),
    (
      "[libraries.typo]\nlibs = \"typo\"\n",
      "typo",
      "[libraries.typo]: there's no `libs` in a library's table",
    ),
  ];
  for (i, (libraries, library, said)) in cases.iter().enumerate() {
    let case = dir.path().join(i.to_string());
    let root = project(
      &case,
      libraries,
      &[
        ("src/main.ds", &main(library)),
        ("broken.c", "int nothing(void) { return }\n"),
      ],
    );
    let out = ds(&root, &["run"]);
    assert!(!out.status.success(), "{}", library);
    let stderr = text(&out.stderr);
    assert!(stderr.contains(said), "{}: {}", library, stderr);
    assert!(!stderr.contains("panicked"), "{}", stderr);
  }
}

/// A library that isn't described is the program's mistake, where it's named; a lone file
/// has none to name.
#[test]
fn a_library_that_isnt_described() {
  let dir = tempfile::tempdir().unwrap();
  let main = "extern \"c\" from \"moofile\" {\n  f moo_count(): i64\n}\nprint(moo_count())\n";
  let root = project(dir.path(), "", &[("src/main.ds", main)]);
  let out = ds(&root, &["run"]);
  let stderr = text(&out.stderr);
  assert!(
    stderr.contains("error[ffi::unknown_library]: there's no library `moofile`"),
    "{}",
    stderr
  );
  assert!(stderr.contains("not in the `[libraries]` of"), "{}", stderr);

  std::fs::write(dir.path().join("lone.ds"), main).unwrap();
  let out = ds(dir.path(), &["run", "lone.ds", "--target", "llvm"]);
  let stderr = text(&out.stderr);
  assert!(
    stderr.contains("a file without a duckstruct.toml has no libraries"),
    "{}",
    stderr
  );
}
