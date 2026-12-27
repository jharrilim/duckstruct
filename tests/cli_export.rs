//! A Duckstruct library C loads (`kind = "library"`, `export f`; docs/design/ffi.md, phase
//! 4): built with its header, called from a C program and from another Duckstruct program,
//! and what isn't one to build.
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

/// A project in `dir/folder`: its manifest's `head` and `[target]` section's `target`, and
/// `files`.
fn project(dir: &Path, folder: &str, head: &str, target: &str, files: &[(&str, &str)]) -> PathBuf {
  let root = dir.join(folder);
  std::fs::create_dir_all(root.join("src")).unwrap();
  std::fs::write(
    root.join("duckstruct.toml"),
    format!("{head}entrypoint = \"src/main.ds\"\n\n[target]\nbackend = \"llvm\"\n{target}"),
  )
  .unwrap();
  for (path, text) in files {
    let path = root.join(path);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, text).unwrap();
  }
  root
}

/// The library `duck` built in `dir`: the folder its `libduck.so` and `duck.h` are in.
fn built_library(dir: &Path) -> PathBuf {
  let root = project(
    dir,
    "duck",
    "name = \"duck\"\n",
    "kind = \"library\"\n",
    &[("src/main.ds", DUCK_DS)],
  );
  let out = ds(&root, &["build", "."]);
  assert!(out.status.success(), "{}", text(&out.stderr));
  root.join("output").join("llvm")
}

const DUCK_DS: &str = r#"use time::{ sleep }

extern "c" {
  struct Point { x: i32, y: i32 }
  type Visit = f(n: i32): i32
}

// Run once, as the library is loaded.
let greeting = "hello, "
print("loaded")

export f duck_version(): u32 = 3
export f duck_sum(a: i32, b: i32): i32 = a + b
export f duck_greeting(name: string): string = greeting + name
export f duck_find(name: string): Option<string> =
  if name == "dot" { Option::Some { value: "Dot the duck" } } else { Option::None }
export f duck_is_long(name: string): boolean = name.length() > 4
export f duck_name_or(name: Option<string>): string = match name {
  Option::Some { value } => value,
  Option::None => "nobody",
}
export f duck_area(p: Point): i32 = p.x * p.y
export f duck_apply(visit: Visit, n: i32): i32 = unsafe { visit.call(n) } + 1
export f duck_bump(counter: Ptr<i32>) = unsafe { counter.write(counter.read() + 1) }

// Awaits: C's call returns once it's done.
export f duck_slow_sum(a: i32, b: i32, ms: u32): Task<i32> {
  sleep(ms).await
  a + b
}

// Not exported: C can't find it.
f duck_hidden(): i32 = 7
print(duck_hidden())
"#;

const USE_C: &str = r#"#define _GNU_SOURCE
#include <dlfcn.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>
#include "duck.h"

static int32_t twice(int32_t n) { return n * 2; }

int main(void) {
  printf("version %u\n", duck_version());
  printf("sum %d\n", duck_sum(40, 2));
  char *greeting = duck_greeting("C");
  printf("%s\n", greeting);
  free(greeting);
  char *found = duck_find("dot");
  char *missing = duck_find("bob");
  printf("%s, %s\n", found, missing ? missing : "NULL");
  free(found);
  printf("long %d %d\n", duck_is_long("duck"), duck_is_long("ducks"));
  char *named = duck_name_or("Dot");
  char *nobody = duck_name_or(NULL);
  printf("%s, %s\n", named, nobody);
  free(named);
  free(nobody);
  struct Point p = {6, 7};
  printf("area %d\n", duck_area(&p));
  printf("apply %d\n", duck_apply(twice, 20));
  int32_t counter = 9;
  duck_bump(&counter);
  duck_bump(&counter);
  printf("bumped %d\n", counter);
  struct timespec a, b;
  clock_gettime(CLOCK_MONOTONIC, &a);
  int32_t slow = duck_slow_sum(1, 2, 30);
  clock_gettime(CLOCK_MONOTONIC, &b);
  long waited = (b.tv_sec - a.tv_sec) * 1000 + (b.tv_nsec - a.tv_nsec) / 1000000;
  printf("slow %d, waited %s\n", slow, waited >= 30 ? "enough" : "too little");
  /* Its own functions and its runtime's are the library's alone. */
  printf("hidden %s\n", dlsym(RTLD_DEFAULT, "ds_ffi_block") || dlsym(RTLD_DEFAULT, "f_duck_hidden") ? "no" : "yes");
  return 0;
}
"#;

/// A C program built with the library's header calls each export: numbers, `boolean`s,
/// strings (copies it frees, and NULL for `None`), a C struct, a C function pointer, a `Ptr`
/// written through, and one that awaits. The library's top level ran as it was loaded, and
/// nothing but its exports can be found in it.
#[test]
fn c_calls_a_duckstruct_library() {
  let dir = tempfile::tempdir().unwrap();
  let built = built_library(dir.path());
  assert!(built.join("libduck.so").is_file() || built.join("libduck.dylib").is_file());
  std::fs::write(dir.path().join("use.c"), USE_C).unwrap();
  let program = dir.path().join("use");
  let compiled = Command::new("cc")
    .args(["-std=c11", "-Wall", "-Wextra", "-Werror", "-I"])
    .arg(&built)
    .arg(dir.path().join("use.c"))
    .arg("-L")
    .arg(&built)
    .arg(format!("-Wl,-rpath,{}", built.display()))
    .args(["-lduck", "-ldl", "-o"])
    .arg(&program)
    .output()
    .unwrap();
  assert!(compiled.status.success(), "{}", text(&compiled.stderr));
  let out = Command::new(&program).output().unwrap();
  assert_eq!(
    text(&out.stdout),
    "loaded\n7\nversion 3\nsum 42\nhello, C\nDot the duck, NULL\nlong 0 1\nDot, nobody\narea 42\napply 41\nbumped 11\nslow 3, waited enough\nhidden yes\n",
    "{}",
    text(&out.stderr)
  );
}

/// A Duckstruct program loads the library with `dlopen` and calls it through function
/// pointers: two runtimes in one process, each its own.
#[test]
fn a_duckstruct_program_loads_a_duckstruct_library() {
  let dir = tempfile::tempdir().unwrap();
  let built = built_library(dir.path());
  let library = ["libduck.so", "libduck.dylib"]
    .iter()
    .map(|f| built.join(f))
    .find(|p| p.is_file())
    .unwrap();
  let main = format!(
    r#"extern "c" {{
  type Library
  type Sum = f(a: i32, b: i32): i32
  type IsLong = f(name: string): boolean
  f dlopen(path: string, flags: i32): Option<Library>
  f sum_in(library: Library, name: string): Option<Sum> = "dlsym"
  f is_long_in(library: Library, name: string): Option<IsLong> = "dlsym"
}}

match dlopen("{}", 2) {{
  Option::Some {{ value }} => {{
    match sum_in(value, "duck_sum") {{
      Option::Some {{ value }} => print(unsafe {{ value.call(2, 3) }}),
      Option::None => print("no duck_sum"),
    }}
    match is_long_in(value, "duck_is_long") {{
      Option::Some {{ value }} => print(unsafe {{ value.call("mallard") }}),
      Option::None => print("no duck_is_long"),
    }}
    print(sum_in(value, "ds_ffi_block"))
  }},
  Option::None => print("no library"),
}}
"#,
    library.display()
  );
  let root = project(dir.path(), "app", "", "", &[("src/main.ds", &main)]);
  let out = ds(&root, &["run"]);
  assert_eq!(
    text(&out.stdout),
    "loaded\n7\n5\ntrue\nOption::None\n",
    "{}",
    text(&out.stderr)
  );
}

/// A library isn't run, and its top level, run as it's loaded, can't await.
#[test]
fn what_a_library_cant_do() {
  let dir = tempfile::tempdir().unwrap();
  let root = project(
    dir.path(),
    "lib",
    "name = \"waits\"\n",
    "kind = \"library\"\n",
    &[(
      "src/main.ds",
      "use time::{ sleep }\n\nsleep(1).await\n\nexport f waits_one(): i32 = 1\n",
    )],
  );
  let out = ds(&root, &["run"]);
  assert!(!out.status.success());
  assert!(
    text(&out.stderr).contains("this project is a library"),
    "{}",
    text(&out.stderr)
  );
  let out = ds(&root, &["build", "."]);
  assert!(!out.status.success());
  assert!(
    text(&out.stderr).contains("a library's top level awaits"),
    "{}",
    text(&out.stderr)
  );
}

const STORE_DS: &str = r#"struct Store { path: string, rows: [string] }

export type store_db = Store

export f store_open(path: string, db: out Option<Store>): i32 =
  if path.length() == 0 {
    (1, Option::None)
  } else {
    (0, Option::Some { value: Store { path, rows: ["a", "b"] } })
  }

export f store_new(path: string): Store = Store { path, rows: [] }
export f store_find(path: string): Option<Store> =
  if path == "none" { Option::None } else { Option::Some { value: Store { path, rows: ["x"] } } }
export f store_count(db: Store): i32 = db.rows.length()
export f store_path(db: Option<Store>): string = match db {
  Option::Some { value } => value.path,
  Option::None => "(none)",
}
export f store_parts(db: Store, first: out string, count: out i32) = (db.rows[0], db.rows.length())
"#;

const STORE_C: &str = r#"#include <stdio.h>
#include <stdlib.h>
#include "store.h"
int main(void) {
  store_db *db = NULL;
  int32_t status = store_open("ducks.db", &db);
  printf("open %d, %s, rows %d\n", status, db ? "a store" : "NULL", store_count(db));
  char *path = store_path(db);
  printf("path %s\n", path);
  free(path);
  char *none = store_path(NULL);
  printf("none %s\n", none);
  free(none);
  char *first = NULL;
  int32_t count = 0;
  store_parts(db, &first, &count);
  printf("parts %s %d\n", first, count);
  free(first);
  store_parts(db, NULL, &count);
  store_db *failed = (store_db *)1;
  status = store_open("", &failed);
  printf("failed %d, %s\n", status, failed ? "a store" : "NULL");
  status = store_open("other.db", NULL);
  printf("unwanted %d\n", status);
  store_db *made = store_new("new.db");
  printf("new rows %d\n", store_count(made));
  store_db *found = store_find("found.db");
  store_db *missing = store_find("none");
  printf("found %s, missing %s\n", found ? "a store" : "NULL", missing ? "a store" : "NULL");
  store_db_free(db);
  store_db_free(made);
  store_db_free(found);
  store_db_free(NULL);
  return 0;
}
"#;

/// The library `store` of `files`, built in `dir` with the memory report on, which it
/// gives as it's unloaded: the folder its `libstore.so` and `store.h` are in.
fn built_store(dir: &Path, files: &[(&str, &str)]) -> PathBuf {
  built_named(dir, "store", files)
}

/// The library `name` of `files`, as [`built_store`] builds `store`.
fn built_named(dir: &Path, name: &str, files: &[(&str, &str)]) -> PathBuf {
  let root = project(
    dir,
    name,
    &format!("name = \"{}\"\n", name),
    "kind = \"library\"\n",
    files,
  );
  // For every test that builds one in this process, on several threads at once: so set once, and
  // not a folder of `dir`, which is gone when its own test ends.
  static CACHE: std::sync::Once = std::sync::Once::new();
  CACHE.call_once(|| {
    std::env::set_var(
      "DUCKSTRUCT_CACHE",
      Path::new(env!("CARGO_TARGET_TMPDIR")).join("duckstruct-cache"),
    )
  });
  compile::Compiler::new()
    .with_memory_report(true)
    .compile_file(
      root.join("src/main.ds"),
      Some(root.clone()),
      compile::TargetLang::Llvm,
    )
    .unwrap();
  root.join("output").join("llvm")
}

/// The C program `c` built in `dir` against the library in `built`, and run.
fn run_c(dir: &Path, built: &Path, name: &str, c: &str) -> Output {
  run_c_with(dir, built, built, "store", name, c)
}

/// [`run_c`], for the library `library`, its header found in `headers`.
fn run_c_with(
  dir: &Path,
  built: &Path,
  headers: &Path,
  library: &str,
  name: &str,
  c: &str,
) -> Output {
  let source = dir.join(format!("{}.c", name));
  std::fs::write(&source, c).unwrap();
  let program = dir.join(name);
  let compiled = Command::new("cc")
    .args(["-std=c11", "-Wall", "-Wextra", "-Werror", "-pthread", "-I"])
    .arg(headers)
    .arg(&source)
    .arg("-L")
    .arg(built)
    .arg(format!("-Wl,-rpath,{}", built.display()))
    .arg(format!("-l{}", library))
    .arg("-o")
    .arg(&program)
    .output()
    .unwrap();
  assert!(compiled.status.success(), "{}", text(&compiled.stderr));
  Command::new(&program).output().unwrap()
}

/// A library is linked with C of the runtime's, whatever it exports, and has all that uses: with functions that are
/// only given and give numbers, or that give a string and are given none. The linker says so of a program that uses
/// the library, where `dlopen` wouldn't till it's called.
#[test]
fn a_library_has_all_that_it_uses() {
  let dir = tempfile::tempdir().unwrap();
  let libraries = [
    (
      "numbers",
      "export f doubled(n: i32): i32 = n * 2",
      r#"printf("%d\n", doubled(21));"#,
      "42\n",
    ),
    (
      "named",
      r#"export f name(n: i32): string = "n" + n"#,
      r#"char *s = name(7); printf("%s\n", s); free(s);"#,
      "n7\n",
    ),
  ];
  for (library, source, uses, prints) in libraries {
    let built = built_named(dir.path(), library, &[("src/main.ds", source)]);
    let c = format!(
      "#include <stdio.h>\n#include <stdlib.h>\n#include \"{library}.h\"\nint main(void) {{ {uses} return 0; }}\n"
    );
    let program = format!("use_{library}");
    let out = run_c_with(dir.path(), &built, &built, library, &program, &c);
    assert!(out.status.success(), "{}", text(&out.stderr));
    assert_eq!(text(&out.stdout), prints);
  }
}

/// C holds Duckstruct values as handles, given by results and `out`s, given back, and let
/// go of with the type's `_free`: nothing's left when the library is unloaded. An `out`
/// C passes NULL for isn't written, and what it would have been is let go of.
#[test]
fn c_holds_duckstruct_values() {
  let dir = tempfile::tempdir().unwrap();
  let built = built_store(dir.path(), &[("src/main.ds", STORE_DS)]);
  let header = std::fs::read_to_string(built.join("store.h")).unwrap();
  for line in [
    "typedef struct store_db store_db;",
    "void store_db_free(store_db *value);",
    "int32_t store_open(const char *path, store_db **db);",
    "void store_parts(const store_db *db, char **first, int32_t *count);",
  ] {
    assert!(header.contains(line), "{}", header);
  }
  let out = run_c(dir.path(), &built, "use", STORE_C);
  assert_eq!(
    text(&out.stdout),
    "open 0, a store, rows 2\npath ducks.db\nnone (none)\nparts a 2\nfailed 1, NULL\nunwanted 0\nnew rows 0\nfound a store, missing NULL\n",
    "{}",
    text(&out.stderr)
  );
  assert!(
    text(&out.stderr).contains("ds-memory: live=0 "),
    "{}",
    text(&out.stderr)
  );
  // One C doesn't let go of is still there.
  let out = run_c(
    dir.path(),
    &built,
    "leaks",
    &STORE_C.replace("  store_db_free(made);\n", ""),
  );
  let report = text(&out.stderr);
  assert!(
    report.contains("ds-memory: live=") && !report.contains("ds-memory: live=0 "),
    "{}",
    report
  );
}

/// The entry file of a library whose exports are in its modules too (docs/design/ffi.md,
/// phase 4c).
const SPLIT_MAIN: &str = r#"use store::db::{ Store, open }
use store::geo

export f store_version(): i32 = 3

export f store_open(path: string, db: out Option<Store>): i32 = match open(path) {
  Option::Some { value } => (0, Option::Some { value }),
  Option::None => (1, Option::None),
}
"#;

const SPLIT_DB: &str = r#"pub struct Store { path: string, rows: [string] }

export type store_db = Store

pub f open(path: string): Option<Store> =
  if path.length() == 0 {
    Option::None
  } else {
    Option::Some { value: Store { path, rows: ["a", "b"] } }
  }

export f store_count(db: Store): i32 = db.rows.length()

export f store_path(db: Store): string = db.path
"#;

const SPLIT_GEO: &str = r#"extern "c" {
  struct Point { x: i32, y: i32 }
}

export f geo_sum(p: Point): i32 = p.x + p.y
"#;

const SPLIT_C: &str = r#"#include <stdio.h>
#include <stdlib.h>
#include "store.h"

int main(void) {
  store_db *db = NULL;
  int status = store_open("ducks.db", &db);
  char *path = store_path(db);
  printf("version %d, open %d, rows %d, path %s\n", store_version(), status, store_count(db), path);
  free(path);
  store_db_free(db);
  status = store_open("", &db);
  printf("failed %d, %s\n", status, db ? "a store" : "NULL");
  struct Point p = { 2, 3 };
  printf("sum %d\n", geo_sum(&p));
  return 0;
}
"#;

/// A library's modules export as its entry file does: C calls each module's functions and
/// holds its types, which the entry file's exports give it too. Nothing calls `geo_sum` in
/// Duckstruct, and it's there all the same. The header declares each file's exports under
/// it.
#[test]
fn c_calls_a_library_split_into_modules() {
  let dir = tempfile::tempdir().unwrap();
  let built = built_store(
    dir.path(),
    &[
      ("src/main.ds", SPLIT_MAIN),
      ("src/store/db.ds", SPLIT_DB),
      ("src/store/geo.ds", SPLIT_GEO),
    ],
  );
  let header = std::fs::read_to_string(built.join("store.h")).unwrap();
  let entry = header.find("/* From the entry file. */").expect(&header);
  let db = header.find("/* From src/store/db.ds. */").expect(&header);
  let geo = header.find("/* From src/store/geo.ds. */").expect(&header);
  for (line, after) in [
    (
      "int32_t store_open(const char *path, store_db **db);",
      entry,
    ),
    ("int32_t store_count(const store_db *db);", db),
    ("int32_t geo_sum(const struct Point *p);", geo),
  ] {
    let at = header.find(line).expect(&header);
    assert!(at > after, "{}", header);
  }
  assert!(
    header.contains("/* A Duckstruct `Store`, held until")
      && header.contains("struct Point {\n  int32_t x;"),
    "{}",
    header
  );
  let out = run_c(dir.path(), &built, "split", SPLIT_C);
  assert_eq!(
    text(&out.stdout),
    "version 3, open 0, rows 2, path ducks.db\nfailed 1, NULL\nsum 5\n",
    "{}",
    text(&out.stderr)
  );
  assert!(
    text(&out.stderr).contains("ds-memory: live=0 "),
    "{}",
    text(&out.stderr)
  );
}

/// Exports taking and giving bytes (docs/design/ffi.md, phase 4d).
const BLOB_DS: &str = r#"export f blob_sum(data: bytes): i32 = data.length()

export f blob_echo(data: bytes): bytes = data

export f blob_maybe(data: Option<bytes>): i32 = match data {
  Option::Some { value } => value.length(),
  Option::None => -1,
}

export f blob_pick(n: i32): Option<bytes> = if n == 0 { Option::None } else { Option::Some { value: "duck".to_bytes() } }

export f blob_split(data: bytes, head: out bytes): i32 = (data.length(), data.slice(0, 1))
"#;

const BLOB_C: &str = r#"#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "store.h"

int main(void) {
  const uint8_t data[] = {1, 0, 2, 0, 3};
  printf("sum %d, empty %d\n", blob_sum(data, 5), blob_sum(NULL, 0));
  size_t n = 99;
  uint8_t *echo = blob_echo(data, 5, &n);
  printf("echo %zu: %d %d %d %d %d, same %d\n", n, echo[0], echo[1], echo[2], echo[3], echo[4], memcmp(echo, data, 5) == 0);
  free(echo);
  n = 99;
  uint8_t *none = blob_echo(NULL, 0, &n);
  printf("echo of none %zu, %s\n", n, none ? "not NULL" : "NULL");
  free(none);
  free(blob_echo(data, 2, NULL));
  printf("maybe %d %d %d\n", blob_maybe(data, 3), blob_maybe(NULL, 4), blob_maybe(data, 0));
  n = 99;
  uint8_t *picked = blob_pick(0, &n);
  printf("pick 0: %s %zu\n", picked ? "bytes" : "NULL", n);
  picked = blob_pick(1, &n);
  printf("pick 1: %.*s %zu\n", (int)n, (const char *)picked, n);
  free(picked);
  uint8_t *head = NULL;
  size_t head_len = 0;
  int got = blob_split(data + 2, 3, &head, &head_len);
  printf("split %d, head %zu: %d\n", got, head_len, head[0]);
  free(head);
  printf("split unwanted %d\n", blob_split(data, 4, NULL, NULL));
  return 0;
}
"#;

/// Bytes cross an export as a pointer and a length, copied each way: in, NULL with a length
/// of 0 is none, and `None` for an `Option`; out, a copy C frees and its length, written
/// where C says unless that's NULL. Zero bytes are bytes like any other. Nothing's left
/// when the library is unloaded. NULL with a length that isn't 0 stops the program.
#[test]
fn bytes_cross_an_export() {
  let dir = tempfile::tempdir().unwrap();
  let built = built_store(dir.path(), &[("src/main.ds", BLOB_DS)]);
  let header = std::fs::read_to_string(built.join("store.h")).unwrap();
  for line in [
    "#include <stddef.h>",
    "int32_t blob_sum(const uint8_t *data, size_t data_len);",
    "uint8_t *blob_echo(const uint8_t *data, size_t data_len, size_t *result_len);",
    "int32_t blob_split(const uint8_t *data, size_t data_len, uint8_t **head, size_t *head_len);",
    "/* Gives a copy the caller frees with `free`, or NULL, and sets `result_len` to how many bytes it has. */",
  ] {
    assert!(header.contains(line), "{}", header);
  }
  let out = run_c(dir.path(), &built, "blob", BLOB_C);
  assert_eq!(
    text(&out.stdout),
    "sum 5, empty 0\n\
     echo 5: 1 0 2 0 3, same 1\n\
     echo of none 0, not NULL\n\
     maybe 3 -1 0\n\
     pick 0: NULL 0\n\
     pick 1: duck 4\n\
     split 3, head 1: 2\n\
     split unwanted 4\n",
    "{}",
    text(&out.stderr)
  );
  assert!(
    text(&out.stderr).contains("ds-memory: live=0 "),
    "{}",
    text(&out.stderr)
  );
  let out = run_c(
    dir.path(),
    &built,
    "null",
    "#include \"store.h\"\nint main(void) { return blob_sum(NULL, 3); }\n",
  );
  assert!(!out.status.success());
  assert!(
    text(&out.stderr)
      .contains("C gave `blob_sum` NULL for its parameter `data`, with a length that isn't 0"),
    "{}",
    text(&out.stderr)
  );
}

/// A library C calls from several threads at once (docs/design/ffi.md, exports from
/// threads).
const THREADS_DS: &str = r#"extern "c" {
  type Again = f(n: i32): i32
}

struct Tally { name: string, words: [string] }

export type tally = Tally

// Shared by every call, from whichever thread: its count changes as each reads it.
let greeting = "hello, "
let counter = Buffer::filled(0i64, 1)

export f tally_new(name: string): Tally = Tally { name: greeting + name, words: [] }

export f tally_add(t: Tally, word: string): Tally = Tally { name: t.name, words: t.words.push(word) }

export f tally_count(t: Tally): i32 = t.words.length()

export f tally_name(t: Tally): string = t.name

export f tally_bump(): i64 {
  let now = match counter.get(0) {
    Option::Some { value } => value + 1,
    Option::None => 0,
  }
  counter.set(0, now)
  now
}

export f tally_total(): i64 = match counter.get(0) {
  Option::Some { value } => value,
  Option::None => -1,
}

// C called back, which may call the library again on this thread.
export f tally_again(again: Again, n: i32): i32 = unsafe { again.call(n) } + 1
"#;

const THREADS_C: &str = r#"#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "store.h"

enum { THREADS = 8, ROUNDS = 2000 };

static int32_t again(int32_t n) { return (int32_t)tally_bump() * 0 + n; }

static void *work(void *arg) {
  (void)arg;
  long bad = 0;
  for (int i = 0; i < ROUNDS; i++) {
    tally *t = tally_new("duck");
    tally *more = tally_add(t, "quack");
    char *name = tally_name(more);
    if (tally_count(more) != 1 || strcmp(name, "hello, duck") != 0) bad++;
    free(name);
    tally_free(t);
    tally_free(more);
    tally_bump();
    if (i % 100 == 0 && tally_again(again, 4) != 5) bad++;
  }
  return (void *)bad;
}

int main(void) {
  pthread_t threads[THREADS];
  for (int i = 0; i < THREADS; i++) pthread_create(&threads[i], NULL, work, NULL);
  long bad = 0;
  for (int i = 0; i < THREADS; i++) {
    void *got;
    pthread_join(threads[i], &got);
    bad += (long)got;
  }
  printf("total %lld, wrong %ld\n", (long long)tally_total(), bad);
  return 0;
}
"#;

/// C calls a library from 8 threads at once: making, reading and letting go of handles,
/// and reading a global string, whose count each read changes. Each also bumps a counter
/// the library keeps, and now and then calls an export that calls C back, which calls the
/// library again on that thread. One thread at a time runs the library's code, so no bump
/// is lost (without the lock, hundreds were, each run), no count is torn, and nothing's
/// left when it's unloaded.
#[test]
fn c_calls_a_library_from_threads() {
  let dir = tempfile::tempdir().unwrap();
  let built = built_store(dir.path(), &[("src/main.ds", THREADS_DS)]);
  let out = run_c(dir.path(), &built, "threads", THREADS_C);
  assert_eq!(
    text(&out.stdout),
    "total 16160, wrong 0\n",
    "{}",
    text(&out.stderr)
  );
  assert!(
    text(&out.stderr).contains("ds-memory: live=0 "),
    "{}",
    text(&out.stderr)
  );
}

/// A library standing behind a C interface someone else wrote (MooFile's, #25): C lets go
/// of each handle through an export that takes it, and of the library's strings through
/// one that takes a `string`.
const MOOFILE_DS: &str = r#"// The shape of MooFile's C interface (bindings/c/include/moofile.h), stood behind by
// Duckstruct: documents as JSON text, errors through `err_out`.
extern "c" {}

struct Collection { path: string, next: Buffer<i64> }
struct Cursor { docs: [string], at: Buffer<i64> }

export type MooFileCollection = Collection
export type MooFileCursor = Cursor

f count(b: Buffer<i64>): i64 = match b.get(0) {
  Option::Some { value } => value,
  Option::None => 0,
}

export f moofile_open(path: string, config_json: string, err_out: out Option<string>): Option<Collection> =
  if path.length() == 0 {
    (Option::None, Option::Some { value: "no path" })
  } else {
    (Option::Some { value: Collection { path, next: Buffer::filled(0i64, 1) } }, Option::None)
  }

export f moofile_insert(db: Collection, doc_json: string, err_out: out Option<string>): Option<string> =
  if doc_json.length() == 0 {
    (Option::None, Option::Some { value: "empty document" })
  } else {
    let id = count(db.next) + 1
    db.next.set(0, id)
    (Option::Some { value: "{\"_id\": ${id}}" }, Option::None)
  }

export f moofile_find(db: Collection, filter_json: string, err_out: out Option<string>): Option<Cursor> =
  (Option::Some { value: Cursor { docs: ["{\"n\": 1}", "{\"n\": 2}"], at: Buffer::filled(0i64, 1) } }, Option::None)

export f moofile_cursor_next(c: Cursor, err_out: out Option<string>): Option<string> {
  let at = count(c.at)
  c.at.set(0, at + 1)
  match c.docs.get(at as i32) {
    Option::Some { value } => (Option::Some { value }, Option::None),
    Option::None => (Option::None, Option::None),
  }
}

export f moofile_cursor_free(c: take Option<Cursor>) {}

export f moofile_close(db: take Collection, err_out: out Option<string>): i32 =
  if db.path == "busy" { (1, Option::Some { value: "still busy" }) } else { (0, Option::None) }

export f moofile_free_string(s: take Option<string>) {}
"#;

/// MooFile's own header, as `bindings/c/include/moofile.h` declares it.
const MOOFILE_H: &str = r#"/* MooFile's C interface, as bindings/c/include/moofile.h declares it. */
#ifndef MOOFILE_H
#define MOOFILE_H
typedef struct MooFileCollection MooFileCollection;
typedef struct MooFileCursor MooFileCursor;
MooFileCollection* moofile_open(const char* path, const char* config_json, char** err_out);
char*  moofile_insert(MooFileCollection*, const char* doc_json, char** err_out);
MooFileCursor* moofile_find(MooFileCollection*, const char* filter_json, char** err_out);
char*  moofile_cursor_next(MooFileCursor*, char** err_out);
void   moofile_cursor_free(MooFileCursor*);
int    moofile_close(MooFileCollection*, char** err_out);
void   moofile_free_string(char* s);
#endif
"#;

const MOOFILE_C: &str = r#"#include <stdio.h>
#include "moofile.h"

int main(void) {
  char *err = NULL;
  MooFileCollection *none = moofile_open("", "{}", &err);
  printf("open \"\": %s, %s\n", none ? "a collection" : "NULL", err);
  moofile_free_string(err);
  err = NULL;
  MooFileCollection *db = moofile_open("ducks.moo", "{}", &err);
  printf("open: %s, %s\n", db ? "a collection" : "NULL", err ? err : "no error");
  for (int i = 0; i < 2; i++) {
    char *id = moofile_insert(db, "{\"name\": \"dot\"}", &err);
    printf("insert: %s\n", id);
    moofile_free_string(id);
  }
  char *bad = moofile_insert(db, "", &err);
  printf("insert \"\": %s, %s\n", bad ? bad : "NULL", err);
  moofile_free_string(err);
  err = NULL;
  MooFileCursor *c = moofile_find(db, "{}", &err);
  char *doc;
  while ((doc = moofile_cursor_next(c, &err))) {
    printf("next: %s\n", doc);
    moofile_free_string(doc);
  }
  printf("end: %s\n", err ? err : "no error");
  moofile_cursor_free(c);
  moofile_cursor_free(NULL);
  moofile_free_string(NULL);
  int closed = moofile_close(db, &err);
  printf("close: %d, %s\n", closed, err ? err : "no error");
  MooFileCollection *busy = moofile_open("busy", "{}", NULL);
  closed = moofile_close(busy, &err);
  printf("close busy: %d, %s\n", closed, err);
  moofile_free_string(err);
  return 0;
}
"#;

/// A library can stand behind a C interface it didn't write: its exports are MooFile's
/// functions, with no `_free` of its own, and a C program written against MooFile's header
/// runs against it. Handles taken back are let go of, strings given back freed, and
/// nothing's left when it's unloaded; leaving a cursor shows.
#[test]
fn a_library_stands_behind_a_header_it_didnt_write() {
  let dir = tempfile::tempdir().unwrap();
  let built = built_named(dir.path(), "moofile", &[("src/main.ds", MOOFILE_DS)]);
  let header = std::fs::read_to_string(built.join("moofile.h")).unwrap();
  for line in [
    "void moofile_cursor_free(MooFileCursor *c);",
    "int32_t moofile_close(MooFileCollection *db, char **err_out);",
    "void moofile_free_string(char *s);",
    "/* Gives a copy the caller frees with `moofile_free_string`, or NULL.",
  ] {
    assert!(header.contains(line), "{}", header);
  }
  assert!(
    !header.contains("MooFileCollection_free") && !header.contains("MooFileCursor_free"),
    "{}",
    header
  );
  // What it exports is MooFile's, and no more.
  let symbols = Command::new("nm")
    .args(["-D", "--defined-only"])
    .arg(built.join("libmoofile.so"))
    .output()
    .unwrap();
  let mut exported: Vec<String> = text(&symbols.stdout)
    .lines()
    .filter(|l| l.contains(" T "))
    .filter_map(|l| l.split_whitespace().last().map(str::to_string))
    .collect();
  exported.sort();
  assert_eq!(
    exported,
    [
      "moofile_close",
      "moofile_cursor_free",
      "moofile_cursor_next",
      "moofile_find",
      "moofile_free_string",
      "moofile_insert",
      "moofile_open",
    ]
  );
  let theirs = dir.path().join("theirs");
  std::fs::create_dir_all(&theirs).unwrap();
  std::fs::write(theirs.join("moofile.h"), MOOFILE_H).unwrap();
  let out = run_c_with(dir.path(), &built, &theirs, "moofile", "moo", MOOFILE_C);
  assert_eq!(
    text(&out.stdout),
    "open \"\": NULL, no path\n\
     open: a collection, no error\n\
     insert: {\"_id\": 1}\n\
     insert: {\"_id\": 2}\n\
     insert \"\": NULL, empty document\n\
     next: {\"n\": 1}\n\
     next: {\"n\": 2}\n\
     end: no error\n\
     close: 0, no error\n\
     close busy: 1, still busy\n",
    "{}",
    text(&out.stderr)
  );
  assert!(
    text(&out.stderr).contains("ds-memory: live=0 "),
    "{}",
    text(&out.stderr)
  );
  let out = run_c_with(
    dir.path(),
    &built,
    &theirs,
    "moofile",
    "kept",
    &MOOFILE_C.replace("  moofile_cursor_free(c);\n", ""),
  );
  let report = text(&out.stderr);
  assert!(
    report.contains("ds-memory: live=") && !report.contains("ds-memory: live=0 "),
    "{}",
    report
  );
}
