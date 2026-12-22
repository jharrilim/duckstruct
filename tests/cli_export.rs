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
    std::fs::write(root.join(path), text).unwrap();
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
