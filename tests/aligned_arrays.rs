//! What a large array holds starts at a cache line (docs/design/aligned-arrays.md): seen by C, which
//! is given where that is. And what's in one that grows stays the same, wherever `malloc` puts it.
#![cfg(all(feature = "llvm", target_os = "linux", target_env = "gnu"))]

use std::process::Command;

/// Arrays, a string and a map made, copied and grown, around the size that the runtime's pool gives, 1,024 bytes
/// with the header's 24, and well past it.
const MAIN_DS: &str = r#"use os::{ args }

extern "c" from "places" {
  f into_a_line(xs: [i64]): i32
}

f made(n: i32): [i64] = for i in 0..n { i as i64 * 3 }
f pushed(n: i32): [i64] {
  let none: [i64] = []
  for i in 0..n |none| |xs| xs.push(i as i64 * 3)
}
// Two at a time, so that neither can grow where it is.
struct Two { a: [i64], b: [i64] }
f two(n: i32): Two = for i in 0..n |Two { a: [], b: [] }| |t| {
  Two { a: t.a.push(i as i64 * 3), b: t.b.push(i as i64) }
}
f total(xs: [i64]): i64 = for x in xs |0i64| |all| all + x

// (What's given isn't known while compiling.)
let more = args().length() as i32
for n in [125, 126, 127, 128, 200, 1000, 5000, 70000, 600000] {
  let n = n + more
  let all = [made(n), pushed(n), two(n).a, two(n).b, made(n).set(3, 9i64), pushed(n + 1).slice(0, n)]
  print("${n}: ${(for xs in all { "${into_a_line(xs)}" }).join(" ")}, ${(for xs in all { "${total(xs)}" }).join(" ")}")
}
let text = for i in 0..9000 + more |""| |s| s + "${i % 10}"
let map = for i in 0..3000 + more |[:]| |m| m.set(i, i as i64)
let values = map.values()
let grown = values.push(1i64)
print("${text.length()} ${text.slice(8990, 9000)} ${map.length()} ${into_a_line(values)} ${total(values)} ${into_a_line(grown)} ${total(grown)}")
"#;

/// Where an array's numbers are, and a `malloc` in place of the C library's that gives each block another place in
/// a cache line, has `realloc` always move one, and writes over what's freed.
const PLACES_C: &str = r#"#include <errno.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

int32_t into_a_line(const int64_t *xs) { return (int32_t)((uintptr_t)xs % 64); }

#ifdef AWKWARD
extern void *__libc_malloc(size_t);
extern void __libc_free(void *);

struct before { char *start; size_t size, magic, unused; };
#define MAGIC 0x6177b7a4d

static void *give(size_t size, size_t align, size_t past) {
  char *start = __libc_malloc(size + align + sizeof(struct before));
  if (!start) return NULL;
  uintptr_t at = (uintptr_t)start + sizeof(struct before);
  at += (past - at) & (align - 1);
  ((struct before *)at)[-1] = (struct before){start, size, MAGIC, 0};
  memset((void *)at, 0xaa, size);
  return (void *)at;
}
void *malloc(size_t size) {
  static _Atomic size_t given;
  return give(size, 64, 16 * (given++ * 7 % 4));
}
void free(void *p) {
  if (!p) return;
  struct before b = ((struct before *)p)[-1];
  if (b.magic != MAGIC) abort();
  memset(p, 0xdd, b.size);
  ((struct before *)p)[-1].magic = 0;
  __libc_free(b.start);
}
void *calloc(size_t n, size_t size) {
  void *p = malloc(n * size);
  return p ? memset(p, 0, n * size) : NULL;
}
void *realloc(void *p, size_t size) {
  void *to = malloc(size);
  if (!p || !to) return to;
  struct before b = ((struct before *)p)[-1];
  if (b.magic != MAGIC) abort();
  memcpy(to, p, b.size < size ? b.size : size);
  free(p);
  return to;
}
void *aligned_alloc(size_t align, size_t size) { return give(size, align < 16 ? 16 : align, 0); }
void *memalign(size_t align, size_t size) { return aligned_alloc(align, size); }
int posix_memalign(void **to, size_t align, size_t size) {
  *to = aligned_alloc(align, size);
  return *to ? 0 : ENOMEM;
}
#endif
"#;

/// What the program prints with this C, which has the awkward `malloc` or doesn't.
fn prints(awkward: bool) -> String {
  let dir = tempfile::tempdir().unwrap();
  let root = dir.path();
  std::fs::create_dir(root.join("src")).unwrap();
  std::fs::write(root.join("src/main.ds"), MAIN_DS).unwrap();
  std::fs::write(root.join("places.c"), PLACES_C).unwrap();
  let defines = if awkward { "\"AWKWARD\"" } else { "" };
  let manifest = format!("entrypoint = \"src/main.ds\"\nname = \"places\"\noutput = \"output\"\n\n[target]\nbackend = \"llvm\"\nlink = true\n\n[libraries.places]\nsources = [\"places.c\"]\ndefines = [{defines}]\n");
  std::fs::write(root.join("duckstruct.toml"), manifest).unwrap();
  let built = Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(["compile", "."])
    .current_dir(root)
    .env("DUCKSTRUCT_CACHE", root.join("cache"))
    .output()
    .unwrap();
  let said = String::from_utf8_lossy(&built.stderr);
  assert!(built.status.success(), "{}", said);
  let ran = Command::new(root.join("output/llvm/places"))
    .output()
    .unwrap();
  let said = String::from_utf8_lossy(&ran.stderr);
  assert!(ran.status.success(), "{:?}: {}", ran.status, said);
  String::from_utf8(ran.stdout).unwrap()
}

/// What it's to print: each array's place in a line, which is 0 but for those of the pool's, and its total.
fn expected() -> String {
  let mut out = String::new();
  for n in [125, 126, 127, 128, 200, 1000, 5000, 70000, 600000i64] {
    let ones = n * (n - 1) / 2;
    let threes = 3 * ones;
    let places = ["0"; 6].join(" ");
    out += &format!("{n}: {places}, {threes} {threes} {threes} {ones} {threes} {threes}\n");
  }
  let values = 3000 * 2999 / 2;
  out + &format!("9000 0123456789 3000 0 {values} 0 {}\n", values + 1)
}

#[test]
fn large_arrays_start_at_a_cache_line() {
  let (all, printed) = (expected(), prints(false));
  // (The first is of 1,024 bytes, which are the pool's: only its totals.)
  let totals = |s: &str| s.split_once(", ").map(|(_, t)| t.to_string());
  let first = |s: &str| totals(s.lines().next().unwrap());
  assert_eq!(first(&printed), first(&all));
  let rest = |s: &str| s.lines().skip(1).collect::<Vec<_>>().join("\n");
  assert_eq!(rest(&printed), rest(&all));
  // With each block of `malloc`'s somewhere else in a line.
  assert_eq!(rest(&prints(true)), rest(&all));
}
