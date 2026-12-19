//! Standard library `path` module (`use path`, then `path::join`, `path::parent`,
//! `path::filename`, `path::stem`, `path::extension`, `path::is_absolute`, `path::normalize`,
//! `path::matches`): `/`-separated paths taken apart and put together as text, on both
//! backends (docs/design/paths-and-platform.md). Written in Duckstruct, with no leaves: nothing
//! here reads the disk, so `normalize` takes `a/../b` to `b` even when `a` is a link, and what
//! needs the system (`os::absolute`, `file::glob`) is in the modules that have it.
//!
//! Wildcards, for `matches`: `*` is any run of characters but `/`, `**` as a whole part is any
//! number of parts, `?` is one character but `/`, `[abc]`, `[a-z]` and `[!abc]` are one of (or
//! none of) a set, and `\` makes the character after it plain. A part of a name that starts with
//! `.` fits only a pattern part that starts with `.`, as shells have it.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = r##"
// Whether `p` starts at the root.
pub f is_absolute(p: string): boolean = p.starts_with("/")

// `rest` after `base`, with one `/` between them; `rest` itself when it's absolute (or `base` is
// ""), and `base` when `rest` is "".
pub f join(base: string, rest: string): string =
  if rest.starts_with("/") || base == "" { rest }
  else if rest == "" { base }
  else if base.ends_with("/") { base + rest }
  else { base + "/" + rest }

// `p` without the `/`s at its end.
f __unended(p: string): string = {
  let n = p.length()
  let end = for k in 0..n |0| |at| if p.slice(n - 1 - k, n - k) == "/" { at } else { break n - k }
  p.slice(0, end)
}

// `p` without its last part: "" for a lone name, and "/" for the root or a part just under it.
pub f parent(p: string): string = {
  let t = __unended(p)
  if t == "" { if p == "" { "" } else { "/" } }
  else {
    let at = t.last_index_of("/")
    if at < 0 { "" }
    else {
      let before = __unended(t.slice(0, at))
      if before == "" { "/" } else { before }
    }
  }
}

// The last part of `p`, a `/` at its end aside: "" for the root.
pub f filename(p: string): string = {
  let t = __unended(p)
  t.slice(t.last_index_of("/") + 1)
}

// Where the extension's `.` is in `name`, or -1 when it has none: a name that starts with its
// only `.` (`.bashrc`) has none, and nor has `..`.
f __dot(name: string): number = {
  let at = name.last_index_of(".")
  if at < 1 || name == ".." { 0 - 1 } else { at }
}

// The filename before its extension's `.`.
pub f stem(p: string): string = {
  let name = filename(p)
  let at = __dot(name)
  if at < 0 { name } else { name.slice(0, at) }
}

// The filename after its last `.`, or "" when it has no extension.
pub f extension(p: string): string = {
  let name = filename(p)
  let at = __dot(name)
  if at < 0 { "" } else { name.slice(at + 1) }
}

// `p` without `.` parts, doubled `/`s or a `/` at its end, and with each `..` taking off the
// name before it. A `..` at the start of a relative path stays, and the root's `..` is the root.
// "" is ".".
pub f normalize(p: string): string = {
  let absolute = p.starts_with("/")
  let kept = for part in p.split("/") |[]| |kept|
    if part == "" || part == "." { kept }
    else if part != ".." { kept.push(part) }
    else if kept.length() > 0 && kept[kept.length() - 1] != ".." { kept.slice(0, kept.length() - 1) }
    else if absolute { kept }
    else { kept.push("..") }
  let joined = kept.join("/")
  if absolute { "/" + joined } else if joined == "" { "." } else { joined }
}

// Whether `name` fits the wildcard `pattern`, a part (between `/`s) at a time.
pub f matches(name: string, pattern: string): boolean =
  __fits_parts(name.split("/"), 0, pattern.split("/"), 0)

// Whether the parts of the name from `i` fit those of the pattern from `j`. `**` takes any
// number of them, none hidden.
f __fits_parts(names: [string], i: number, parts: [string], j: number): boolean =
  if j == parts.length() { i == names.length() }
  else if parts[j] == "**" {
    __fits_parts(names, i, parts, j + 1)
      || (i < names.length() && !names[i].starts_with(".") && __fits_parts(names, i + 1, parts, j))
  }
  else if i == names.length() { false }
  else { __fits_part(names[i], parts[j]) && __fits_parts(names, i + 1, parts, j + 1) }

// Whether one part of a name fits one of a pattern: a hidden one only a pattern that starts
// with `.` does.
f __fits_part(name: string, part: string): boolean =
  if name.starts_with(".") && !part.starts_with(".") { false }
  else { __fits(name.chars(), 0, part.chars(), 0) }

// Whether the characters of a name from `i` fit those of a pattern from `j`.
f __fits(cs: [string], i: number, ps: [string], j: number): boolean =
  if j == ps.length() { i == cs.length() }
  else if ps[j] == "*" { __fits(cs, i, ps, j + 1) || (i < cs.length() && __fits(cs, i + 1, ps, j)) }
  else if i == cs.length() { false }
  else if ps[j] == "?" { __fits(cs, i + 1, ps, j + 1) }
  else if ps[j] == "\\" && j + 1 < ps.length() { cs[i] == ps[j + 1] && __fits(cs, i + 1, ps, j + 2) }
  else if ps[j] == "[" && __set_end(ps, j) > 0 {
    let end = __set_end(ps, j)
    let not = ps[j + 1] == "!"
    let start = if not { j + 2 } else { j + 1 }
    __in_set(cs[i], ps, start, end) != not && __fits(cs, i + 1, ps, end + 1)
  }
  else { cs[i] == ps[j] && __fits(cs, i + 1, ps, j + 1) }

// Where the set that starts at `[` (at `j`) ends, its `]`, or -1 when it doesn't. A `]` first in
// it (after a `!`, if that's first) is one of its characters.
f __set_end(ps: [string], j: number): number = {
  let first = if j + 1 < ps.length() && ps[j + 1] == "!" { j + 2 } else { j + 1 }
  for k in (first + 1)..ps.length() |0 - 1| |at| if ps[k] == "]" { break k } else { at }
}

// Whether `c` is one of the set's characters from `k` up to `end`: each one, or a range `a-z`.
f __in_set(c: string, ps: [string], k: number, end: number): boolean =
  if k >= end { false }
  else if k + 2 < end && ps[k + 1] == "-" {
    (c.code() >= ps[k].code() && c.code() <= ps[k + 2].code()) || __in_set(c, ps, k + 3, end)
  }
  else { c == ps[k] || __in_set(c, ps, k + 1, end) }
"##;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "path",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
