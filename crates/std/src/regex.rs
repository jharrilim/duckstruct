//! Standard library `regex` module (`use regex::{ Regex, Match, RegexError }`): patterns
//! compiled once and matched against text, on both backends.
//!
//! Written in Duckstruct, with no recursion to overflow on a long pattern or text:
//!
//! - **Compiling** reads the pattern's characters in a `while` loop, with a stack of the
//!   groups still open, into a program of instructions (`Inst`). Jumps are relative, so a
//!   piece compiled once can be copied anywhere: `x{2,3}` is `x`'s instructions, three
//!   times over.
//! - **Matching** runs the program as a Pike VM: every thread of the program moves forward
//!   one character at a time, in order of priority, and a thread that reaches a state
//!   another already has at that position is dropped. So matching takes time in
//!   proportion to the text's length times the program's, whatever the pattern, and
//!   finds what a backtracking engine (Perl's, JavaScript's) would: the leftmost match,
//!   and among those the one the pattern prefers (greedy or lazy).
//!
//! Positions count characters (code points), as the string methods' do. Two leaves:
//! `__code_of(text)` and `__from_code(n)`, as the `json` module has them.
//!
//! `Regex::compile` is `__Regex__compile`: a path `Type::name` to a standard library type
//! names the module's item `__Type__name` (see `link.rs`). A `re"..."` literal calls
//! `__literal`, the pattern having been checked as the program was compiled (by
//! `hir::regex`, which reports the same errors at the same places as this parser).

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
// What's wrong with a pattern, and at which of its characters (counted from 0).
pub struct RegexError { reason: string, at: number }

impl Error for RegexError {
  f message(self) = self.reason + " at character " + self.at
}

// Where a match is (in characters, `end` after its last), its text, and each group's
// text: `groups[0]` is the first `( )`'s, `Option::None` when it took no part.
pub struct Match { start: number, end: number, text: string, groups: [Option<string>] }

// An instruction. `op`:
//   0 a character, `x` (lowercased when `y` is 1, for `(?i)`)
//   1 any character but `\n`, or any when `x` is 1 (`(?s)`)
//   2 a class: a character in the ranges `set` (`[lo, hi, lo, hi, ...]`), or not in them
//     when `x` is 1; its lower or upper case counts too when `y` is 1
//   3 go on at both `x` and `y` (relative), `x` first
//   4 go on at `x` (relative)
//   5 note the position in slot `x`
//   6 go on only where assertion `x` holds: 0 `^`, 1 `$`, 2 `^` and 3 `$` with `(?m)`,
//     4 `\b`, 5 `\B`
//   7 a match
struct Inst { op: number, x: number, y: number, set: [number] }

pub opaque struct Regex { pattern: string, prog: [Inst], groups: number, fold: boolean }

f __inst(op: number, x: number, y: number): Inst = Inst { op, x, y, set: [] }

f __cat(a: [Inst], b: [Inst]): [Inst] = for i in b |a| |acc| acc.push(i)

f __digit(c: string): boolean = c >= "0" && c <= "9" && c.length() == 1

f __hex_value(c: string): number =
  if __digit(c) { __code_of(c) - 48 }
  else if c >= "a" && c <= "f" && c.length() == 1 { __code_of(c) - 87 }
  else if c >= "A" && c <= "F" && c.length() == 1 { __code_of(c) - 55 }
  else { -1 }

f __alnum(c: string): boolean =
  __digit(c) || (c >= "a" && c <= "z" && c.length() == 1) || (c >= "A" && c <= "Z" && c.length() == 1)

f __digits(): [number] = [48, 57]

f __word(): [number] = [48, 57, 65, 90, 95, 95, 97, 122]

f __space(): [number] = [9, 13, 32, 32]

f __in(set: [number], c: number): boolean = {
  let k = while k < set.length() && (c < set[k] || c > set[k + 1]) |0| |k| k + 2
  k < set.length()
}

f __is_word(c: number): boolean = __in(__word(), c)

struct Gaps { out: [number], from: number }

// Every character not in `set`, whose ranges are in order and apart (as `\d`, `\w` and
// `\s` are).
f __complement(set: [number]): [number] = {
  let g = for k in 0..(set.length() / 2) |Gaps { out: [], from: 0 }| |g| {
    let lo = set[k * 2]
    Gaps { out: if lo > g.from { g.out.push(g.from).push(lo - 1) } else { g.out }, from: set[k * 2 + 1] + 1 }
  }
  if g.from <= 1114111 { g.out.push(g.from).push(1114111) } else { g.out }
}

// An escape, `\` at `i`: `kind` 0 a character (`code`), 1 a class (`set`, or every
// character not in it when `neg`), 2 an assertion (`code`), 3 wrong (`error`, at `next`).
// `next` is where the pattern goes on after it.
struct Esc { kind: number, code: number, set: [number], neg: boolean, next: number, error: string }

f __esc_char(code: number, next: number): Esc = Esc { kind: 0, code, set: [], neg: false, next, error: "" }

f __esc_class(set: [number], neg: boolean, next: number): Esc = Esc { kind: 1, code: 0, set, neg, next, error: "" }

f __esc_fail(error: string, at: number): Esc = Esc { kind: 3, code: 0, set: [], neg: false, next: at, error }

f __not_hex(c: string): boolean = __hex_value(c) < 0

f __hex_escape(cs: [string], i: number): Esc =
  if i + 2 < cs.length() && cs[i + 2] == "{" {
    let end = while j < cs.length() && cs[j] != "}" |i + 3| |j| j + 1
    let digits = cs.slice(i + 3, end)
    if end >= cs.length() { __esc_fail("unclosed `\\x{`", i) }
    else if digits.length() == 0 || digits.length() > 6 || digits.any(__not_hex) {
      __esc_fail("expected 1 to 6 hex digits in `\\x{...}`", i)
    } else {
      let code = for c in digits |0| |n| n * 16 + __hex_value(c)
      if code > 1114111 || (code >= 55296 && code <= 57343) { __esc_fail("`\\x{...}` isn't a character", i) }
      else { __esc_char(code, end + 1) }
    }
  } else if i + 3 < cs.length() && __hex_value(cs[i + 2]) >= 0 && __hex_value(cs[i + 3]) >= 0 {
    __esc_char(__hex_value(cs[i + 2]) * 16 + __hex_value(cs[i + 3]), i + 4)
  } else { __esc_fail("expected two hex digits or `{...}` after `\\x`", i) }

f __escape(cs: [string], i: number): Esc =
  if i + 1 >= cs.length() { __esc_fail("a `\\` at the end of the pattern", i) }
  else {
    let c = cs[i + 1]
    if c == "d" { __esc_class(__digits(), false, i + 2) }
    else if c == "D" { __esc_class(__digits(), true, i + 2) }
    else if c == "w" { __esc_class(__word(), false, i + 2) }
    else if c == "W" { __esc_class(__word(), true, i + 2) }
    else if c == "s" { __esc_class(__space(), false, i + 2) }
    else if c == "S" { __esc_class(__space(), true, i + 2) }
    else if c == "b" { Esc { kind: 2, code: 4, set: [], neg: false, next: i + 2, error: "" } }
    else if c == "B" { Esc { kind: 2, code: 5, set: [], neg: false, next: i + 2, error: "" } }
    else if c == "n" { __esc_char(10, i + 2) }
    else if c == "t" { __esc_char(9, i + 2) }
    else if c == "r" { __esc_char(13, i + 2) }
    else if c == "f" { __esc_char(12, i + 2) }
    else if c == "v" { __esc_char(11, i + 2) }
    else if c == "x" { __hex_escape(cs, i) }
    else if __digit(c) { __esc_fail("backreferences like `\\" + c + "` aren't supported", i) }
    else if __alnum(c) { __esc_fail("unknown escape `\\" + c + "`", i) }
    else { __esc_char(__code_of(c), i + 2) }
  }

// A class, `[` at `i`, read so far: its ranges, and where it goes on (`j`).
struct Cls { set: [number], j: number, done: boolean, error: string, at: number }

f __cls_fail(s: Cls, error: string, at: number): Cls = Cls { set: s.set, j: s.j, done: true, error, at }

f __class_atom(cs: [string], j: number): Esc =
  if cs[j] == "\\" { __escape(cs, j) }
  else if cs[j] == "[" { __esc_fail("write `\\[` for a `[` in a class", j) }
  else { __esc_char(__code_of(cs[j]), j + 1) }

f __class_item(cs: [string], s: Cls, first: number, open: number): Cls =
  if s.j >= cs.length() { __cls_fail(s, "unclosed `[`", open) }
  else if cs[s.j] == "]" && s.j > first { Cls { set: s.set, j: s.j + 1, done: true, error: "", at: 0 } }
  else {
    let a = __class_atom(cs, s.j)
    if a.kind == 3 { __cls_fail(s, a.error, a.next) }
    else if a.kind == 2 { __cls_fail(s, "an assertion can't be in a class", s.j) }
    else if a.kind == 1 {
      let more = if a.neg { __complement(a.set) } else { a.set }
      Cls { set: for n in more |s.set| |acc| acc.push(n), j: a.next, done: false, error: "", at: 0 }
    }
    else if a.next + 1 < cs.length() && cs[a.next] == "-" && cs[a.next + 1] != "]" {
      let b = __class_atom(cs, a.next + 1)
      if b.kind == 3 { __cls_fail(s, b.error, b.next) }
      else if b.kind != 0 { __cls_fail(s, "a range needs a character at each end", a.next + 1) }
      else if b.code < a.code { __cls_fail(s, "range out of order", s.j) }
      else { Cls { set: s.set.push(a.code).push(b.code), j: b.next, done: false, error: "", at: 0 } }
    }
    else { Cls { set: s.set.push(a.code).push(a.code), j: a.next, done: false, error: "", at: 0 } }
  }

// A `{m}`, `{m,}` or `{m,n}` at `i`: `hi` -1 for no limit, `next` -1 when it's none of them.
struct Count { lo: number, hi: number, next: number }

f __number(cs: [string], from: number, to: number): number =
  for c in cs.slice(from, to) |0| |n| n * 10 + __code_of(c) - 48

f __count(cs: [string], i: number): Count = {
  let a = while j < cs.length() && __digit(cs[j]) |i + 1| |j| j + 1
  if a == i + 1 || a >= cs.length() { Count { lo: 0, hi: 0, next: -1 } }
  else if cs[a] == "}" {
    let n = __number(cs, i + 1, a)
    Count { lo: n, hi: n, next: a + 1 }
  } else if cs[a] == "," {
    let b = while j < cs.length() && __digit(cs[j]) |a + 1| |j| j + 1
    if b >= cs.length() || cs[b] != "}" { Count { lo: 0, hi: 0, next: -1 } }
    else if b == a + 1 { Count { lo: __number(cs, i + 1, a), hi: -1, next: b + 1 } }
    else { Count { lo: __number(cs, i + 1, a), hi: __number(cs, a + 1, b), next: b + 1 } }
  } else { Count { lo: 0, hi: 0, next: -1 } }
}

struct Reach { stack: [number], seen: Map<number, boolean>, found: boolean }

// Whether `e` can match without taking a character (its assertions taken to hold).
f __nullable(e: [Inst]): boolean = {
  let r = while !r.found && r.stack.length() > 0 |Reach { stack: [0], seen: [:], found: false }| |r| {
    let { stack, seen } = r
    let last = stack.length() - 1
    let pc = stack[last]
    let rest = stack.slice(0, last)
    if pc >= e.length() { Reach { stack: rest, seen, found: true } }
    else if seen.has(pc) { Reach { stack: rest, seen, found: false } }
    else {
      let ins = e[pc]
      let seen = seen.set(pc, true)
      if ins.op == 3 { Reach { stack: rest.push(pc + ins.x).push(pc + ins.y), seen, found: false } }
      else if ins.op == 4 { Reach { stack: rest.push(pc + ins.x), seen, found: false } }
      else if ins.op == 5 || ins.op == 6 { Reach { stack: rest.push(pc + 1), seen, found: false } }
      else { Reach { stack: rest, seen, found: false } }
    }
  }
  r.found
}

// `e` once or more.
f __plus(e: [Inst], lazy: boolean): [Inst] = {
  let size = e.length()
  e.push(if lazy { __inst(3, 1, 0 - size) } else { __inst(3, 0 - size, 1) })
}

// `e` or nothing.
f __optional(e: [Inst], lazy: boolean): [Inst] = {
  let enter = if lazy { __inst(3, e.length() + 1, 1) } else { __inst(3, 1, e.length() + 1) }
  __cat([enter], e)
}

// `e` repeated from `lo` to `hi` times (`hi` -1 for no limit), compiled as Rust's `regex`
// compiles it, so the two find the same matches: `e*` is a loop, or `(?:e+)?` when `e`
// can match nothing, and `e{n,}` is `e{n-1}e+`.
f __quantify(e: [Inst], lo: number, hi: number, lazy: boolean): [Inst] =
  if hi < 0 {
    if lo == 0 {
      if __nullable(e) { __optional(__plus(e, lazy), lazy) }
      else {
        let size = e.length()
        let enter = if lazy { __inst(3, size + 2, 1) } else { __inst(3, 1, size + 2) }
        __cat([enter], e).push(__inst(4, 0 - size - 1, 0))
      }
    } else { __cat(for k in 0..(lo - 1) |[]| |acc| __cat(acc, e), __plus(e, lazy)) }
  } else {
    let required = for k in 0..lo |[]| |acc| __cat(acc, e)
    __cat(required, for k in 0..(hi - lo) |[]| |tail| __optional(__cat(e, tail), lazy))
  }

// One of `alts`, the first preferred.
f __alternate(alts: [[Inst]]): [Inst] = {
  let n = alts.length()
  for k in 0..(n - 1) |alts[n - 1]| |rest| {
    let a = alts[n - 2 - k]
    __cat(__cat([__inst(3, 1, a.length() + 2)], a).push(__inst(4, rest.length() + 1, 0)), rest)
  }
}

// A group being read: its finished alternatives, the sequence so far, and its last
// piece apart from that (`atom`, which a quantifier repeats if `can`). `group` is its
// number, 0 for `(?:...)` and the whole pattern; `at` where it opened.
struct Frame { alts: [[Inst]], seq: [Inst], atom: [Inst], can: boolean, group: number, at: number }

struct Parse { stack: [Frame], cur: Frame, groups: number, i: number, error: string, at: number }

struct Flags { fold: boolean, lines: boolean, dot: boolean, next: number }

f __flag(c: string): boolean = c == "i" || c == "m" || c == "s"

// Flags at the start of the pattern, `(?ims)` or some of them.
f __flags(cs: [string]): Flags = {
  let end = while j < cs.length() && __flag(cs[j]) |2| |j| j + 1
  if cs.length() > 3 && cs[0] == "(" && cs[1] == "?" && end > 2 && end < cs.length() && cs[end] == ")" {
    let given = cs.slice(2, end)
    Flags { fold: given.contains("i"), lines: given.contains("m"), dot: given.contains("s"), next: end + 1 }
  } else { Flags { fold: false, lines: false, dot: false, next: 0 } }
}

f __fail(p: Parse, error: string, at: number): Parse =
  Parse { stack: p.stack, cur: p.cur, groups: p.groups, i: p.i, error, at }

// `p` with `code` as its last piece, going on at `next`.
f __put(p: Parse, code: [Inst], can: boolean, next: number): Parse = {
  let { stack, cur, groups } = p
  let { alts, seq, atom, group, at } = cur
  Parse { stack, cur: Frame { alts, seq: __cat(seq, atom), atom: code, can, group, at }, groups, i: next, error: "", at: 0 }
}

f __char(code: number, fl: Flags): Inst =
  if fl.fold { __inst(0, __code_of(__from_code(code).to_lowercase()), 1) } else { __inst(0, code, 0) }

f __class_inst(set: [number], neg: boolean, fl: Flags): Inst =
  Inst { op: 2, x: if neg { 1 } else { 0 }, y: if fl.fold { 1 } else { 0 }, set }

// The most instructions a program can have.
f __limit(): number = 20000

f __repeat(p: Parse, lo: number, hi: number, at: number, next: number, cs: [string]): Parse =
  if !p.cur.can { __fail(p, "nothing to repeat", at) }
  else if hi >= 0 && hi < lo { __fail(p, "a count's least is more than its most", at) }
  else if lo > 1000 || hi > 1000 { __fail(p, "a count can be at most 1000", at) }
  else if p.cur.atom.length() * (if hi < 0 { lo + 1 } else { hi }) > __limit() { __fail(p, "the pattern is too large", at) }
  else {
    let lazy = next < cs.length() && cs[next] == "?"
    let after = if lazy { next + 1 } else { next }
    let { stack, cur, groups } = p
    let { alts, seq, atom, group, at } = cur
    let code = __quantify(atom, lo, hi, lazy)
    Parse { stack, cur: Frame { alts, seq, atom: code, can: false, group, at }, groups, i: after, error: "", at: 0 }
  }

f __open(p: Parse, cs: [string]): Parse = {
  let i = p.i
  if i + 1 < cs.length() && cs[i + 1] == "?" {
    if i + 2 < cs.length() && cs[i + 2] == ":" {
      Parse { stack: p.stack.push(p.cur), cur: Frame { alts: [], seq: [], atom: [], can: false, group: 0, at: i }, groups: p.groups, i: i + 3, error: "", at: 0 }
    } else if i + 2 < cs.length() && __flag(cs[i + 2]) {
      if i == 0 { __fail(p, "flags are written `(?i)`, `(?ms)` and the like, on their own", i) }
      else { __fail(p, "flags like `(?i)` go at the start of the pattern", i) }
    } else { __fail(p, "only `(?:...)` groups and flags at the start are supported", i) }
  } else {
    Parse { stack: p.stack.push(p.cur), cur: Frame { alts: [], seq: [], atom: [], can: false, group: p.groups + 1, at: i }, groups: p.groups + 1, i: i + 1, error: "", at: 0 }
  }
}

// The code for the group `f`, all read.
f __finish(fr: Frame): [Inst] = {
  let body = __alternate(fr.alts.push(__cat(fr.seq, fr.atom)))
  if fr.group > 0 { __cat([__inst(5, fr.group * 2, 0)], body).push(__inst(5, fr.group * 2 + 1, 0)) } else { body }
}

f __close(p: Parse): Parse =
  if p.stack.length() == 0 { __fail(p, "unmatched `)`", p.i) }
  else {
    let code = __finish(p.cur)
    let last = p.stack.length() - 1
    let parent = p.stack[last]
    let { alts, seq, atom, group, at } = parent
    Parse { stack: p.stack.slice(0, last), cur: Frame { alts, seq: __cat(seq, atom), atom: code, can: true, group, at }, groups: p.groups, i: p.i + 1, error: "", at: 0 }
  }

f __bar(p: Parse): Parse = {
  let { stack, cur, groups, i } = p
  let { alts, seq, atom, group, at } = cur
  Parse { stack, cur: Frame { alts: alts.push(__cat(seq, atom)), seq: [], atom: [], can: false, group, at }, groups, i: i + 1, error: "", at: 0 }
}

f __step(cs: [string], p: Parse, fl: Flags): Parse = {
  let c = cs[p.i]
  let i = p.i
  if c == "(" { __open(p, cs) }
  else if c == ")" { __close(p) }
  else if c == "|" { __bar(p) }
  else if c == "*" { __repeat(p, 0, -1, i, i + 1, cs) }
  else if c == "+" { __repeat(p, 1, -1, i, i + 1, cs) }
  else if c == "?" { __repeat(p, 0, 1, i, i + 1, cs) }
  else if c == "{" {
    let n = __count(cs, i)
    if n.next < 0 { __fail(p, "expected a count like `{2}`, `{2,}` or `{2,5}`: write `\\{` for a `{`", i) }
    else { __repeat(p, n.lo, n.hi, i, n.next, cs) }
  }
  else if c == "." { __put(p, [__inst(1, if fl.dot { 1 } else { 0 }, 0)], true, i + 1) }
  else if c == "^" { __put(p, [__inst(6, if fl.lines { 2 } else { 0 }, 0)], false, i + 1) }
  else if c == "$" { __put(p, [__inst(6, if fl.lines { 3 } else { 1 }, 0)], false, i + 1) }
  else if c == "[" {
    let neg = i + 1 < cs.length() && cs[i + 1] == "^"
    let first = if neg { i + 2 } else { i + 1 }
    let s = while !s.done |Cls { set: [], j: first, done: false, error: "", at: 0 }| |s| __class_item(cs, s, first, i)
    if s.error != "" { __fail(p, s.error, s.at) }
    else { __put(p, [__class_inst(s.set, neg, fl)], true, s.j) }
  }
  else if c == "\\" {
    let e = __escape(cs, i)
    if e.kind == 3 { __fail(p, e.error, e.next) }
    else if e.kind == 2 { __put(p, [__inst(6, e.code, 0)], false, e.next) }
    else if e.kind == 1 { __put(p, [__class_inst(e.set, e.neg, fl)], true, e.next) }
    else { __put(p, [__char(e.code, fl)], true, e.next) }
  }
  else if c == "]" || c == "}" { __fail(p, "unmatched `" + c + "`: write `\\" + c + "` for the character", i) }
  else { __put(p, [__char(__code_of(c), fl)], true, i + 1) }
}

f __compile(pattern: string): Result<Regex, RegexError> = {
  let cs = pattern.chars()
  let fl = __flags(cs)
  let top = Frame { alts: [], seq: [], atom: [], can: false, group: 0, at: 0 }
  let p = while p.error == "" && p.i < cs.length() |Parse { stack: [], cur: top, groups: 0, i: fl.next, error: "", at: 0 }| |p| __step(cs, p, fl)
  if p.error != "" { Result::Err { error: RegexError { reason: p.error, at: p.at } } }
  else if p.stack.length() > 0 { Result::Err { error: RegexError { reason: "unclosed `(`", at: p.cur.at } } }
  else {
    let prog = __cat([__inst(5, 0, 0)], __finish(p.cur)).push(__inst(5, 1, 0)).push(__inst(7, 0, 0))
    if prog.length() > __limit() { Result::Err { error: RegexError { reason: "the pattern is too large", at: 0 } } }
    else { Result::Ok { value: Regex { pattern, prog, groups: p.groups, fold: fl.fold } } }
  }
}

pub f __Regex__compile(pattern: string): Result<Regex, RegexError> = __compile(pattern)

// A `re"..."` literal's pattern, already checked.
pub f __literal(pattern: string): Regex = match __compile(pattern) {
  Result::Ok { value } => value,
  Result::Err { error } => Regex { pattern, prog: [Inst { op: 2, x: 0, y: 0, set: [] }], groups: 0, fold: false },
}

// Matching.

// The text matched against: its characters, their codes, and (for `(?i)`) their lower
// and upper cases' codes.
struct Text { chars: [string], codes: [number], lows: [number], ups: [number], n: number }

f __text(s: string, fold: boolean): Text = {
  let chars = s.chars()
  let codes = for c in chars __code_of(c)
  let lows = if fold { for c in chars __code_of(c.to_lowercase()) } else { [] }
  let ups = if fold { for c in chars __code_of(c.to_uppercase()) } else { [] }
  Text { chars, codes, lows, ups, n: codes.length() }
}

f __holds(kind: number, pos: number, t: Text): boolean =
  if kind == 0 { pos == 0 }
  else if kind == 1 { pos == t.n }
  else if kind == 2 { pos == 0 || t.codes[pos - 1] == 10 }
  else if kind == 3 { pos == t.n || t.codes[pos] == 10 }
  else {
    let before = pos > 0 && __is_word(t.codes[pos - 1])
    let after = pos < t.n && __is_word(t.codes[pos])
    (before != after) == (kind == 4)
  }

f __takes(ins: Inst, t: Text, pos: number): boolean =
  if ins.op == 0 { if ins.y == 1 { t.lows[pos] == ins.x } else { t.codes[pos] == ins.x } }
  else if ins.op == 1 { ins.x == 1 || t.codes[pos] != 10 }
  else if ins.op == 2 {
    let hit = __in(ins.set, t.codes[pos]) || (ins.y == 1 && (__in(ins.set, t.lows[pos]) || __in(ins.set, t.ups[pos])))
    hit != (ins.x == 1)
  }
  else { false }

struct Thread { pc: number, caps: [number] }

// The threads at a position, in priority order, and the instructions they've reached.
struct Threads { list: [Thread], seen: Map<number, boolean> }

struct Adding { stack: [Thread], list: [Thread], seen: Map<number, boolean> }

f __set(caps: [number], slot: number, pos: number): [number] =
  for c in caps |[]| |acc, k| acc.push(if k == slot { pos } else { c })

// `ts` with `th` added at `pos`, following its jumps, splits, notes and assertions to
// the instructions that take a character or match.
f __add(ts: Threads, prog: [Inst], th: Thread, pos: number, t: Text): Threads = {
  let { list, seen } = ts
  let a = while a.stack.length() > 0 |Adding { stack: [th], list, seen }| |a| {
    let { stack, list, seen } = a
    let last = stack.length() - 1
    let top = stack[last]
    let rest = stack.slice(0, last)
    if seen.has(top.pc) { Adding { stack: rest, list, seen } }
    else {
      let seen = seen.set(top.pc, true)
      let ins = prog[top.pc]
      if ins.op == 4 { Adding { stack: rest.push(Thread { pc: top.pc + ins.x, caps: top.caps }), list, seen } }
      else if ins.op == 3 {
        Adding { stack: rest.push(Thread { pc: top.pc + ins.y, caps: top.caps }).push(Thread { pc: top.pc + ins.x, caps: top.caps }), list, seen }
      }
      else if ins.op == 5 { Adding { stack: rest.push(Thread { pc: top.pc + 1, caps: __set(top.caps, ins.x, pos) }), list, seen } }
      else if ins.op == 6 {
        if __holds(ins.x, pos, t) { Adding { stack: rest.push(Thread { pc: top.pc + 1, caps: top.caps }), list, seen } }
        else { Adding { stack: rest, list, seen } }
      }
      else { Adding { stack: rest, list: list.push(top), seen } }
    }
  }
  Threads { list: a.list, seen: a.seen }
}

struct Run { now: [Thread], found: [number], i: number }

struct Stepped { next: Threads, found: [number], matched: boolean }

f __no_threads(): Threads = Threads { list: [], seen: [:] }

// The slots of the first match at or after `start`: each group's start and end, `-1`
// for a group that took no part. `[]` for no match.
f __search(re: Regex, t: Text, start: number): [number] = {
  let fresh = for k in 0..(re.groups * 2 + 2) { -1 }
  let prog = re.prog
  let first = __add(__no_threads(), prog, Thread { pc: 0, caps: fresh }, start, t)
  let r = while r.i <= t.n && (r.now.length() > 0 || r.found.length() == 0) |Run { now: first.list, found: [], i: start }| |r| {
    let s = for th in r.now |Stepped { next: __no_threads(), found: r.found, matched: false }| |s| {
      let ins = prog[th.pc]
      if ins.op == 7 { break Stepped { next: s.next, found: th.caps, matched: true } }
      else if r.i < t.n && __takes(ins, t, r.i) {
        Stepped { next: __add(s.next, prog, Thread { pc: th.pc + 1, caps: th.caps }, r.i + 1, t), found: s.found, matched: s.matched }
      }
      else { s }
    }
    let next = if s.found.length() == 0 && r.i < t.n { __add(s.next, prog, Thread { pc: 0, caps: fresh }, r.i + 1, t) } else { s.next }
    Run { now: next.list, found: s.found, i: r.i + 1 }
  }
  r.found
}

f __sub(t: Text, from: number, to: number): string = t.chars.slice(from, to).join("")

f __match(t: Text, caps: [number], groups: number): Match = Match {
  start: caps[0],
  end: caps[1],
  text: __sub(t, caps[0], caps[1]),
  groups: for g in 1..(groups + 1) if caps[g * 2] >= 0 { Option::Some { value: __sub(t, caps[g * 2], caps[g * 2 + 1]) } } else { Option::None },
}

struct All { found: [[number]], at: number, last: number }

// Every match's slots: left to right, apart, and an empty one never right where the
// one before ended. (Each position is searched from at most twice: once, and once more
// past an empty match there.)
f __all(re: Regex, t: Text): [[number]] = {
  let r = for p in 0..(t.n * 2 + 3) |All { found: [], at: 0, last: -1 }| |r| {
    let at = r.at
    let last = r.last
    let caps = if at > t.n { [] } else { __search(re, t, at) }
    if caps.length() == 0 { break All { found: r.found, at, last } }
    else if caps[0] == caps[1] && caps[1] == last { All { found: r.found, at: caps[0] + 1, last } }
    else { All { found: r.found.push(caps), at: caps[1], last: caps[1] } }
  }
  r.found
}

// A replacement's pieces: text as it is (`group` -1), or a group's text.
struct Part { text: string, group: number }

struct Template { parts: [Part], j: number }

f __template(with: string): [Part] = {
  let cs = with.chars()
  let r = while r.j < cs.length() |Template { parts: [], j: 0 }| |r| {
    let j = r.j
    if cs[j] != "$" || j + 1 >= cs.length() { Template { parts: r.parts.push(Part { text: cs[j], group: -1 }), j: j + 1 } }
    else if cs[j + 1] == "$" { Template { parts: r.parts.push(Part { text: "$", group: -1 }), j: j + 2 } }
    else if __digit(cs[j + 1]) {
      let end = while k < cs.length() && __digit(cs[k]) |j + 1| |k| k + 1
      Template { parts: r.parts.push(Part { text: "", group: __number(cs, j + 1, end) }), j: end }
    }
    else if cs[j + 1] == "{" {
      let end = while k < cs.length() && __digit(cs[k]) |j + 2| |k| k + 1
      if end > j + 2 && end < cs.length() && cs[end] == "}" {
        Template { parts: r.parts.push(Part { text: "", group: __number(cs, j + 2, end) }), j: end + 1 }
      } else { Template { parts: r.parts.push(Part { text: "$", group: -1 }), j: j + 1 } }
    }
    else { Template { parts: r.parts.push(Part { text: "$", group: -1 }), j: j + 1 } }
  }
  r.parts
}

f __expand(parts: [Part], t: Text, caps: [number]): string =
  for p in parts |""| |out| {
    if p.group < 0 { out + p.text }
    else if p.group * 2 + 1 < caps.length() && caps[p.group * 2] >= 0 { out + __sub(t, caps[p.group * 2], caps[p.group * 2 + 1]) }
    else { out }
  }

struct Rebuilt { out: string, from: number }

f __replace(t: Text, found: [[number]], with: string): string = {
  let parts = __template(with)
  let r = for caps in found |Rebuilt { out: "", from: 0 }| |r| {
    Rebuilt { out: r.out + __sub(t, r.from, caps[0]) + __expand(parts, t, caps), from: caps[1] }
  }
  r.out + __sub(t, r.from, t.n)
}

struct Pieces { out: [string], from: number }

// Searching text: positions count characters, as `slice` and `length` do.
pub trait Pattern {
  f is_match(self, text: string): boolean;
  f find(self, text: string): Option<Match>;
  f find_all(self, text: string): [Match];
  f split(self, text: string): [string];
  f replace(self, text: string, with: string): string;
  f replace_all(self, text: string, with: string): string;
}

f __is_match(re: Regex, text: string): boolean = __search(re, __text(text, re.fold), 0).length() > 0

f __find(re: Regex, text: string): Option<Match> = {
  let t = __text(text, re.fold)
  let caps = __search(re, t, 0)
  if caps.length() == 0 { Option::None } else { Option::Some { value: __match(t, caps, re.groups) } }
}

f __find_all(re: Regex, text: string): [Match] = {
  let t = __text(text, re.fold)
  for caps in __all(re, t) __match(t, caps, re.groups)
}

f __split(re: Regex, text: string): [string] = {
  let t = __text(text, re.fold)
  let r = for caps in __all(re, t) |Pieces { out: [], from: 0 }| |r| Pieces { out: r.out.push(__sub(t, r.from, caps[0])), from: caps[1] }
  r.out.push(__sub(t, r.from, t.n))
}

f __replace_first(re: Regex, text: string, with: string): string = {
  let t = __text(text, re.fold)
  let caps = __search(re, t, 0)
  if caps.length() == 0 { text } else { __replace(t, [caps], with) }
}

f __replace_all(re: Regex, text: string, with: string): string = {
  let t = __text(text, re.fold)
  __replace(t, __all(re, t), with)
}

impl Pattern for Regex {
  f is_match(self, text: string) = __is_match(self, text)
  f find(self, text: string) = __find(self, text)
  f find_all(self, text: string) = __find_all(self, text)
  f split(self, text: string) = __split(self, text)
  f replace(self, text: string, with: string) = __replace_first(self, text, with)
  f replace_all(self, text: string, with: string) = __replace_all(self, text, with)
}
"#;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "regex",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__code_of",
      backends: BackendSet::ALL,
      signature: string_to_number,
    },
    ExternalDescriptor {
      name: "__from_code",
      backends: BackendSet::ALL,
      signature: number_to_string,
    },
  ],
};

fn string_to_number() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::Number(None))),
  }
}

fn number_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::Number(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}
