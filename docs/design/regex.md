# Regular expressions: the `regex` module and `re"..."` literals

Status: built.

Asked for in [jharrilim/duckstruct#8](https://github.com/jharrilim/duckstruct/issues/8). Strings
had `contains`, `index_of`, `split` and a literal `replace`: enough for a lot, but not for a
search tool whose user gives the pattern, or for recognising a date or a config line. The user
docs are `site/src/content/docs/docs/reference/regex.md`.

## The API

```duckstruct nocheck
use regex::{ Regex, Match, RegexError }

let r = Regex::compile("\\bTODO\\b")?   // Result<Regex, RegexError>
let t = re"\bTODO\b"                     // a Regex, checked as the program compiles
```

| Method | Gives |
|---|---|
| `is_match(text)` | `boolean` |
| `find(text)` | `Option<Match>`: `Match { start, end, text, groups: [Option<string>] }` |
| `find_all(text)` | `[Match]`, left to right, apart |
| `split(text)` | `[string]` |
| `replace(text, with)`, `replace_all(text, with)` | `string`, with `$1`, `${1}`, `$$` |

The methods are trait `Pattern`'s, which comes with `Regex` (a standard library type's own
module's traits need no import), so a literal works without any `use`.

## Decisions

1. **One engine, written once in Duckstruct**, in the module's source, on both backends. A
   backend's own engine would disagree with the other's (JavaScript's `RegExp` and a C library
   differ on classes, case, empty matches and what positions count), and the browser has no
   PCRE. Writing it in the language means both run the same code, and the tests hold the two
   to the same output.
2. **A Pike VM, not backtracking.** The pattern compiles to instructions (relative jumps, so a
   piece compiles once and copies anywhere: `x{2,3}` is `x`'s instructions three times); every
   thread moves forward one character at a time in priority order, and a thread reaching a state
   another holds at that position is dropped. Time is the text's length times the program's
   size, whatever the input: a CLI given a pattern by its user can't be made to hang.
3. **Rust's `regex` semantics**, which the Pike VM gives naturally: leftmost match, then the
   pattern's preference (greedy or lazy) as Perl's; `$` only at the very end without `(?m)`;
   `x*` of an `x` that can match nothing compiles as `(?:x+)?` and `x{n,}` as `x{n-1}x+`, as
   the `regex` crate compiles them, so a repeated empty group matches what Rust's does. A
   differential test (random patterns and texts through both, while building this) agreed on
   every case but `x++`, which Rust takes as `(x+)+` and this rejects, since in other engines
   it means a possessive `x+`.
4. **Positions count characters**, like `slice` and `length`. The text is read into an array
   of code points once per call, and matches are cut from it.
5. **ASCII classes** (`\d`, `\w`, `\s`, `\b`), as most CLI patterns expect, and the same on
   both backends with no Unicode tables. `(?i)` compares each character's lower and upper case
   (the string methods' `to_lowercase` and `to_uppercase`), so `É` matches `é`.
6. **Flags only at the start** (`(?ims)`): scoped flags `(?i:...)` and flags mid-pattern are
   errors, rather than meaning something subtle.
7. **No backreferences or lookaround,** which a Pike VM can't do in linear time; they're
   errors that say so, not literal text.
8. **A size limit** of 20000 instructions and counts up to 1000, so `(a{1000}){1000}` is an
   error rather than a million-instruction program.
9. **Empty matches** in `find_all` (and `split` and `replace_all`): one is never given right
   where the last match ended, as in Rust. `re"a*".replace_all("baaac", "-")` is `-b-c-`.
10. **Replacement syntax** `$1`, `${1}`, `$0`, `$$`, as Rust's but by number only (no named
    groups). A missing group is `""`.
11. **Text is looked for as text.** Taking a text apart into code points is most of what a search of a line
    costs. A pattern that's only text (`re"Lovelace"`) is looked for with `index_of` and `split`: 0.03 µs in a line of 100
    characters rather than 10. For one that starts with some (`Ada \w+`), the text is only taken apart if that's in
    it, and matching begins there, as there can be no match before it. Assertions and groups before or in it
    don't matter, as they take no character; `(?i)`, a class or a choice does.

## `Regex::compile`

A program can't declare functions of a type (`impl Regex { f compile() }` doesn't parse). The
linker reads a path `Type::name`, where `Type` is a module's type and the module has a public
`__Type__name`, as that function (`Renamer::associated` in `crates/hir/src/link.rs`; pruning
keeps it in `crates/hir/src/prune.rs`). Only the standard library writes such names.

**Fixed after:** type functions ([type-functions.md](type-functions.md)) let any program declare
them; the module writes `impl Regex { f compile(pattern: string) ... }`, and the linking rule
is gone.

## `re"..."` literals

- **Lexing:** `re"` is a token (as `b"` is), read to the closing quote with `\"` not ending
  it. Nothing in it is an escape of the literal's own: its backslashes are the pattern's. A
  `/.../` literal was rejected: it clashes with `//` comments and division.
- **Checking:** `crates/hir/src/regex.rs` reads the pattern as the module's parser does and
  reports the same problem at the same character, pointing at it in the file. A test runs
  `tests/programs/regex_errors.ds`'s patterns through both and compares.
- **Compiled once:** lowering hoists each literal to a `let __ds_regexN =
  regex::__literal("...")` at the top of its file, and the literal is a reference to it. The
  pattern is compiled once as the program starts, however often the line runs; a pattern
  can't fail there, having been checked.
- **No `use` needed:** a file with a literal links the `regex` module (`collect_use_deps` in
  `crates/compile/src/modules.rs`), as `Shape::decode` links `json`.

## Speed

Natively, two patterns over 1.4 MB of text take about 0.8 s. On JavaScript the same takes
about 6 s: struct values are tagged with `Object.defineProperty` and every step builds a few,
so that's where most of the time goes. A first-character skip (start threads only where the
pattern's first character can match) would cut both, and is the next step if it's needed.

## Found while building it

The LLVM backend lowered a fold starting from `[]` with the accumulator's kind as an array of
nothing yet, so in `for k in ks |[]| |acc| for x in acc |[9]| |a| a.push(x)` the inner loop
never ran. The start now takes the loop's own array kind (`starts_empty` in `lower.rs`).
