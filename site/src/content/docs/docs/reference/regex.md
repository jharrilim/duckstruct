---
title: regex
description: Patterns for finding, splitting and replacing text, written as re"..." literals or compiled as the program runs.
tableOfContents:
  maxHeadingLevel: 4
---

Patterns for finding, splitting and replacing text, written in the program as `re"..."`
literals or compiled from a string as the program runs.

```duckstruct nocheck
use regex::{ Regex, Match, RegexError }
```

**Backends:** both. `regex` is a builtin module: `use regex::...` means this one, not a
`regex.ds` of your own. A pattern written in the program needs no `use` at all, and nor do a
`Regex`'s methods; naming the type (`f count(r: Regex)`) or calling
[`Regex::compile`](#regexcompile) is an import, `use regex::{ Regex }`, as for any module's
type.

```duckstruct
let todo = re"\bTODO\b"

for line in ["TODO: fix", "TODOS", "done, TODO later"] where todo.is_match(line) {
  print(line)
}
// TODO: fix
// done, TODO later
```

## Index

### Types

| Name | Description |
| --- | --- |
| [`Match`](#match) | Where a match is, what it found, and each group's text. |
| [`Regex`](#regex) | A compiled pattern. |
| [`RegexError`](#regexerror) | What's wrong with a pattern, and at which of its characters. |

## Types

### `Match`

```duckstruct nocheck
pub struct Match {
  start: i32,                // in characters
  end: i32,                  // in characters, after its last
  text: string,
  groups: [Option<string>],  // groups[0] is the first ( )'s
}
```

Where a match is, what it found, and each group's text. [`find`](#regexfind) and
[`find_all`](#regexfind_all) return them.

`start` and `end` count characters, not bytes, so they line up with a string's `slice`
and `length`: `text.slice(m.start, m.end)` is `m.text`. `groups` has each `( )` group's
text, the first group first; a group that took no part in the match is `Option::None`.

```duckstruct
f first_group(found) = match found {
  Option::Some { value } => match value.groups[0] { Option::Some { value } => value, Option::None => "-" },
  Option::None => "none",
}

print(first_group(re"(\w+)@".find("ada@duck")))  // ada
print(first_group(re"x(y)?".find("xz")))         // -
```

### `Regex`

```duckstruct nocheck
pub opaque struct Regex
```

A compiled pattern. There are two ways to get one:

- **A literal**, `re"..."`, for a pattern known as you write the program. It's checked
  when the program is compiled, so a mistake in it is a compile error, pointing at the
  character where it breaks. It's compiled once, when the program starts, however often
  the line it's on runs. See [Literals](#literals).
- **[`Regex::compile`](#regexcompile)**, for a pattern the program is given, such as one a
  user types.

The pattern's syntax is in [Syntax](#syntax). Matching takes time in proportion to the text's
length times the pattern's, whatever the pattern: there's no input that makes it backtrack
for ever.

#### `Regex.compile`

```duckstruct nocheck
f compile(pattern: string): Result<Regex, RegexError>
```

Compiles `pattern`, a string the program is given. It's a function of the type, called as
`Regex::compile(pattern)`: compile it once, and use it for every line.

**Errors:** a [`RegexError`](#regexerror) for a pattern with a mistake in it, or one that
compiles to more than 20000 steps: `(a{1000}){30}` is too large, as each count copies what it
repeats.

```duckstruct
use regex::{ Regex }

f grep(pattern: string, lines: [string]) = match Regex::compile(pattern) {
  Result::Ok { value } => for line in lines where value.is_match(line) print(line),
  Result::Err { error } => print("bad pattern: " + error.message()),
}

grep("^[a-z]+\\d$", ["ab1", "ab12", "x9"])   // ab1, then x9
grep("[z-a]", ["x"])                          // bad pattern: range out of order at character 1
```

#### `Regex.find`

```duckstruct nocheck
f find(self, text: string): Option<Match>
```

Returns the first [`Match`](#match) in `text`, or `Option::None` when there's none.

```duckstruct
f show(found) = match found {
  Option::Some { value } => print(value.start + ".." + value.end + " " + value.text),
  Option::None => print("none"),
}

show(re"\d+".find("route 66, exit 9"))          // 6..8 66
show(re"🦆+".find("a 🦆🦆 b"))                   // 2..4 🦆🦆
show(re"x".find("abc"))                         // none
```

#### `Regex.find_all`

```duckstruct nocheck
f find_all(self, text: string): [Match]
```

Returns every [`Match`](#match) in `text`, left to right, none overlapping. See
[Empty matches](#empty-matches) for a pattern that can match nothing.

```duckstruct
print(re"\d+".find_all("1, 22, 333").length())   // 3
```

#### `Regex.is_match`

```duckstruct nocheck
f is_match(self, text: string): boolean
```

Returns whether the pattern matches anywhere in `text`.

#### `Regex.replace`

```duckstruct nocheck
f replace(self, text: string, with: string): string
```

Returns `text` with the first match replaced by `with`, in which `$1` is the first group's
text (see [Replacement text](#replacement-text)).

```duckstruct
let date = re"(\d{4})-(\d\d)-(\d\d)"

print(date.replace("2024-05-06 2025-01-02", "<$0>"))  // <2024-05-06> 2025-01-02
```

#### `Regex.replace_all`

```duckstruct nocheck
f replace_all(self, text: string, with: string): string
```

Returns `text` with every match replaced by `with`, in which `$1` is the first group's text
(see [Replacement text](#replacement-text)).

```duckstruct
let date = re"(\d{4})-(\d\d)-(\d\d)"

print(date.replace_all("2024-05-06", "$3/$2/$1"))      // 06/05/2024
print(re"a*".replace_all("baaac", "-"))                // -b-c-
```

#### `Regex.split`

```duckstruct nocheck
f split(self, text: string): [string]
```

Returns the pieces of `text` between the matches.

```duckstruct
print(re",\s*".split("a, b,c").join("|"))        // a|b|c
print(re"".split("abc").join("|"))               // |a|b|c|
```

### `RegexError`

```duckstruct nocheck
pub struct RegexError {
  reason: string,
  at: i32,         // which character of the pattern, counted from 0
}
```

What's wrong with a pattern, and at which of its characters. It implements `Error`: its
`message()` is `reason`, then ` at character ` and `at`.

```duckstruct
use regex::{ Regex }

match Regex::compile("(\\d+") {
  Result::Ok { value } => print("compiled"),
  Result::Err { error } => print(error.message()),   // unclosed `(` at character 0
}
```

A literal's are the same, reported when the program is compiled:

```text
error[parse::regex_literal]: this regex literal doesn't compile
 --> src/main.ds:1:17
  |
1 | let r = re"ab(c[d-a]"
  |                 ^ range out of order
```

The reasons are:

- ``"unclosed `(`"``, ``"unclosed `[`"``, ``"unclosed `\x{`"``
- ``"unmatched `)`"``, and ``"unmatched `]`: write `\]` for the character"`` (or `}`)
- ``"a `\` at the end of the pattern"``
- ``"unknown escape `\q`"``, naming it
- ``"backreferences like `\1` aren't supported"``
- ``"expected two hex digits or `{...}` after `\x`"``,
  ``"expected 1 to 6 hex digits in `\x{...}`"``, ``"`\x{...}` isn't a character"``
- ``"write `\[` for a `[` in a class"``
- `"an assertion can't be in a class"`
- `"a range needs a character at each end"`
- `"range out of order"`
- `"nothing to repeat"`
- ``"expected a count like `{2}`, `{2,}` or `{2,5}`: write `\{` for a `{`"``
- `"a count's least is more than its most"`
- `"a count can be at most 1000"`
- `"the pattern is too large"`
- ``"only `(?:...)` groups and flags at the start are supported"``
- ``"flags like `(?i)` go at the start of the pattern"``
- ``"flags are written `(?i)`, `(?ms)` and the like, on their own"``

## Notes

### Literals

A literal's text is the pattern exactly as written: a backslash is the pattern's own, so
`re"\d+\.\d+"` is the pattern `\d+\.\d+`, where a string would need `"\\d+\\.\\d+"`. Only
`\"` is different: it's a `"` in the pattern. A `${` is text too; there are no values in
a literal.

### Syntax

The syntax is a subset of Rust's and Python's:

| Pattern | Matches |
| --- | --- |
| `a`, `é`, `🦆` | that character |
| `.` | any character but a newline (any at all with `(?s)`) |
| `\d`, `\w`, `\s` | an ASCII digit; a letter, digit or `_` in ASCII; a space, tab, `\n`, `\r`, `\f` or `\v` |
| `\D`, `\W`, `\S` | any character the lowercase one doesn't match |
| `[abc]`, `[a-z]`, `[^a-z]` | one of those characters; one in the range; one not in it |
| `\n`, `\t`, `\r`, `\f`, `\v` | a newline, tab, carriage return, form feed, vertical tab |
| `\x41`, `\x{1F986}` | the character with that code, two hex digits or up to six in braces |
| `\.`, `\*`, `\\`, ... | that character: a `\` before anything but a letter or digit |
| `xy` | `x` then `y` |
| `x\|y` | `x`, or else `y` |
| `(x)` | `x`, as a group whose text the match keeps |
| `(?:x)` | `x`, as a group that keeps nothing |
| `x*`, `x+`, `x?` | `x` any number of times, at least once, at most once |
| `x{3}`, `x{2,}`, `x{2,5}` | `x` three times, at least twice, two to five times (counts up to 1000) |
| `x*?`, `x+?`, `x??`, `x{2,5}?` | the same, as few times as will do |
| `^`, `$` | the start, the end of the text (of a line, with `(?m)`) |
| `\b`, `\B` | between a `\w` character and another, or not |

In a class, `\d`, `\w`, `\s` and their capitals add their characters, and a `-` at the
start or end, or a `]` first, is that character. Write `\[` for a `[` in a class.

Flags go at the very start of the pattern, any of them in one group: `(?i)` matches
letters in either case, `(?m)` makes `^` and `$` match at each line's start and end, and
`(?s)` makes `.` match a newline too. `(?ims)` turns all three on.

```duckstruct
print(re"(?i)école".find_all("École école").length())   // 2
print(re"(?m)^\w+$".find_all("one\ntwo three\nfour").length())   // 2
```

Where several matches start at the same place, the pattern's own order decides, as in
Perl, JavaScript and Python: alternatives are tried left to right, `*` takes as much as it
can and `*?` as little. `(a|ab)(c|bcd)` matches `abcd` as `a` and `bcd`. Where a
repeated group can match nothing (`(a|)*`), what it matches follows Rust's `regex` crate,
which can differ from those three.

Backreferences (`\1`), lookaround (`(?=...)`), named groups and Unicode classes
(`\p{L}`) aren't supported, and are errors.

### Empty matches

A pattern that can match nothing (`a*`) matches between characters too.
[`find_all`](#regexfind_all) and the methods built on it ([`split`](#regexsplit),
[`replace_all`](#regexreplace_all)) never return an empty match right where the one before
ended, so each position is a match at most once:

```duckstruct
print(re"a*".replace_all("baaac", "-"))    // -b-c-
print(re"".split("abc").join("|"))         // |a|b|c|
```

### Replacement text

In the replacement that [`replace`](#regexreplace) and [`replace_all`](#regexreplace_all)
take, `$1` is the first group's text, `$2` the second's, and so on; `$0` is the whole
match's. A group that took no part, or one the pattern doesn't have, is `""`. `${1}` is the
same as `$1`, for a group followed by a digit; in a string, write it `\${1}`, since `${`
starts a value there. `$$` is a `$`, and a `$` followed by anything else is itself.

```duckstruct
let date = re"(\d{4})-(\d\d)-(\d\d)"

print(date.replace_all("2024-05-06", "$3/$2/$1"))      // 06/05/2024
print(date.replace("2024-05-06 2025-01-02", "<$0>"))  // <2024-05-06> 2025-01-02
print(re"(\d)".replace_all("1 2", "\${1}0"))          // 10 20
```

## See also

- [Strings](../strings/): `split`, `replace`, `index_of` and the rest, for text that isn't a
  pattern.
