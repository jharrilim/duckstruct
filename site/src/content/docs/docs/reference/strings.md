---
title: Strings
description: The methods every string has.
---

Every string has these methods; they're built in, so they need no `use`. Lengths and
positions count characters, not bytes, so text beyond ASCII works as you'd expect.

| Method | Gives |
|---|---|
| `s.length()` | how many characters |
| `s.slice(start, end)` | the characters from `start` up to `end`; `end` can be left out |
| `s.index_of(t)` | where `t` first starts, or `-1` |
| `s.contains(t)`, `s.starts_with(t)`, `s.ends_with(t)` | whether it does |
| `s.split(sep)` | the pieces between each `sep` (the characters, when `sep` is `""`) |
| `s.chars()` | the characters, as an array |
| `s.trim()` | the string without spaces, tabs or newlines at either end |
| `s.repeat(n)` | `n` copies joined together |
| `s.replace(from, to)` | the string with every `from` swapped for `to` |
| `s.to_number()` | `Option::Some { value }` with the number `s` writes, or `Option::None` |
| `s.to_uppercase()`, `s.to_lowercase()` | the string in upper or lower case |

```duckstruct
let word = "héllo🦆"

print(word.length())            // 6
print(word.slice(1, 4))         // éll
print(word.slice(5))            // 🦆
print(word.index_of("l"))       // 2
print(word.contains("llo"))     // true
print("a,b,c".split(",").length())   // 3
print("  hi \n".trim())         // hi
print("ab".repeat(3))           // ababab
print("a-b-c".replace("-", "+")) // a+b+c
print(word.to_uppercase())      // HÉLLO🦆
for c in "duck".chars() print(c)
```

When the string is known as the program is compiled, so are these methods' results.

## Positions

Positions are rounded down and kept within the string, so `slice` never fails:
`"abc".slice(1, 100)` is `"bc"`, and a negative position means the start.

## Replacing

`replace` swaps every occurrence, left to right, without looking at the text it puts
in: `"aaa".replace("aa", "b")` is `"ba"`. Replacing `""` puts `to` between each two
characters and at both ends: `"abc".replace("", ".")` is `".a.b.c."`.

## Numbers

`to_number` reads a number written in decimal: a `+` or `-` or neither, digits with a
`.` among or after them (`.5` and `5.` are numbers too), and an exponent or none (`e` or
`E`, a sign or none, digits). Anything else gives `Option::None`, spaces included, so
`trim` text first if it may have them. Neither `0x10`, `1_000` nor `Infinity` is a number.

```duckstruct
f add_one(s: string) = match s.to_number() {
  Option::Some { value } => "" + (value + 1),
  Option::None => s + " isn't a number",
}

print(add_one("41"))       // 42
print(add_one(" 2.5 ".trim()))  // 3.5
print(add_one("-1e3"))     // -999
print(add_one("ten"))      // ten isn't a number
```

To turn a number into text, add it to a string: `"" + 42` is `"42"`.

## Case

Case conversion follows Unicode's rules for every language, the same everywhere rather
than for a particular locale. A character can become more than one: `"Straße"` in upper
case is `"STRASSE"`. Each character is converted on its own, so a Greek `Σ` at the end
of a word lowercases to `σ`, not the final form `ς`.

## Where they come from

`replace` and `to_number` are written in Duckstruct, in the [prelude](../prelude/), with
`split` and [`join`](../arrays/). The others are built into the compiler.

## See also

- [Numbers, strings and booleans](../../core-types/#numbers-strings-and-booleans):
  writing strings, their escapes, and putting values in them with `${...}`.
