---
title: Strings
description: The methods every string has.
tableOfContents:
  maxHeadingLevel: 4
---

The methods every string has. They're built in, so they need no `use`. Lengths and positions
count characters (Unicode code points), not bytes, so text beyond ASCII works as you'd expect.

**Backends:** both. When the string and arguments are known as the program is compiled, so
are these methods' results.

```duckstruct
let word = "héllo🦆"

print(word.length())            // 6
print(word.slice(1, 4))         // éll
print(word.index_of("l"))       // 2
print(word.contains("llo"))     // true
print(word.to_uppercase())      // HÉLLO🦆
print("a,b,c".split(","))       // ["a", "b", "c"]
for c in "duck".chars() print(c)
```

## Index

### Methods

| Name | Description |
| --- | --- |
| [`chars`](#chars) | Returns the characters, as an array of one-character strings. |
| [`code`](#code) | Returns the code point of the first character, or `-1` for `""`. |
| [`contains`](#contains) | Returns whether `t` is in the string. |
| [`count`](#count) | Returns how many times `t` is in the string, not overlapping. |
| [`ends_with`](#ends_with) | Returns whether the string ends with `t`. |
| [`ends_with_ignoring_case`](#ends_with_ignoring_case) | Returns whether the string ends with `t`, with case ignored as `equals_ignoring_case` ignores it. |
| [`equals_ignoring_case`](#equals_ignoring_case) | Returns whether the strings are equal, with case ignored. |
| [`index_of`](#index_of) | Returns where the first `t` at or after character `from` starts, or `-1` when there's none. |
| [`is_empty`](#is_empty) | Returns whether the string is `""`. |
| [`last_index_of`](#last_index_of) | Returns where the last `t` starts, or `-1` when there's none. |
| [`length`](#length) | Returns how many characters the string has. |
| [`lines`](#lines) | Returns the lines, split at `\n` or `\r\n`. |
| [`pad_end`](#pad_end) | Returns the string filled to `width` characters with `fill` at the end. |
| [`pad_start`](#pad_start) | Returns the string filled to `width` characters with `fill` at the start, by the same rules as `pad_end`. |
| [`repeat`](#repeat) | Returns `n` copies of the string joined together. |
| [`replace`](#replace) | Returns the string with every `from` swapped for `to`. |
| [`replace_first`](#replace_first) | Returns the string with the first `from` swapped for `to`. |
| [`slice`](#slice) | Returns the characters from `start` up to, not including, `end`, or to the end of the string when `end` is left out. |
| [`split`](#split) | Returns the pieces between each `sep`. |
| [`starts_with`](#starts_with) | Returns whether the string starts with `t`. |
| [`starts_with_ignoring_case`](#starts_with_ignoring_case) | Returns whether the string starts with `t`, with case ignored as `equals_ignoring_case` ignores it. |
| [`strip_prefix`](#strip_prefix) | Returns `Option::Some` with the string without `t` at the start, or `Option::None` when it doesn't start with `t`. |
| [`strip_suffix`](#strip_suffix) | Returns `Option::Some` with the string without `t` at the end, or `Option::None` when it doesn't end with `t`. |
| [`to_bytes`](#to_bytes) | Returns the string's UTF-8 bytes. |
| [`to_lowercase`](#to_lowercase) | Returns the string in lower case. |
| [`to_number`](#to_number) | Returns `Option::Some` with the number the string writes in decimal, or `Option::None`. |
| [`to_uppercase`](#to_uppercase) | Returns the string in upper case. |
| [`trim`](#trim) | Returns the string without whitespace at either end. |
| [`trim_end`](#trim_end) | Returns the string without whitespace at the end. |
| [`trim_matches`](#trim_matches) | Returns the string without any of the characters of `chars` at either end. |
| [`trim_start`](#trim_start) | Returns the string without whitespace at the start. |
| [`truncate`](#truncate) | Returns the first `width` characters. |
| [`words`](#words) | Returns the pieces between runs of whitespace. |

### Functions

| Name | Description |
| --- | --- |
| [`from_code`](#from_code) | Returns the character with code point `n`. |

### Methods on numbers

| Name | Description |
| --- | --- |
| [`number.to_fixed`](#numberto_fixed) | Returns the number with `places` digits after the point, from 0 to 100. |
| [`number.to_hex`](#numberto_hex) | Returns the number rounded toward zero, in lowercase hex, with `-` before a negative one. |

## Methods

### `chars`

```duckstruct nocheck
f chars(self): [string]
```

Returns the characters, as an array of one-character strings.

```duckstruct
print("duck".chars())          // ["d", "u", "c", "k"]
```

### `code`

```duckstruct nocheck
f code(self): i32
```

Returns the code point of the first character, or `-1` for `""`. [`from_code`](#from_code)
goes the other way.

```duckstruct
print("é".code())              // 233
print("🦆".code())             // 129414
```

### `contains`

```duckstruct nocheck
f contains(self, t: string): boolean
```

Returns whether `t` is in the string. Every string contains `""`.

```duckstruct
print("héllo".contains("llo"))   // true
```

### `count`

```duckstruct nocheck
f count(self, t: string): i32
```

Returns how many times `t` is in the string, not overlapping. The count of `""` is 0.

```duckstruct
print("hello".count("l"))      // 2
print("aaaa".count("aa"))      // 2
```

### `ends_with`

```duckstruct nocheck
f ends_with(self, t: string): boolean
```

Returns whether the string ends with `t`.

### `ends_with_ignoring_case`

```duckstruct nocheck
f ends_with_ignoring_case(self, t: string): boolean
```

Returns whether the string ends with `t`, with case ignored as
[`equals_ignoring_case`](#equals_ignoring_case) ignores it.

### `equals_ignoring_case`

```duckstruct nocheck
f equals_ignoring_case(self, t: string): boolean
```

Returns whether the strings are equal, with case ignored.

It compares the strings as [`to_lowercase`](#to_lowercase) makes them, one character at a
time: `"Straße".equals_ignoring_case("STRASSE")` is `false`, as `ß` lowercases to itself.

```duckstruct
print("Duck".equals_ignoring_case("DUCK"))  // true
```

### `index_of`

```duckstruct nocheck
f index_of(self, t: string, from: number = 0): i32
```

Returns where the first `t` at or after character `from` starts, or `-1` when there's none.
`from` is a [position](#positions).

```duckstruct
print("héllo".index_of("l"))       // 2
print("héllo".index_of("l", 3))    // 3
print("héllo".index_of("z"))       // -1
```

### `is_empty`

```duckstruct nocheck
f is_empty(self): boolean
```

Returns whether the string is `""`.

### `last_index_of`

```duckstruct nocheck
f last_index_of(self, t: string): i32
```

Returns where the last `t` starts, or `-1` when there's none.

```duckstruct
print("héllo".last_index_of("l"))  // 3
```

### `length`

```duckstruct nocheck
f length(self): i32
```

Returns how many characters the string has.

```duckstruct
print("héllo🦆".length())      // 6
```

### `lines`

```duckstruct nocheck
f lines(self): [string]
```

Returns the lines, split at `\n` or `\r\n`.

There's no empty last line after a final line break, and a `\r` on its own doesn't end one.
The lines of `""` are `[]`.

```duckstruct
print("a\r\nb\n\nc\n".lines())     // ["a", "b", "", "c"]
```

### `pad_end`

```duckstruct nocheck
f pad_end(self, width: number, fill: string = " "): string
```

Returns the string filled to `width` characters with `fill` at the end.

A `fill` of several characters is repeated and cut to fit. A `width` no more than the string's
length, or a `fill` of `""`, returns the string as it is.

```duckstruct
print("duck".pad_end(6) + "|")     // duck  |
```

### `pad_start`

```duckstruct nocheck
f pad_start(self, width: number, fill: string = " "): string
```

Returns the string filled to `width` characters with `fill` at the start, by the same rules as
[`pad_end`](#pad_end).

```duckstruct
print("7".pad_start(3, "0"))       // 007
print("7".pad_start(4, "ab"))      // aba7
```

### `repeat`

```duckstruct nocheck
f repeat(self, n: number): string
```

Returns `n` copies of the string joined together. `n` is rounded down, and one of 0 or less
returns `""`.

```duckstruct
print("ab".repeat(3))              // ababab
```

### `replace`

```duckstruct nocheck
f replace(self, from: string, to: string): string
```

Returns the string with every `from` swapped for `to`.

It swaps left to right, without looking at the text it puts in: `"aaa".replace("aa", "b")` is
`"ba"`. Replacing `""` puts `to` between each two characters and at both ends:
`"abc".replace("", ".")` is `".a.b.c."`.

```duckstruct
print("a-b-c".replace("-", "+"))   // a+b+c
```

### `replace_first`

```duckstruct nocheck
f replace_first(self, from: string, to: string): string
```

Returns the string with the first `from` swapped for `to`.

```duckstruct
print("a-b-c".replace_first("-", "+"))   // a+b-c
```

### `slice`

```duckstruct nocheck
f slice(self, start: number): string
f slice(self, start: number, end: number): string
```

Returns the characters from `start` up to, not including, `end`, or to the end of the string
when `end` is left out. Both are [positions](#positions), so `slice` never fails.

```duckstruct
print("héllo🦆".slice(1, 4))       // éll
print("héllo🦆".slice(5))          // 🦆
print("abc".slice(1, 100))         // bc
```

### `split`

```duckstruct nocheck
f split(self, sep: string): [string]
f split(self, sep: string, times: number): [string]
```

Returns the pieces between each `sep`, or the characters when `sep` is `""`.

Given `times`, it splits at most that many times, from the start, and leaves the rest whole in
the last piece. `times` is rounded down, and a `times` of 0 or less returns the whole string,
as one piece. With a `sep` of `""`, the first `times` characters are pieces of their own:
`"duck".split("", 2)` is `["d", "u", "ck"]`.

```duckstruct
f setting(line: string) = match line.split("=", 1) {
  [name, value] => name.trim() + " is " + value.trim(),
  _ => line + " sets nothing",
}

print(setting("name = duck"))      // name is duck
print(setting("a=b=c"))            // a is b=c
print(setting("quack"))            // quack sets nothing
print("a:b:c:d".split(":", 2))     // ["a", "b", "c:d"]
```

### `starts_with`

```duckstruct nocheck
f starts_with(self, t: string): boolean
```

Returns whether the string starts with `t`.

### `starts_with_ignoring_case`

```duckstruct nocheck
f starts_with_ignoring_case(self, t: string): boolean
```

Returns whether the string starts with `t`, with case ignored as
[`equals_ignoring_case`](#equals_ignoring_case) ignores it.

### `strip_prefix`

```duckstruct nocheck
f strip_prefix(self, t: string): Option<string>
```

Returns `Option::Some` with the string without `t` at the start, or `Option::None` when it
doesn't start with `t`. It takes `t` off once.

```duckstruct
f unquoted(s: string) = match s.strip_prefix("'") {
  Option::Some { value } => value,
  Option::None => s,
}

print(unquoted("'quack"))          // quack
print(unquoted("quack"))           // quack
```

### `strip_suffix`

```duckstruct nocheck
f strip_suffix(self, t: string): Option<string>
```

Returns `Option::Some` with the string without `t` at the end, or `Option::None` when it
doesn't end with `t`. It takes `t` off once.

### `to_bytes`

```duckstruct nocheck
f to_bytes(self): bytes
```

Returns the string's UTF-8 bytes. See [Bytes](../bytes/).

### `to_lowercase`

```duckstruct nocheck
f to_lowercase(self): string
```

Returns the string in lower case, by the rules in [Case](#case).

### `to_number`

```duckstruct nocheck
f to_number(self): Option<f64>
```

Returns `Option::Some` with the number the string writes in decimal, or `Option::None`.

A number is a `+` or `-` or neither, digits with a `.` among or after them (`.5` and `5.` are
numbers too), and an exponent or none (`e` or `E`, a sign or none, digits). Anything else is
`Option::None`, spaces included, so [`trim`](#trim) text first if it may have them. Neither
`0x10`, `1_000` nor `Infinity` is a number.

```duckstruct
f add_one(s: string) = match s.to_number() {
  Option::Some { value } => "" + (value + 1),
  Option::None => s + " isn't a number",
}

print(add_one("41"))               // 42
print(add_one(" 2.5 ".trim()))     // 3.5
print(add_one("-1e3"))             // -999
print(add_one("ten"))              // ten isn't a number
```

### `to_uppercase`

```duckstruct nocheck
f to_uppercase(self): string
```

Returns the string in upper case, by the rules in [Case](#case). A character can become more
than one: `"Straße"` in upper case is `"STRASSE"`.

```duckstruct
print("héllo🦆".to_uppercase())    // HÉLLO🦆
```

### `trim`

```duckstruct nocheck
f trim(self): string
```

Returns the string without [whitespace](#whitespace) at either end.

```duckstruct
print("  hi \n".trim())            // hi
```

### `trim_end`

```duckstruct nocheck
f trim_end(self): string
```

Returns the string without [whitespace](#whitespace) at the end.

### `trim_matches`

```duckstruct nocheck
f trim_matches(self, chars: string): string
```

Returns the string without any of the characters of `chars` at either end.

```duckstruct
print("--==duck==--".trim_matches("-="))   // duck
```

### `trim_start`

```duckstruct nocheck
f trim_start(self): string
```

Returns the string without [whitespace](#whitespace) at the start.

```duckstruct
print("  hi  ".trim_start() + "|")         // hi  |
```

### `truncate`

```duckstruct nocheck
f truncate(self, width: number): string
```

Returns the first `width` characters: `s.slice(0, width)`.

```duckstruct
print("duckling".truncate(4))      // duck
```

### `words`

```duckstruct nocheck
f words(self): [string]
```

Returns the pieces between runs of [whitespace](#whitespace), none of them empty.

```duckstruct
print("  one\ttwo \n three ".words())  // ["one", "two", "three"]
```

## Functions

### `from_code`

```duckstruct nocheck
f from_code(n: number): string
```

Returns the character with code point `n`. It's in the [prelude](../prelude/), so it needs no
`use`.

A number that isn't a code point (below 0, above `0x10FFFF`, a surrogate, or not whole)
returns U+FFFD, the replacement character `�`.

```duckstruct
print(from_code(129414))           // 🦆
print(from_code(-1).code())        // 65533
```

## Methods on numbers

To turn a number into text, add it to a string: `"" + 42` is `"42"`. These two methods write it
in other ways.

### `number.to_fixed`

```duckstruct nocheck
f to_fixed(self, places: number): string
```

Returns the number with `places` digits after the point, from 0 to 100.

It rounds the number's exact value, and a tie to the even digit, as C's `printf` does:
`0.125.to_fixed(2)` is `"0.12"` and `2.5.to_fixed(0)` is `"2"`. As `0.1` is a little more than
a tenth, `0.1.to_fixed(20)` is `"0.10000000000000000555"`. It never writes an exponent, and
writes `NaN` and the infinities as `print` writes them.

```duckstruct
print(3.14159.to_fixed(2))         // 3.14
print((2).to_fixed(1))             // 2.0
```

### `number.to_hex`

```duckstruct nocheck
f to_hex(self): string
```

Returns the number rounded toward zero, in lowercase hex, with `-` before a negative one. It
writes `NaN` and the infinities as `print` writes them.

```duckstruct
print((255).to_hex())                    // ff
print((255).to_hex().pad_start(4, "0"))  // 00ff
```

## Notes

### Positions

Positions are rounded down and kept within the string: a position past the end means the end,
and a negative one means the start. So `"abc".slice(1, 100)` is `"bc"`.

### Whitespace

Whitespace, to [`trim`](#trim), [`trim_start`](#trim_start), [`trim_end`](#trim_end) and
[`words`](#words), is a space, a tab, `\n`, `\r`, and the vertical tab and form feed.

### Case

Case conversion follows Unicode's rules for every language, the same everywhere rather than
for a particular locale. A character can become more than one: `"Straße"` in upper case is
`"STRASSE"`. Each character is converted on its own, so a Greek `Σ` at the end of a word
lowercases to `σ`, not the final form `ς`.

### Escapes

A string literal's escapes are `\n`, `\t`, `\r`, `\0` (NUL), `\\`, `\"`, `\$`, `\xNN`
(an ASCII character, `\x00` to `\x7f`) and `\u{N}` (any Unicode character, one to six hex
digits); any other escape is a compile error. See
[Escapes](../../core-types/#escapes). A string can hold a NUL: the methods treat it as a
character like any other, in both backends.

```duckstruct
print("a\0b".length())                    // 3
print("a\0b".split("\0"))                 // ["a", "b"]
print("\u{e9}".to_bytes().to_array())      // [195, 169]
```

### Where they come from

`length`, `slice`, `index_of`, `contains`, `starts_with`, `ends_with`, `split`, `chars`,
`trim`, `trim_start`, `trim_end`, `repeat`, the case conversions and `to_bytes` are built into
the compiler. The rest are written in duckstruct, in the [prelude](../prelude/), with them and
[`join`](../arrays/).

## See also

- [Numbers, strings and booleans](../../core-types/#numbers-strings-and-booleans): writing
  strings, their escapes, and putting values in them with `${...}`.
- [Arrays](../arrays/): `join`, which puts strings back together.
- [`regex`](../regex/): finding, splitting and replacing by pattern.
