---
title: Strings
description: The methods every string has.
---

Every string has these methods; they're built in, so they need no `use`. Lengths and
positions count characters, not bytes, so text beyond ASCII works as you'd expect.

| Method | Gives |
|---|---|
| `s.length()` | how many characters |
| `s.is_empty()` | whether it's `""` |
| `s.slice(start, end)` | the characters from `start` up to `end`; `end` can be left out |
| `s.truncate(width)` | the first `width` characters |
| `s.index_of(t, from)` | where the first `t` at or after character `from` starts, or `-1`; `from` can be left out |
| `s.last_index_of(t)` | where the last `t` starts, or `-1` |
| `s.count(t)` | how many times `t` is in it, not overlapping |
| `s.contains(t)`, `s.starts_with(t)`, `s.ends_with(t)` | whether it does |
| `s.starts_with_ignoring_case(t)`, `s.ends_with_ignoring_case(t)`, `s.equals_ignoring_case(t)` | the same, with case ignored |
| `s.split(sep)` | the pieces between each `sep` (the characters, when `sep` is `""`) |
| `s.split_once(sep)` | `Option::Some { value: { before, after } }` around the first `sep`, or `Option::None` |
| `s.split_n(sep, n)` | at most `n` pieces: the last is the rest, `sep`s and all |
| `s.words()` | the pieces between runs of whitespace, none of them empty |
| `s.lines()` | the lines, split at `\n` or `\r\n` |
| `s.chars()` | the characters, as an array |
| `s.trim()`, `s.trim_start()`, `s.trim_end()` | the string without whitespace at both ends, the start, or the end |
| `s.trim_matches(chars)` | the string without any of the characters of `chars` at either end |
| `s.strip_prefix(t)`, `s.strip_suffix(t)` | `Option::Some { value }` with the string without `t` at the start or end, or `Option::None` when it isn't there |
| `s.pad_start(width, fill)`, `s.pad_end(width, fill)` | the string filled to `width` characters with `fill` (a space if left out) at the start or end |
| `s.repeat(n)` | `n` copies joined together |
| `s.replace(from, to)` | the string with every `from` swapped for `to` |
| `s.replace_first(from, to)` | the string with the first `from` swapped for `to` |
| `s.to_number()` | `Option::Some { value }` with the number `s` writes, or `Option::None` |
| `s.to_uppercase()`, `s.to_lowercase()` | the string in upper or lower case |
| `s.code()` | the first character's code point, or `-1` for `""` |

```duckstruct
let word = "héllo🦆"

print(word.length())            // 6
print(word.slice(1, 4))         // éll
print(word.slice(5))            // 🦆
print(word.index_of("l"))       // 2
print(word.index_of("l", 3))    // 3
print(word.last_index_of("l"))  // 3
print(word.count("l"))          // 2
print(word.contains("llo"))     // true
print("a,b,c".split(",").length())   // 3
print("  hi \n".trim())         // hi
print("ab".repeat(3))           // ababab
print("a-b-c".replace("-", "+")) // a+b+c
print("a-b-c".replace_first("-", "+")) // a+b-c
print(word.to_uppercase())      // HÉLLO🦆
print("7".pad_start(3, "0"))    // 007
print("Duck".equals_ignoring_case("DUCK"))  // true
for c in "duck".chars() print(c)
```

When the string is known as the program is compiled, so are these methods' results.

## Positions

Positions are rounded down and kept within the string, so `slice` never fails:
`"abc".slice(1, 100)` is `"bc"`, and a negative position means the start.

## Splitting

`split_once` splits around the first `sep`, and gives `Option::None` when there isn't one.
`split_n` splits at most `n - 1` times and leaves the rest whole:

```duckstruct
f setting(line: string) = match line.split_once("=") {
  Option::Some { value } => value.before.trim() + " is " + value.after.trim(),
  Option::None => line + " sets nothing",
}

print(setting("name = duck"))      // name is duck
print(setting("a=b=c"))            // a is b=c
print(setting("quack"))            // quack sets nothing
print("a:b:c:d".split_n(":", 2))   // ["a", "b:c:d"]
print("  one\ttwo \n three ".words())  // ["one", "two", "three"]
print("a\r\nb\n\nc\n".lines())       // ["a", "b", "", "c"]
```

A `sep` of `""` splits before the first character: `"ab".split_once("")` gives `before`
`""` and `after` `"ab"`. `split_n` with `n` of 1 is the whole string, and below 1 is `[]`.
`lines` has no empty last line after a final line break, and a `\r` on its own doesn't end
one. The lines of `""` are `[]`.

## Trimming and padding

Whitespace, to `trim`, `trim_start`, `trim_end` and `words`, is a space, a tab, `\n`, `\r`,
and the vertical tab and form feed. `trim_matches` takes off the characters you give it
instead, and `strip_prefix` and `strip_suffix` take off a whole string once:

```duckstruct
print("--==duck==--".trim_matches("-="))   // duck
print("  hi  ".trim_start() + "|")         // hi  |

f unquoted(s: string) = match s.strip_prefix("'") {
  Option::Some { value } => value,
  Option::None => s,
}

print(unquoted("'quack"))                  // quack
print("7".pad_start(4, "ab"))              // aba7
print("duck".pad_end(6) + "|")             // duck  |
print("duckling".truncate(4))              // duck
```

A `fill` of several characters is repeated and cut to fit. A `width` no more than the
string's length, or a `fill` of `""`, gives the string as it is.

## Ignoring case

The `_ignoring_case` methods compare the strings as `to_lowercase` makes them, one
character at a time: `"Straße".equals_ignoring_case("STRASSE")` is `false`, as `ß`
lowercases to itself.

## Code points

`s.code()` is the code point of the first character: `"é".code()` is `233`. `from_code(n)`
is a function, not a method, and gives the character with code point `n`. A number that
isn't a code point (below 0, above `0x10FFFF`, a surrogate, or not whole) gives U+FFFD, the
replacement character `�`:

```duckstruct
print("🦆".code())             // 129414
print(from_code(129414))       // 🦆
print(from_code(-1).code())    // 65533
```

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

## Numbers as text

To turn a number into text, add it to a string: `"" + 42` is `"42"`. Two methods of
numbers write it in other ways:

| Method | Gives |
|---|---|
| `x.to_fixed(places)` | the number with `places` digits after the point (0 to 100) |
| `x.to_hex()` | the number rounded toward zero, in lowercase hex, with `-` before a negative one |

```duckstruct
print(3.14159.to_fixed(2))        // 3.14
print((2).to_fixed(1))            // 2.0
print((255).to_hex())             // ff
print((255).to_hex().pad_start(4, "0"))  // 00ff
```

`to_fixed` rounds the number's exact value, and a tie to the even digit, as C's `printf`
does: `0.125.to_fixed(2)` is `"0.12"` and `2.5.to_fixed(0)` is `"2"`. As `0.1` is a little
more than a tenth, `0.1.to_fixed(20)` is `"0.10000000000000000555"`. It never writes an
exponent. Both methods write `NaN` and the infinities as `print` writes them.

## Case

Case conversion follows Unicode's rules for every language, the same everywhere rather
than for a particular locale. A character can become more than one: `"Straße"` in upper
case is `"STRASSE"`. Each character is converted on its own, so a Greek `Σ` at the end
of a word lowercases to `σ`, not the final form `ς`.

## Where they come from

`length`, `slice`, `index_of`, `contains`, `starts_with`, `ends_with`, `split`, `chars`,
`trim`, `trim_start`, `trim_end`, `repeat`, the case conversions and `to_bytes` are built
into the compiler. The rest are written in Duckstruct, in the [prelude](../prelude/), with
them and [`join`](../arrays/).

## See also

- [Numbers, strings and booleans](../../core-types/#numbers-strings-and-booleans):
  writing strings, their escapes, and putting values in them with `${...}`.
