# The rest of the string toolkit

Status: built, all four steps. Users' docs: the reference pages (`site/.../reference/strings.md`,
`prelude.md`).

Asked for in [jharrilim/duckstruct#65](https://github.com/jharrilim/duckstruct/issues/65): the
string verbs programs write by hand after the core ones, code points, and numbers written to a
number of decimal places. A `printf`-style `format("{:.2}", [x])` is left out:
`"${x.to_fixed(2)}"` and `pad_start` cover what it would, without a mini-language to learn.

## The API

All methods, with no `use`:

| Method | Gives |
| --- | --- |
| `s.trim_start()`, `s.trim_end()` | `s` without whitespace at that end (the same six characters as `trim`) |
| `s.trim_matches(chars)` | `s` without any of the characters of `chars` at either end |
| `s.split(sep, times)` | with `times`, split at most that many times: the last piece is the rest, `sep`s and all |
| `s.words()` | the pieces between runs of whitespace, none empty |
| `s.lines()` | the lines: split at `\n` or `\r\n`, no empty last one after a final line break |
| `s.index_of(t, from = 0)` | the first `t` at or after character `from`, or -1 |
| `s.last_index_of(t)` | where the last `t` starts, or -1 |
| `s.count(t)` | how many `t`s, not overlapping |
| `s.replace_first(from, to)` | `s` with the first `from` as `to` |
| `s.starts_with_ignoring_case(t)`, `s.ends_with_ignoring_case(t)`, `s.equals_ignoring_case(t)` | as `to_lowercase` makes them |
| `s.pad_start(width, fill = " ")`, `s.pad_end(width, fill = " ")` | `s` filled to `width` characters with `fill`, at that end |
| `s.strip_prefix(t)`, `s.strip_suffix(t)` | `Option<string>`: `s` without `t`, when it has it there |
| `s.truncate(width)` | `s`'s first `width` characters |
| `s.is_empty()` | whether `s` is `""` |
| `s.code()` | the first character's code point, an `i32`, or -1 for `""` |
| `from_code(n)` | the character with code point `n`, a function (no string to call it on) |
| `x.to_fixed(places)` | the number with `places` digits after the point |
| `x.to_hex()` | a whole number in hex |

## Decisions

- **In the prelude where it can be.** Most are a few lines over `split`, `index_of`, `slice` and
  `length` (`count`, `replace_first`, `pad_start`, `lines`), so both backends agree without code
  of their own. Built in: `trim_start` and `trim_end` (beside `trim`), `index_of`'s `from` and
  `split`'s `times`. `code`, `from_code` and `to_fixed` are prelude code over leaves both backends implement
  (`__code_of` and `__from_code`, which `json` has too, and `__fixed`), as they need what the
  language can't write. The methods that give an `Option` (`strip_prefix`, `strip_suffix`) are a
  trait of their own, so a program's own `Option` hides only them.
- **Positions and widths count characters** (code points), as every string method does.
- **One `split`, with how many times to split.** `s.split(sep, times)` splits at most `times`
  times, from the start, and the last piece is the rest; without `times` it splits at every `sep`,
  as before. `times` counts the cuts, so `s.split("=", 1)` is the two sides of the first `=`
  (`[s]` without one), read with an array pattern: `[name, value] => ...`. It's what a
  `split_once` giving `Option<{ before, after }>` and a `split_n` counting pieces would have been,
  as one method. `times` is rounded down; 0 or less gives `[s]`. With a `sep` of `""` the first
  `times` characters are pieces of their own.
- **Edge cases, defined:** a `sep` or `t` of `""`: `count` gives 0, `replace_first` puts `to` in front, `last_index_of` gives the length, `strip_prefix` gives
  `s`. `pad_start` with `fill` of `""`,
  or a `width` not above the length, gives `s`; a `fill` of several characters is repeated and
  cut to fit (`"7".pad_start(4, "ab")` is `"aba7"`). `lines` of `""` is `[]`; a lone `\r` isn't a
  line break. `truncate` below 0 is `""`.
- **Whitespace is `trim`'s six characters** (space, `\t`, `\n`, `\r`, `\v`, `\f`), for
  `trim_start`, `trim_end` and `words`. Unicode's other spaces are for
  [#56](https://github.com/jharrilim/duckstruct/issues/56).
- **Ignoring case is comparing `to_lowercase`s**, character by character as `to_lowercase` maps
  them: no locale, and no folding (`ß` isn't `ss`).
- **Code points:** `code()` on `""` is -1, as `index_of` gives for nothing found. `from_code` of a
  number that isn't a code point (below 0, above `0x10FFFF`, a surrogate, not whole) is U+FFFD
  (`�`), as text that isn't UTF-8 reads.
- **`to_fixed` rounds the number's exact value**, half to even at an exact tie, as C's `printf`
  does: `(0.125).to_fixed(2)` is `"0.12"`, `(2.5).to_fixed(0)` is `"2"`. (JavaScript's own
  `toFixed` rounds a tie up, so the JavaScript backend works it out from the exact digits.)
  `places` is from 0 to 100 (rounded down, and clamped). Every digit is written, never an
  exponent: 10²¹ `.to_fixed(1)` is `"1000000000000000000000.0"`. `NaN` and the infinities are
  written as `print` writes them, and `-0` as `0` is (`"0.00"`); a negative number that rounds to
  0 keeps its sign (`(-0.001).to_fixed(2)` is `"-0.00"`), as `printf` writes it.
- **`to_hex` is of the number rounded toward zero**, lowercase, with `-` before a negative one:
  `(255).to_hex()` is `"ff"`, `(-1.9).to_hex()` is `"-1"`, and `NaN` and the infinities are
  written as `print` writes them. Hex digits with padding are `n.to_hex().pad_start(4, "0")`.
- **Names spelled out**, as Duckstruct's others are: `words`, not
  `split_whitespace`; `equals_ignoring_case`.

## Tests

- A program for each step on both backends, with inputs read at runtime so nothing is folded:
  `""`, non-ASCII text, separators of several characters, each edge case above.
- `to_fixed` against C's `printf` for ties, large and tiny numbers.
- The checker folding known inputs, and the error for a wrong argument.

## Steps

1. The prelude methods.
2. The built-ins: `trim_start`, `trim_end`, `index_of`'s `from`, `code`, `from_code`.
3. Numbers: `to_fixed`, `to_hex`.
4. Docs: the strings page (numbers as text included) and the prelude page.
