# Bitwise operators

Status: done. Users' docs: the site's syntax page (Bitwise operators) and core types page.

For binary formats, flags and masks, and for the code around hashes ([crypto.md](crypto.md)).
Until now a byte's bits could only be had with `/` and `%`.

## Goal

```duckstruct nocheck
let flags = 0b0101u8
print(flags & 0b0100u8)       // 4
print(flags | 0b1000u8)       // 13
print(flags ^ 0xffu8)         // 250
print(~0u32)                  // 4294967295
print(1u32 << 31)             // 2147483648
print(-16 >> 2)               // -4: an i32 keeps its sign
print(0x80000000u32 >> 4)     // 134217728
```

## Decisions

- **`&`, `|`, `^`, `<<`, `>>` and prefix `~`**, as in C, Rust and JavaScript. `~` rather than
  Rust's `!`, which is `boolean`'s "not" here: one operator wouldn't mean two things.
- **On integer types only** (`i8` to `u64`). A float, or `number`, which natively is a float,
  is an error that suggests `as`. `boolean`s have `&&` and `||`.
- **`&`, `|` and `^` take two of the same type**, as `+` does: a flexible literal becomes the
  other side's (`flags & 4`), and an `i32` with a `u8` is an error.
- **A shift gives its left side's type, and its amount may be any integer type**, as in Rust:
  `x << n` with an `x: u64` and an `n: i32` is a `u64`. The amount must be from 0 to one less
  than the type's bits; any other stops the program, and is a compile error when the checker
  knows it, as dividing by zero is.
- **Bits shifted out are gone, not an overflow.** `1u8 << 7 << 1` is 0. That's what shifting is
  for; arithmetic still stops on overflow.
- **`>>` keeps a signed type's sign and fills an unsigned one with 0s**: arithmetic and logical
  shifts, chosen by the type, so there's no `>>>`.
- **`~x` flips every bit of `x`'s type**: `~0u8` is 255, `~0` is -1 (an `i32`). A flexible
  literal is flipped as a signed one, so `let m: u8 = ~0` is an error, as `-1` would be:
  write `~0u8`.
- **Shifting a flexible literal keeps every bit**, as `*` on literals does: `1 << 40` is
  2^40, an `i64` once it settles. It's an overflow when no integer type holds the result,
  and the amount is from 0 to 63.
- **Binary and hex literals** (`0b1010`, `0xff`, with suffixes and `_`), as the examples need.
  An octal one isn't asked for. In hex, letters after the digits that aren't hex digits
  are the suffix, which must be an integer type: `0x1f32` is the number 0x1f32, not an
  `f32`.
- **Precedence is Rust's**: tighter than comparisons, looser than `+` and `-`, and among
  themselves shifts, then `&`, then `^`, then `|`. So `x & mask == 0` is `(x & mask) == 0`,
  unlike C. Ranges stay looser than all of them.
- **`|` ends a loop's head, as it did.** In `for x in xs |init| |acc|`, `while c |init| |s|`, a
  `where` and the starting value, a `|` ends the expression rather than or-ing: write
  `(a | b)` there. Anywhere in brackets is as anywhere else.
- **`<<` and `>>` are tokens of their own**, so `a > > b` isn't a shift. A type that closes two
  argument lists at once (`Task<Result<T, E>>`) still closes them: the inner list takes the
  `>>` for both.
- **Constant values fold**, as arithmetic does: the checker works out `0xf0u8 & 0x3c` while
  compiling.

## The backends

- **JavaScript**: `i8` to `u32` are JS numbers, whose bitwise operators work on 32 bits signed.
  `&`, `|` and `^` are written as they are, with `>>> 0` after them for a `u32` (the others'
  results are already in range); `~` is followed by `& 0xff`, `& 0xffff` or `>>> 0` for the
  unsigned types. Shifts call the runtime's `shl` and `shr`, which check the amount and
  bring the result back to its type: `<< 24 >> 24` for an `i8`, `& 0xff` for a `u8`,
  `>>> 0` for a `u32`, and `>>>` for a `u32`'s `>>`. `i64` and `u64` are `BigInt`s, whose
  operators work on any number of bits: `BigInt.asIntN(64, ...)` or `asUintN` bring them
  back, and the amount is made a `BigInt`.
- **LLVM**: `and`, `or`, `xor`, `shl`, and `ashr` or `lshr` by the type; `~` is `xor` with all
  ones. The amount is checked in its own type (so `256u16` isn't taken as 0 for a `u8`),
  then converted to the left side's width.
  A function's body lowered for numbers whose type isn't known (the `number` copy of
  `f low(v) = v & 0xff`) works them out as JavaScript does, as 32-bit integers; the checker
  lets no float reach it.

## Tests

- Lexing and parsing: the new tokens, precedence, `|` in loop heads, `>>` closing two type
  argument lists, literals.
- The checker: each operator's type, flexible literals, mixing errors, floats and `number`
  refused, folding, shift amounts out of range.
- A program on both backends over every integer type: each operator, signs, the edges of each
  type, `i64` and `u64` beyond 2^53, amounts known only when it runs, and one out of range.
