---
title: Bytes
description: The methods bytes have, and how to make them.
---

`bytes` is raw data: numbers from 0 to 255, as files and binary formats hold them
before anything says they're text. Bytes are immutable, like strings: every method
gives new bytes and leaves the old ones alone.

## Making bytes

| Expression | Gives |
|---|---|
| `b"..."` | the bytes written (see [byte literals](../../core-types/#bytes)) |
| `s.to_bytes()` | a string's UTF-8 bytes |
| `xs.to_bytes()` | an array of numbers as bytes |
| `x.to_le_bytes()`, `x.to_be_bytes()` | a number as the bytes of its type (see [Numbers in bytes](#numbers-in-bytes)) |
| `a + b` | the two joined |

```duckstruct
let greeting = "héllo".to_bytes()
let magic = [202, 254].to_bytes()

print(greeting.length())        // 6: é is two bytes
print((magic + b"!").to_hex())  // cafe21
```

Each number in an array given to `to_bytes()` must be a whole number from 0 to 255.
Any other stops the program, saying which, as an index out of range does: it's a
mistake in the program rather than something to handle.

## Methods

| Method | Gives |
|---|---|
| `b.length()` | how many bytes, an `i32` |
| `b[i]` | the byte at `i`, a `u8` |
| `b.slice(start, end)` | the bytes from `start` up to `end`; `end` can be left out |
| `b.index_of(x)` | where the bytes `x` first start, or `-1`: an `i32` |
| `b.contains(x)`, `b.starts_with(x)`, `b.ends_with(x)` | whether it does |
| `b.split(sep)` | the pieces between each `sep` (each byte on its own, when `sep` is `b""`) |
| `b.to_text()` | a `Result<string, TextError>`: the bytes as UTF-8 text |
| `b.to_text_lossy()` | the bytes as text, with `�` for each part that isn't UTF-8 |
| `b.to_array()` | the bytes as an array of `u8`s |
| `b.to_hex()` | the bytes in lowercase hex, two digits each |
| `for x in b` | each byte, as a `u8` |

```duckstruct
let request = b"GET /index.html HTTP/1.0\r\n"

print(request[0])                           // 71
print(request.starts_with(b"GET "))         // true
let line_end = request.index_of(b"\r\n")
let parts = request.slice(0, line_end).split(b" ")
print(parts[1].to_text_lossy())             // /index.html
print(for x in b"abc" |0| |sum, i| sum + x as i32) // 294
```

A byte is a `u8`, which holds 0 to 255, so a sum of bytes is made in a wider type
with `as`, as above: adding `u8`s past 255 stops the program.

Positions are rounded down and kept within the bytes, as for strings, so `slice` never
fails. Reading past the end with `b[i]` stops the program, as for arrays. When the bytes
are known as the program is compiled, so are these methods' results.

## Numbers in bytes

Binary formats write numbers as the bytes of their type, the least significant byte first
(little-endian, `le`) or last (big-endian, `be`). A number's `to_le_bytes()` and
`to_be_bytes()` give those bytes, and bytes' `read_` methods read one back from a position:

| Method | Gives |
|---|---|
| `x.to_le_bytes()`, `x.to_be_bytes()` | the bytes of `x`'s type: 1 for an `i8` or `u8`, 2 for an `i16`, `u16`, `f16` or `bf16`, 4 for an `i32`, `u32` or `f32`, 8 for an `i64`, `u64`, `f64` or `number` |
| `b.read_u8(at)`, `b.read_i8(at)` | the byte at `at`, as a `u8` or an `i8` |
| `b.read_u16_le(at)`, `b.read_u16_be(at)`, `b.read_i16_le(at)`, `b.read_i16_be(at)` | the 2 bytes from `at`, as a `u16` or an `i16` |
| `b.read_u32_le(at)`, `b.read_u32_be(at)`, `b.read_i32_le(at)`, `b.read_i32_be(at)` | the 4 bytes from `at`, as a `u32` or an `i32` |
| `b.read_u64_le(at)`, `b.read_u64_be(at)`, `b.read_i64_le(at)`, `b.read_i64_be(at)` | the 8 bytes from `at`, as a `u64` or an `i64` |
| `b.read_f16_le(at)`, `b.read_f16_be(at)`, `b.read_bf16_le(at)`, `b.read_bf16_be(at)` | the 2 bytes from `at`, as an `f16` or a `bf16` |
| `b.read_f32_le(at)`, `b.read_f32_be(at)` | the 4 bytes from `at`, as an `f32` |
| `b.read_f64_le(at)`, `b.read_f64_be(at)` | the 8 bytes from `at`, as an `f64` |

```duckstruct
let record = (2u32).to_le_bytes() + 0.5.to_le_bytes()
print(record.to_hex())                    // 02000000000000000000e03f
print(record.read_u32_le(0))              // 2
print(record.read_f64_le(4))              // 0.5
print((258u16).to_be_bytes().to_hex())    // 0102
print(b"\xfe\xff".read_i16_le(0))         // -2
```

A signed integer's bytes are its two's complement, and a float's are its IEEE 754 bits (as
`to_bits` gives them, so every NaN is the same one). Reading bytes that aren't all there
stops the program, as `b[i]` past the end does:

```text
can't read 4 bytes at 3: the bytes' length is 6
```

These come from the [prelude](../prelude/).

## Text

`b.to_text()` gives the bytes as text when they're UTF-8, or else where they stop
being: a `TextError`, which every program has without a `use`.

```duckstruct nocheck
struct TextError { at: number, byte: number }  // where, and the byte there
```

It implements [`Error`](../prelude/#error), so `?` passes it on:

```duckstruct
match b"caf\xc3".to_text() {
  Result::Ok { value } => print(value),
  Result::Err { error } => print(error.message()),
}
// not UTF-8: the character at byte 3 (195) isn't valid
```

`b.to_text_lossy()` always gives text, putting `�` (U+FFFD) for each part that isn't
UTF-8, as web browsers do.

## Things bytes don't do

- `print(b)` and `"${b}"` are errors: write the bytes as text with
  `b.to_text_lossy()`, or as hex with `b.to_hex()`, so the program says which.
- `<`, `>` and the rest compare numbers and strings, not bytes; `==` and `!=` compare
  bytes byte by byte.
- JSON has no form for bytes, so a type with a `bytes` field can't be encoded or
  decoded with [`json`](../json/).

## See also

- [`file`](../file/): `read_bytes` and `write_bytes`.
