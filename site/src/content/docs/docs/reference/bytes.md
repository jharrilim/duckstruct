---
title: Bytes
description: The methods bytes have, and how to make them.
tableOfContents:
  maxHeadingLevel: 4
---

`bytes` is raw data: numbers from 0 to 255, as files and binary formats hold them
before anything says they're text. Its methods are built in, so they need no `use`. Bytes are
immutable, like strings: every method returns new bytes and leaves the old ones alone.
Positions and lengths count bytes.

**Backends:** both. When the bytes are known as the program is compiled, so are these
methods' results.

`b"..."` writes bytes, and a string's [`to_bytes()`](../strings/#to_bytes) and an array's
[`to_bytes()`](../arrays/#to_bytes) make them: see [Making bytes](#making-bytes).

```duckstruct
let request = b"GET /index.html HTTP/1.0\r\n"

print(request[0])                           // 71
print(request.starts_with(b"GET "))         // true
let line_end = request.index_of(b"\r\n")
let parts = request.slice(0, line_end).split(b" ")
print(parts[1].to_text_lossy())             // /index.html
```

## Index

### Methods

| Name | Description |
| --- | --- |
| [`contains`](#contains) | Returns whether the bytes `x` are in the bytes. |
| [`ends_with`](#ends_with) | Returns whether the bytes end with `x`. |
| [`index_of`](#index_of) | Returns where the bytes `x` first start, or `-1`. |
| [`length`](#length) | Returns how many bytes there are. |
| [`read_bf16_be`](#read_bf16_be) | Reads the 2 bytes from `at` as a big-endian `bf16`. |
| [`read_bf16_le`](#read_bf16_le) | Reads the 2 bytes from `at` as a little-endian `bf16`. |
| [`read_bf16s_be`](#read_bf16s_be) | Reads `count` big-endian `bf16`s from `at`. |
| [`read_bf16s_le`](#read_bf16s_le) | Reads `count` little-endian `bf16`s from `at`. |
| [`read_f16_be`](#read_f16_be) | Reads the 2 bytes from `at` as a big-endian `f16`. |
| [`read_f16_le`](#read_f16_le) | Reads the 2 bytes from `at` as a little-endian `f16`. |
| [`read_f16s_be`](#read_f16s_be) | Reads `count` big-endian `f16`s from `at`. |
| [`read_f16s_le`](#read_f16s_le) | Reads `count` little-endian `f16`s from `at`. |
| [`read_f32_be`](#read_f32_be) | Reads the 4 bytes from `at` as a big-endian `f32`. |
| [`read_f32_le`](#read_f32_le) | Reads the 4 bytes from `at` as a little-endian `f32`. |
| [`read_f32s_be`](#read_f32s_be) | Reads `count` big-endian `f32`s from `at`. |
| [`read_f32s_le`](#read_f32s_le) | Reads `count` little-endian `f32`s from `at`. |
| [`read_f64_be`](#read_f64_be) | Reads the 8 bytes from `at` as a big-endian `f64`. |
| [`read_f64_le`](#read_f64_le) | Reads the 8 bytes from `at` as a little-endian `f64`. |
| [`read_f64s_be`](#read_f64s_be) | Reads `count` big-endian `f64`s from `at`. |
| [`read_f64s_le`](#read_f64s_le) | Reads `count` little-endian `f64`s from `at`. |
| [`read_i16_be`](#read_i16_be) | Reads the 2 bytes from `at` as a big-endian `i16`. |
| [`read_i16_le`](#read_i16_le) | Reads the 2 bytes from `at` as a little-endian `i16`. |
| [`read_i16s_be`](#read_i16s_be) | Reads `count` big-endian `i16`s from `at`. |
| [`read_i16s_le`](#read_i16s_le) | Reads `count` little-endian `i16`s from `at`. |
| [`read_i32_be`](#read_i32_be) | Reads the 4 bytes from `at` as a big-endian `i32`. |
| [`read_i32_le`](#read_i32_le) | Reads the 4 bytes from `at` as a little-endian `i32`. |
| [`read_i32s_be`](#read_i32s_be) | Reads `count` big-endian `i32`s from `at`. |
| [`read_i32s_le`](#read_i32s_le) | Reads `count` little-endian `i32`s from `at`. |
| [`read_i64_be`](#read_i64_be) | Reads the 8 bytes from `at` as a big-endian `i64`. |
| [`read_i64_le`](#read_i64_le) | Reads the 8 bytes from `at` as a little-endian `i64`. |
| [`read_i64s_be`](#read_i64s_be) | Reads `count` big-endian `i64`s from `at`. |
| [`read_i64s_le`](#read_i64s_le) | Reads `count` little-endian `i64`s from `at`. |
| [`read_i8`](#read_i8) | Reads the byte at `at` as an `i8`. |
| [`read_i8s`](#read_i8s) | Reads `count` `i8`s from `at`. |
| [`read_u16_be`](#read_u16_be) | Reads the 2 bytes from `at` as a big-endian `u16`. |
| [`read_u16_le`](#read_u16_le) | Reads the 2 bytes from `at` as a little-endian `u16`. |
| [`read_u16s_be`](#read_u16s_be) | Reads `count` big-endian `u16`s from `at`. |
| [`read_u16s_le`](#read_u16s_le) | Reads `count` little-endian `u16`s from `at`. |
| [`read_u32_be`](#read_u32_be) | Reads the 4 bytes from `at` as a big-endian `u32`. |
| [`read_u32_le`](#read_u32_le) | Reads the 4 bytes from `at` as a little-endian `u32`. |
| [`read_u32s_be`](#read_u32s_be) | Reads `count` big-endian `u32`s from `at`. |
| [`read_u32s_le`](#read_u32s_le) | Reads `count` little-endian `u32`s from `at`. |
| [`read_u64_be`](#read_u64_be) | Reads the 8 bytes from `at` as a big-endian `u64`. |
| [`read_u64_le`](#read_u64_le) | Reads the 8 bytes from `at` as a little-endian `u64`. |
| [`read_u64s_be`](#read_u64s_be) | Reads `count` big-endian `u64`s from `at`. |
| [`read_u64s_le`](#read_u64s_le) | Reads `count` little-endian `u64`s from `at`. |
| [`read_u8`](#read_u8) | Reads the byte at `at` as a `u8`. |
| [`read_u8s`](#read_u8s) | Reads `count` `u8`s from `at`. |
| [`slice`](#slice) | Returns the bytes from `start` up to `end`. |
| [`split`](#split) | Returns the pieces between each `sep`. |
| [`starts_with`](#starts_with) | Returns whether the bytes start with `x`. |
| [`to_array`](#to_array) | Returns the bytes as an array of `u8`s. |
| [`to_hex`](#to_hex) | Returns the bytes in lowercase hex, two digits each. |
| [`to_text`](#to_text) | Returns the bytes as UTF-8 text, or where they stop being UTF-8. |
| [`to_text_lossy`](#to_text_lossy) | Returns the bytes as text, with `�` for each part that isn't UTF-8. |

### Types

| Name | Description |
| --- | --- |
| [`TextError`](#texterror) | Says where bytes stop being UTF-8 text. |

### Methods on numbers

| Name | Description |
| --- | --- |
| [`number.to_be_bytes`](#numberto_be_bytes) | Returns the number as the bytes of its type, the most significant first. |
| [`number.to_le_bytes`](#numberto_le_bytes) | Returns the number as the bytes of its type, the least significant first. |

## Methods

### `contains`

```duckstruct nocheck
f contains(self, x: bytes): boolean
```

Returns whether the bytes `x` are in the bytes. Any bytes contain `b""`.

```duckstruct
print(b"duckling".contains(b"kli"))   // true
```

### `ends_with`

```duckstruct nocheck
f ends_with(self, x: bytes): boolean
```

Returns whether the bytes end with `x`.

```duckstruct
print(b"photo.png".ends_with(b".png"))   // true
```

### `index_of`

```duckstruct nocheck
f index_of(self, x: bytes): i32
```

Returns where the bytes `x` first start, or `-1`.

It's `-1` when they're not there.

```duckstruct
print(b"GET / HTTP/1.0\r\n".index_of(b"\r\n"))   // 14
print(b"abc".index_of(b"z"))                     // -1
```

### `length`

```duckstruct nocheck
f length(self): i32
```

Returns how many bytes there are.

```duckstruct
print("héllo".to_bytes().length())   // 6
```

### `read_bf16_be`

```duckstruct nocheck
f read_bf16_be(self, at: i32): bf16
```

Reads the 2 bytes from `at` as a big-endian `bf16`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 2 bytes from `at`.

### `read_bf16_le`

```duckstruct nocheck
f read_bf16_le(self, at: i32): bf16
```

Reads the 2 bytes from `at` as a little-endian `bf16`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 2 bytes from `at`.

### `read_bf16s_be`

```duckstruct nocheck
f read_bf16s_be(self, at: i32, count: i32): [bf16]
```

Reads `count` big-endian `bf16`s one after another from `at`, 2 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 2` bytes from `at`, or `count` is negative.

### `read_bf16s_le`

```duckstruct nocheck
f read_bf16s_le(self, at: i32, count: i32): [bf16]
```

Reads `count` little-endian `bf16`s one after another from `at`, 2 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 2` bytes from `at`, or `count` is negative.

### `read_f16_be`

```duckstruct nocheck
f read_f16_be(self, at: i32): f16
```

Reads the 2 bytes from `at` as a big-endian `f16`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 2 bytes from `at`.

### `read_f16_le`

```duckstruct nocheck
f read_f16_le(self, at: i32): f16
```

Reads the 2 bytes from `at` as a little-endian `f16`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 2 bytes from `at`.

### `read_f16s_be`

```duckstruct nocheck
f read_f16s_be(self, at: i32, count: i32): [f16]
```

Reads `count` big-endian `f16`s one after another from `at`, 2 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 2` bytes from `at`, or `count` is negative.

### `read_f16s_le`

```duckstruct nocheck
f read_f16s_le(self, at: i32, count: i32): [f16]
```

Reads `count` little-endian `f16`s one after another from `at`, 2 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 2` bytes from `at`, or `count` is negative.

### `read_f32_be`

```duckstruct nocheck
f read_f32_be(self, at: i32): f32
```

Reads the 4 bytes from `at` as a big-endian `f32`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 4 bytes from `at`.

### `read_f32_le`

```duckstruct nocheck
f read_f32_le(self, at: i32): f32
```

Reads the 4 bytes from `at` as a little-endian `f32`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 4 bytes from `at`.

### `read_f32s_be`

```duckstruct nocheck
f read_f32s_be(self, at: i32, count: i32): [f32]
```

Reads `count` big-endian `f32`s one after another from `at`, 4 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 4` bytes from `at`, or `count` is negative.

### `read_f32s_le`

```duckstruct nocheck
f read_f32s_le(self, at: i32, count: i32): [f32]
```

Reads `count` little-endian `f32`s one after another from `at`, 4 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 4` bytes from `at`, or `count` is negative.

### `read_f64_be`

```duckstruct nocheck
f read_f64_be(self, at: i32): f64
```

Reads the 8 bytes from `at` as a big-endian `f64`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 8 bytes from `at`.

### `read_f64_le`

```duckstruct nocheck
f read_f64_le(self, at: i32): f64
```

Reads the 8 bytes from `at` as a little-endian `f64`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 8 bytes from `at`.

### `read_f64s_be`

```duckstruct nocheck
f read_f64s_be(self, at: i32, count: i32): [f64]
```

Reads `count` big-endian `f64`s one after another from `at`, 8 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 8` bytes from `at`, or `count` is negative.

### `read_f64s_le`

```duckstruct nocheck
f read_f64s_le(self, at: i32, count: i32): [f64]
```

Reads `count` little-endian `f64`s one after another from `at`, 8 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 8` bytes from `at`, or `count` is negative.

### `read_i16_be`

```duckstruct nocheck
f read_i16_be(self, at: i32): i16
```

Reads the 2 bytes from `at` as a big-endian `i16`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 2 bytes from `at`.

### `read_i16_le`

```duckstruct nocheck
f read_i16_le(self, at: i32): i16
```

Reads the 2 bytes from `at` as a little-endian `i16`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 2 bytes from `at`.

### `read_i16s_be`

```duckstruct nocheck
f read_i16s_be(self, at: i32, count: i32): [i16]
```

Reads `count` big-endian `i16`s one after another from `at`, 2 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 2` bytes from `at`, or `count` is negative.

### `read_i16s_le`

```duckstruct nocheck
f read_i16s_le(self, at: i32, count: i32): [i16]
```

Reads `count` little-endian `i16`s one after another from `at`, 2 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 2` bytes from `at`, or `count` is negative.

### `read_i32_be`

```duckstruct nocheck
f read_i32_be(self, at: i32): i32
```

Reads the 4 bytes from `at` as a big-endian `i32`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 4 bytes from `at`.

### `read_i32_le`

```duckstruct nocheck
f read_i32_le(self, at: i32): i32
```

Reads the 4 bytes from `at` as a little-endian `i32`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 4 bytes from `at`.

### `read_i32s_be`

```duckstruct nocheck
f read_i32s_be(self, at: i32, count: i32): [i32]
```

Reads `count` big-endian `i32`s one after another from `at`, 4 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 4` bytes from `at`, or `count` is negative.

### `read_i32s_le`

```duckstruct nocheck
f read_i32s_le(self, at: i32, count: i32): [i32]
```

Reads `count` little-endian `i32`s one after another from `at`, 4 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 4` bytes from `at`, or `count` is negative.

### `read_i64_be`

```duckstruct nocheck
f read_i64_be(self, at: i32): i64
```

Reads the 8 bytes from `at` as a big-endian `i64`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 8 bytes from `at`.

### `read_i64_le`

```duckstruct nocheck
f read_i64_le(self, at: i32): i64
```

Reads the 8 bytes from `at` as a little-endian `i64`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 8 bytes from `at`.

### `read_i64s_be`

```duckstruct nocheck
f read_i64s_be(self, at: i32, count: i32): [i64]
```

Reads `count` big-endian `i64`s one after another from `at`, 8 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 8` bytes from `at`, or `count` is negative.

### `read_i64s_le`

```duckstruct nocheck
f read_i64s_le(self, at: i32, count: i32): [i64]
```

Reads `count` little-endian `i64`s one after another from `at`, 8 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 8` bytes from `at`, or `count` is negative.

### `read_i8`

```duckstruct nocheck
f read_i8(self, at: i32): i8
```

Reads the byte at `at` as an `i8`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when `at` isn't a position in the bytes.

### `read_i8s`

```duckstruct nocheck
f read_i8s(self, at: i32, count: i32): [i8]
```

Reads `count` `i8`s one after another from `at`, a byte each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count` bytes from `at`, or `count` is negative.

### `read_u16_be`

```duckstruct nocheck
f read_u16_be(self, at: i32): u16
```

Reads the 2 bytes from `at` as a big-endian `u16`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 2 bytes from `at`.

### `read_u16_le`

```duckstruct nocheck
f read_u16_le(self, at: i32): u16
```

Reads the 2 bytes from `at` as a little-endian `u16`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 2 bytes from `at`.

### `read_u16s_be`

```duckstruct nocheck
f read_u16s_be(self, at: i32, count: i32): [u16]
```

Reads `count` big-endian `u16`s one after another from `at`, 2 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 2` bytes from `at`, or `count` is negative.

### `read_u16s_le`

```duckstruct nocheck
f read_u16s_le(self, at: i32, count: i32): [u16]
```

Reads `count` little-endian `u16`s one after another from `at`, 2 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 2` bytes from `at`, or `count` is negative.

### `read_u32_be`

```duckstruct nocheck
f read_u32_be(self, at: i32): u32
```

Reads the 4 bytes from `at` as a big-endian `u32`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 4 bytes from `at`.

### `read_u32_le`

```duckstruct nocheck
f read_u32_le(self, at: i32): u32
```

Reads the 4 bytes from `at` as a little-endian `u32`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 4 bytes from `at`.

### `read_u32s_be`

```duckstruct nocheck
f read_u32s_be(self, at: i32, count: i32): [u32]
```

Reads `count` big-endian `u32`s one after another from `at`, 4 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 4` bytes from `at`, or `count` is negative.

### `read_u32s_le`

```duckstruct nocheck
f read_u32s_le(self, at: i32, count: i32): [u32]
```

Reads `count` little-endian `u32`s one after another from `at`, 4 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 4` bytes from `at`, or `count` is negative.

### `read_u64_be`

```duckstruct nocheck
f read_u64_be(self, at: i32): u64
```

Reads the 8 bytes from `at` as a big-endian `u64`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 8 bytes from `at`.

### `read_u64_le`

```duckstruct nocheck
f read_u64_le(self, at: i32): u64
```

Reads the 8 bytes from `at` as a little-endian `u64`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when there aren't 8 bytes from `at`.

### `read_u64s_be`

```duckstruct nocheck
f read_u64s_be(self, at: i32, count: i32): [u64]
```

Reads `count` big-endian `u64`s one after another from `at`, 8 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 8` bytes from `at`, or `count` is negative.

### `read_u64s_le`

```duckstruct nocheck
f read_u64s_le(self, at: i32, count: i32): [u64]
```

Reads `count` little-endian `u64`s one after another from `at`, 8 bytes each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count * 8` bytes from `at`, or `count` is negative.

### `read_u8`

```duckstruct nocheck
f read_u8(self, at: i32): u8
```

Reads the byte at `at` as a `u8`. See [Numbers in bytes](#numbers-in-bytes).

**Stops the program** when `at` isn't a position in the bytes.


### `read_u8s`

```duckstruct nocheck
f read_u8s(self, at: i32, count: i32): [u8]
```

Reads `count` `u8`s one after another from `at`, a byte each. See
[Many numbers at once](#many-numbers-at-once).

**Stops the program** when there aren't `count` bytes from `at`, or `count` is negative.

### `slice`

```duckstruct nocheck
f slice(self, start: number): bytes
f slice(self, start: number, end: number): bytes
```

Returns the bytes from `start` up to `end`.

It leaves out the byte at `end`, and goes to the end when `end` is left out. Both are [positions](#positions), so `slice` never fails.

```duckstruct
print(b"duckling".slice(0, 4).to_hex())    // 6475636b
print(b"duckling".slice(4, 100).to_text_lossy())   // ling
```

### `split`

```duckstruct nocheck
f split(self, sep: bytes): [bytes]
```

Returns the pieces between each `sep`.

When `sep` is `b""`, each byte is a piece on its own.

```duckstruct
for part in b"a,b,c".split(b",") { print(part.to_text_lossy()) }   // a, b, c
print(b"ab".split(b"").length())                                   // 2
```

### `starts_with`

```duckstruct nocheck
f starts_with(self, x: bytes): boolean
```

Returns whether the bytes start with `x`.

```duckstruct
print(b"GET /".starts_with(b"GET "))   // true
```

### `to_array`

```duckstruct nocheck
f to_array(self): [u8]
```

Returns the bytes as an array of `u8`s. An array's [`to_bytes`](../arrays/#to_bytes) goes the
other way.

```duckstruct
print(b"abc".to_array())   // [97, 98, 99]
```

### `to_hex`

```duckstruct nocheck
f to_hex(self): string
```

Returns the bytes in lowercase hex, two digits each.

```duckstruct
print(([202, 254].to_bytes() + b"!").to_hex())   // cafe21
```

[`hex::decode`](../hex/#decode) reads hex text back into bytes.

### `to_text`

```duckstruct nocheck
f to_text(self): Result<string, TextError>
```

Returns the bytes as UTF-8 text, or where they stop being UTF-8.

**Errors:** a [`TextError`](#texterror) when the bytes aren't UTF-8, with where they stop
being and the byte there.

```duckstruct
match b"caf\xc3".to_text() {
  Result::Ok(value) => print(value),
  Result::Err(error) => print(error.message()),
}
// not UTF-8: the character at byte 3 (195) isn't valid
```

### `to_text_lossy`

```duckstruct nocheck
f to_text_lossy(self): string
```

Returns the bytes as text, with `�` for each part that isn't UTF-8.

`�` is U+FFFD, the replacement character, which web browsers put in the same places. It
always returns text.

A part that isn't UTF-8 is the longest start of a valid character there, or else one byte, as
the Unicode and WHATWG encoding standards say.

```duckstruct
print(b"caf\xc3!".to_text_lossy())   // caf�!
```

## Types

### `TextError`

```duckstruct nocheck
struct TextError { at: number, byte: number }  // where, and the byte there
```

Says where bytes stop being UTF-8 text.

It's what [`to_text`](#to_text) returns when they aren't.
It's in the [prelude](../prelude/#texterror), so every program has it without a `use`.

It implements [`Error`](../prelude/#error), so `?` passes it on.

#### `TextError.message`

```duckstruct nocheck
f message(self): string
```

Returns what went wrong, as a sentence: `not UTF-8: the character at byte 3 (195) isn't valid`.

## Methods on numbers

### `number.to_be_bytes`

```duckstruct nocheck
f to_be_bytes(self): bytes
```

Returns the number as the bytes of its type, the most significant first.

That's big-endian. See
[Numbers in bytes](#numbers-in-bytes).

```duckstruct
print((258u16).to_be_bytes().to_hex())    // 0102
```

### `number.to_le_bytes`

```duckstruct nocheck
f to_le_bytes(self): bytes
```

Returns the number as the bytes of its type, the least significant first.

That's little-endian. See
[Numbers in bytes](#numbers-in-bytes).

```duckstruct
print((258u16).to_le_bytes().to_hex())    // 0201
```

## Notes

### Making bytes

| Expression | Returns |
|---|---|
| `b"..."` | the bytes written (see [byte literals](../../core-types/#bytes)) |
| [`s.to_bytes()`](../strings/#to_bytes) | a string's UTF-8 bytes |
| [`xs.to_bytes()`](../arrays/#to_bytes) | an array of numbers as bytes |
| [`x.to_le_bytes()`](#numberto_le_bytes), [`x.to_be_bytes()`](#numberto_be_bytes) | a number as the bytes of its type (see [Numbers in bytes](#numbers-in-bytes)) |
| [`xs.to_le_bytes()`](../arrays/#to_le_bytes), [`xs.to_be_bytes()`](../arrays/#to_be_bytes) | each number of an array as the bytes of its type (see [Many numbers at once](#many-numbers-at-once)) |
| `a + b` | the two joined |

```duckstruct
let greeting = "héllo".to_bytes()
let magic = [202, 254].to_bytes()

print(greeting.length())        // 6
print((magic + b"!").to_hex())  // cafe21
```

`é` is two bytes in UTF-8, so `greeting` has 6. Each number in an array given to
`to_bytes()` must be a whole number from 0 to 255. Any other stops the program, saying which,
as an index out of range does: it's a mistake in the program rather than something to handle.

### Reading a byte

`b[i]` is the byte at `i`, a `u8`, and `for x in b` goes through each byte, as a `u8`. Reading
past the end with `b[i]` stops the program, as for arrays.

A `u8` holds 0 to 255, so a sum of bytes is made in a wider type with `as`: adding `u8`s past
255 stops the program.

```duckstruct
print(b"abc"[0])                                     // 97
print(for x in b"abc" |0| |sum, i| sum + x as i32)   // 294
```

### Positions

Positions are rounded down and kept within the bytes, as for strings, so
[`slice`](#slice) never fails.

### Ordering

`==` and `!=` compare bytes byte by byte. `<`, `<=`, `>` and `>=` put them in order as C's
`memcmp` and then their lengths would: the first byte that differs decides, each a number from
0 to 255, and one that runs out first is less. So bytes can be
[sorted](../arrays/#sort), alone or in a tuple or an array. That's the order of the characters
of valid UTF-8 too, so text sorts the same as a `string` and as its bytes.

```duckstruct
print(b"a" < b"ab")                    // true
print(b"\x7f" < b"\x80")               // true
let paths = [b"b", b"a/b", b"\xe9", b"a"].sort()
print((for p in paths { p.to_text_lossy() }).join(" "))   // a a/b b �
```

### Numbers in bytes

Binary formats write numbers as the bytes of their type, the least significant byte first
(little-endian, `le`) or last (big-endian, `be`). A number's
[`to_le_bytes()`](#numberto_le_bytes) and [`to_be_bytes()`](#numberto_be_bytes) return those
bytes, and bytes' `read_` methods read one back from a position.

A type's bytes are 1 for an `i8` or `u8`, 2 for an `i16`, `u16`, `f16` or `bf16`, 4 for an
`i32`, `u32` or `f32`, and 8 for an `i64`, `u64`, `f64` or `number`.

```duckstruct
let record = (2u32).to_le_bytes() + 0.5.to_le_bytes()
print(record.to_hex())                    // 02000000000000000000e03f
print(record.read_u32_le(0))              // 2
print(record.read_f64_le(4))              // 0.5
print((258u16).to_be_bytes().to_hex())    // 0102
print(b"\xfe\xff".read_i16_le(0))         // -2
```

A signed integer's bytes are its two's complement, and a float's are its IEEE 754 bits (as
`to_bits` returns them, so every NaN is the same one). Reading bytes that aren't all there
stops the program, as `b[i]` past the end does:

```text
can't read 4 bytes at 3: the bytes' length is 6
```

### Many numbers at once

An array of numbers gives all of its numbers' bytes, one after another, with
[`to_le_bytes()`](../arrays/#to_le_bytes) and [`to_be_bytes()`](../arrays/#to_be_bytes), and
the `read_` methods whose names have an `s` after the type read that many back as an array.
Each copies them in one go, so it's much quicker than going through them one by one.

```duckstruct
let samples = [0.5f32, -1f32, 2f32]
let data = samples.to_le_bytes()
print(data.length())                        // 12
print(data.read_f32s_le(0, 3))              // [0.5, -1, 2]
print(data.read_f32s_le(4, 1))              // [-1]
print(b"\x00\x01\x00\x02".read_u16s_be(0, 2))   // [1, 2]
```

The bytes don't say how many numbers there are. A format that has a list of them usually
writes how many first:

```duckstruct
let sizes = [3, 14, 15]
let data = sizes.length().to_le_bytes() + sizes.to_le_bytes()
let count = data.read_i32_le(0)
print(data.read_i32s_le(4, count))          // [3, 14, 15]
```

Reading more than there are stops the program:

```text
can't read 3 numbers of 4 bytes at 4: the bytes' length is 12
```

### Things bytes don't do

- `print(b)` and `"${b}"` are errors: write the bytes as text with
  [`b.to_text_lossy()`](#to_text_lossy), or as hex with [`b.to_hex()`](#to_hex), so the
  program says which.
- JSON has no form for bytes, so a type with a `bytes` field can't be encoded or
  decoded with [`json`](../json/).

### Where they come from

[`to_text`](#to_text), the `read_` methods, and a number's `to_le_bytes` and `to_be_bytes` are
written in duckstruct, in the [prelude](../prelude/). The other methods are built into the
compiler, and so is the copying that reading many numbers at once does.

## See also

- [Bytes](../../core-types/#bytes): writing byte literals.
- [Number types](../../core-types/#number-types): `to_bits` and `from_bits`.
- [`file`](../file/): `read_bytes` and `write_bytes`.
- [`base64`](../base64/): bytes as text that's safe to send.
