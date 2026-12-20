---
title: compress
description: DEFLATE, and the zlib and gzip formats around it, with CRC-32 and Adler-32 checksums.
tableOfContents:
  maxHeadingLevel: 4
---

Compressing bytes and getting them back, in raw DEFLATE (RFC 1951) and the zlib (RFC 1950)
and gzip (RFC 1952) formats built on it, plus the CRC-32 and Adler-32 checksums those use.

```duckstruct nocheck
use compress::{ Gzip, Zlib, Deflate, CompressError, crc32, adler32 }
```

**Backends:** native only. See [Targets](../../cli/#targets). `compress` is a builtin module:
`use compress::...` means this one, not a `compress.ds` of your own.

It calls [zlib](https://zlib.net), which is built into your program, so there's nothing to
install where it runs. The first build of a program that uses `compress` compiles zlib, which
takes a second or two; later builds reuse it.

`Gzip`, `Zlib` and `Deflate` each have a `compress` and a `decompress`, called on the type:
`Gzip::compress(data)`. They take and return `bytes`, so compress text as its UTF-8 bytes,
with `to_bytes()`. Compressing can't fail. Decompressing returns a `Result`, as what it's
given may not be in that format, or may be broken.

```duckstruct
use compress::{ Gzip }

let text = "duck ".repeat(1000).to_bytes()
let packed = Gzip::compress(text)
print(packed.length())                                       // 49
print(Gzip::decompress(packed)? == text)                     // true
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`adler32`](#adler32) | Returns the Adler-32 checksum of `data`, as zlib checks it. |
| [`crc32`](#crc32) | Returns the CRC-32 checksum of `data`, as gzip, zip and PNG check it. |

### Types

| Name | Description |
| --- | --- |
| [`CompressError`](#compresserror) | Why `decompress` couldn't decompress what it was given. |
| [`Deflate`](#deflate) | Raw DEFLATE (RFC 1951), with no header or checksum of its own. |
| [`Gzip`](#gzip) | The gzip format (RFC 1952): DEFLATE with a 10-byte header and a CRC-32 checksum. |
| [`Zlib`](#zlib) | The zlib format (RFC 1950): DEFLATE with a 2-byte header and an Adler-32 checksum. |

## Functions

### `adler32`

```duckstruct nocheck
f adler32(data: bytes): number
```

Returns the Adler-32 checksum of `data`, as zlib checks it.

It's a whole number from 0 to 2<sup>32</sup> - 1. Empty `data` has a checksum of 1.

```duckstruct
use compress::{ adler32 }

print(adler32("123456789".to_bytes()))   // 152961502
```

### `crc32`

```duckstruct nocheck
f crc32(data: bytes): number
```

Returns the CRC-32 checksum of `data`, as gzip, zip and PNG check it.

It's a whole number from 0 to 2<sup>32</sup> - 1. Empty `data` has a checksum of 0.

```duckstruct
use compress::{ crc32 }

print(crc32("123456789".to_bytes()))   // 3421780262
```

## Types

### `CompressError`

```duckstruct nocheck
pub struct CompressError { reason: string }
```

Why `decompress` couldn't decompress what it was given.

It implements `Error`: `message()` returns `reason`, which starts with the format's name, then
says what zlib found. The common ones:

- `incorrect header check`: it isn't in that format, such as zlib data given to
  `Gzip::decompress`.
- `incorrect data check`: it decompressed, but its checksum doesn't match, so it's corrupt.
- `the data ends before the compressed stream does`: it was cut short, or is empty.
- `it decompresses to more than N bytes`: it's larger than the `limit` it was given.
- `N bytes come after the end of the compressed data`: something follows it (`Zlib` and
  `Deflate`; see [`Gzip.decompress`](#gzipdecompress) for gzip).
- `invalid block type`, `invalid distance too far back` and others: it's corrupt.

```duckstruct
use compress::{ Gzip, Zlib }

let packed = Zlib::compress("duck".to_bytes())
match Gzip::decompress(packed) {
  Result::Ok { value } => print(value.length()),
  Result::Err { error } => print(error.message()),   // Gzip: incorrect header check
}
```

### `Deflate`

```duckstruct nocheck
pub struct Deflate {}
```

Raw DEFLATE (RFC 1951), with no header or checksum of its own.

It's what zip files hold, and other formats that frame it themselves. Without a checksum, a
corrupt stream can decompress to the wrong bytes without an error: prefer
[`Zlib`](#zlib) or [`Gzip`](#gzip) unless a format asks for this.

#### `Deflate::compress`

```duckstruct nocheck
f compress(data: bytes, level: i32 = 6): bytes
```

Returns `data` compressed, at `level` from 0 to 9. See [Levels](#levels).

**Stops the program** when `level` is below 0 or above 9.

#### `Deflate::decompress`

```duckstruct nocheck
f decompress(data: bytes, limit: i64 = -1): Result<bytes, CompressError>
```

Returns the bytes `data` was compressed from.

It stops at `limit` bytes, unless `limit` is below 0: see [Memory](#memory).

**Errors:** a [`CompressError`](#compresserror) when `data` is corrupt, ends too soon, has
bytes after its end, or decompresses to more than `limit` bytes.

### `Gzip`

```duckstruct nocheck
pub struct Gzip {}
```

The gzip format (RFC 1952): DEFLATE with a 10-byte header and a CRC-32 checksum.

It's what `.gz` files hold, and HTTP's `Content-Encoding: gzip`. The header `compress` writes
has no file name and a time of 0, so the same bytes always compress the same.

#### `Gzip::compress`

```duckstruct nocheck
f compress(data: bytes, level: i32 = 6): bytes
```

Returns `data` compressed, at `level` from 0 to 9. See [Levels](#levels).

**Stops the program** when `level` is below 0 or above 9.

```duckstruct
use compress::{ Gzip }

print(Gzip::compress("".to_bytes()).length())   // 20
```

#### `Gzip::decompress`

```duckstruct nocheck
f decompress(data: bytes, limit: i64 = -1): Result<bytes, CompressError>
```

Returns the bytes `data` was compressed from, once its checksum matches them.

It stops at `limit` bytes, unless `limit` is below 0: see [Memory](#memory). The header's
optional parts, such as a file name, are read and skipped. Several gzip members
one after another, as `cat a.gz b.gz` makes, return their bytes one after another, as
`gzip -d` does.

**Errors:** a [`CompressError`](#compresserror) when `data` isn't gzip, is corrupt, ends too
soon, decompresses to more than `limit` bytes, or its checksum doesn't match. Bytes after the
last member must be another member.

```duckstruct
use compress::{ Gzip }

let both = Gzip::compress("duck".to_bytes()) + Gzip::compress("goose".to_bytes())
print(Gzip::decompress(both)?.to_text_lossy())   // duckgoose
```

### `Zlib`

```duckstruct nocheck
pub struct Zlib {}
```

The zlib format (RFC 1950): DEFLATE with a 2-byte header and an Adler-32 checksum.

It's what PNG images hold, and HTTP's `Content-Encoding: deflate`.

#### `Zlib::compress`

```duckstruct nocheck
f compress(data: bytes, level: i32 = 6): bytes
```

Returns `data` compressed, at `level` from 0 to 9. See [Levels](#levels).

**Stops the program** when `level` is below 0 or above 9.

```duckstruct
use compress::{ Zlib }

print(Zlib::compress("duck".to_bytes(), level = 9).to_hex())   // 78da4b294dce0600042401a8
```

#### `Zlib::decompress`

```duckstruct nocheck
f decompress(data: bytes, limit: i64 = -1): Result<bytes, CompressError>
```

Returns the bytes `data` was compressed from, once its checksum matches them.

It stops at `limit` bytes, unless `limit` is below 0: see [Memory](#memory).

**Errors:** a [`CompressError`](#compresserror) when `data` isn't zlib, is corrupt, ends too
soon, has bytes after its end, decompresses to more than `limit` bytes, or its checksum
doesn't match. Data that needs a preset
dictionary isn't read.

## Notes

### Levels

`level` trades time for size, as zlib's does: 0 stores the bytes without compressing them (so
the result is a little larger), 1 is fastest, and 9 is smallest. The default, 6, is zlib's
and `gzip`'s. Every level decompresses the same way, and as fast.

The bytes a level gives depend on zlib's version, which `ds` carries: they don't change
between builds of one `ds`, but another release may compress the same data differently,
though always to something every version decompresses.

### Memory

Each call takes all of its data and returns all of its result at once: there's no stream to
feed in parts.

A few kilobytes can decompress to gigabytes. When the data comes from someone you don't
trust, such as a request's body, pass `decompress` a `limit`: it stops there, having
allocated little more than that, and returns an error.

```duckstruct
use compress::{ Gzip }

let bomb = Gzip::compress("0".repeat(1000000).to_bytes())
print(bomb.length())                                          // 1004
match Gzip::decompress(bomb, limit = 65536) {
  Result::Ok { value } => print(value.length()),
  Result::Err { error } => print(error.message()),   // Gzip: it decompresses to more than 65536 bytes
}
```

## See also

- [Bytes](../bytes/), which these take and return.
- [`gfx`](../gfx/), whose PNGs are zlib streams, written uncompressed so they work in a page too.
