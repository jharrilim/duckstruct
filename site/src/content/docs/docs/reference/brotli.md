---
title: brotli
description: Unpacks data that Brotli compressed.
tableOfContents:
  maxHeadingLevel: 4
---

Unpacks data that Brotli ([RFC 7932](https://www.rfc-editor.org/rfc/rfc7932)) compressed, as web servers and
[web fonts](../woff/) use it. It doesn't compress.

```duckstruct nocheck
use brotli
use brotli::{ decompress, BrotliError }
```

**Backends:** both. `brotli` is a builtin module: `use brotli::...` means this one, not a `brotli.ds` of your own.
Brotli comes with a dictionary of common words, which adds about 200 KB to a program that uses this module.

```duckstruct
use brotli

let packed = b"\x8b\x01\x80duck\x03"
print(brotli::decompress(packed)?.to_text()?)   // duck
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`decompress`](#decompress) | Returns the bytes that `data` was compressed from. |

### Types

| Name | Description |
| --- | --- |
| [`BrotliError`](#brotlierror) | Says why data couldn't be decompressed. |

## Functions

### `decompress`

```duckstruct nocheck
f decompress(data: bytes, limit: i64 = -1): Result<bytes, BrotliError>
```

Returns the bytes that `data` was compressed from. A few bytes can become very many, so give a `limit` for data from someone
else: how many bytes there may be at most. There's none when it's below 0.

What comes after the end of the compressed data is left out.

**Errors:**

- `data` is empty, cut short or damaged, or isn't Brotli. Brotli has no mark at its start and no checksum, so other data can
  also come out as some bytes.
- It decompresses to more than `limit` bytes.
- It was made for a *large window* (over 16 MB), which isn't in the standard.

```duckstruct
use brotli

let packed = b"\x8b\x01\x80duck\x03"
match brotli::decompress(packed, 3) {
  Result::Ok { value } => print(value.length()),
  Result::Err { error } => print(error.message()),   // Brotli: it decompresses to more than 3 bytes
}
```

## Types

### `BrotliError`

```duckstruct nocheck
pub struct BrotliError { reason: string }
```

Says why data couldn't be decompressed. `message()` returns the reason after `Brotli: `.

## See also

- [`compress`](../compress/), for gzip, zlib, DEFLATE, and zip and tar archives.
- [`woff`](../woff/), for web fonts.
