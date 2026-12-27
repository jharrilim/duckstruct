---
title: woff
description: Web fonts, WOFF and WOFF2, unpacked into fonts that can be read.
tableOfContents:
  maxHeadingLevel: 4
---

Unpacks web fonts (`.woff` and `.woff2` files) into the TrueType and OpenType fonts they were made from, for
[`font`](../font/) to read.

```duckstruct nocheck
use woff
use woff::{ unpack, WoffError }
```

**Backends:** both. `woff` is a builtin module: `use woff::...` means this one, not a `woff.ds` of your own. It's apart from
`font` as it needs [`brotli`](../brotli/), whose dictionary adds about 200 KB to a program.

```duckstruct nocheck
use font
use woff
use file::{ read_bytes }

let sans = font::parse(woff::unpack(read_bytes("Inter.woff2").await?)?)?
```

Unpacking takes a while on JavaScript, about 3 seconds for a font of 500 KB, and native programs about 30 ms. Where you can choose, give
a page a `.ttf` file, which its server can compress.

## Index

### Functions

| Name | Description |
| --- | --- |
| [`unpack`](#unpack) | Returns the font in the bytes of a web font. |

### Types

| Name | Description |
| --- | --- |
| [`WoffError`](#wofferror) | Says why a file couldn't be unpacked. |

## Functions

### `unpack`

```duckstruct nocheck
f unpack(data: bytes): Result<bytes, WoffError>
```

Returns the font in the bytes of a web font. That's what a `.ttf` or `.otf` file has in it, or a `.ttc` where the web font is a
collection. A font that isn't packed is returned as it is, so any font file can be given.

Each glyph is the same, but the file isn't always the same bytes as it was before it was packed: WOFF2 leaves out what can be worked out, and
that can be written in several ways. A signature in the font no longer fits it. The notes about the font that a web font may have beside it (its *metadata*)
are left out.

**Errors:** when `data` isn't a font, or is cut short or damaged, or says that it unpacks to 256 MB or more.

```duckstruct
use woff

match woff::unpack("not a font".to_bytes()) {
  Result::Ok { value } => print(value.length()),
  Result::Err { error } => print(error.message()),   // not a web font
}
```

## Types

### `WoffError`

```duckstruct nocheck
pub struct WoffError { reason: string }
```

Says why a file couldn't be unpacked. `message()` returns the reason.

## See also

- [`font`](../font/), to read what's unpacked.
- [`brotli`](../brotli/), which WOFF2 is compressed with.
- [`file`](../file/), to read a font.
