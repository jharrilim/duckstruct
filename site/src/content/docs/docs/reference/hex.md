---
title: hex
description: Bytes as hex text and back, for hashes, keys, colours and dumps.
tableOfContents:
  maxHeadingLevel: 4
---

Bytes written as hex text, two digits for each, and read back: how hashes, keys, colours and
byte dumps are usually written.

```duckstruct nocheck
use hex::{ encode, decode, HexError }
```

**Backends:** both. `hex` is a builtin module: `use hex::...` means this one, not a `hex.ds`
of your own.

```duckstruct
use hex::{ encode, decode }

print(encode("duck"))   // 6475636b

match decode("64 75 63 6B") {
  Result::Ok { value } => print(value.to_text_lossy()),   // duck
  Result::Err { error } => print(error.message()),
}
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`decode`](#decode) | Returns the bytes hex `text` holds. |
| [`encode`](#encode) | Returns `data` as hex text. |

### Types

| Name | Description |
| --- | --- |
| [`HexError`](#hexerror) | What's wrong with the text, and at which character. |

## Functions

### `decode`

```duckstruct nocheck
f decode(text: string | bytes): Result<bytes, HexError>
```

Returns the bytes hex `text` holds: two digits for each, in either case. Spaces, tabs and
line breaks between them are skipped, so `de ad be ef` and a dump wrapped onto lines decode
as they are. The text can be a string or bytes (as read from a file).

**Errors:** a [`HexError`](#hexerror) for a character that isn't a hex digit or whitespace,
or a lone digit at the end, which can't be a byte.

```duckstruct
use hex::{ decode }

f show(text: string) = match decode(text) {
  Result::Ok { value } => print(value.to_array()),
  Result::Err { error } => print(error.message()),
}

show("cafe")   // [202, 254]
show("caf")    // a lone digit at the end can't be a byte at character 2
show("0x1f")   // unexpected `x` at character 1
```

### `encode`

```duckstruct nocheck
f encode(data: string | bytes): string
```

Returns `data` as hex text: two lowercase digits for each byte, with nothing between them.
A string is encoded as its UTF-8 bytes. For bytes it's the same as
[`to_hex()`](../bytes/#to_hex).

```duckstruct
use hex::{ encode }

print(encode("é"))             // c3a9
print(encode(b"\x00\xff"))     // 00ff
```

## Types

### `HexError`

```duckstruct nocheck
pub struct HexError {
  reason: string,
  at: i32,         // which character, counted from 0 (for bytes, which byte)
}
```

What's wrong with the text, and at which character. It implements `Error`: its `message()`
is `reason`, then ` at character ` and `at`. The reasons are ``"unexpected `x`"`` (or
`character ` or `byte ` and its code, when it can't be shown) and
`"a lone digit at the end can't be a byte"`.

## See also

- [Bytes](../bytes/): `to_hex` and the rest of what bytes can do.
- [`base64`](../base64/) and [`base32`](../base32/): shorter encodings.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/data-formats.md).
