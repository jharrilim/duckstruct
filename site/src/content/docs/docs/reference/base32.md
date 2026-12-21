---
title: base32
description: Bytes as base32 text and back, for one-time password secrets and text that has to survive being read aloud or typed.
tableOfContents:
  maxHeadingLevel: 4
---

Bytes written as base32 text and read back, following
[RFC 4648](https://www.rfc-editor.org/rfc/rfc4648). Base32 uses only capital letters and the
digits 2 to 7, so it survives case changes and being typed by hand: it's how one-time password
(TOTP) secrets are shared, and what some IDs are made of.

```duckstruct nocheck
use base32::{ encode, decode, Base32Error }
```

**Backends:** both. `base32` is a builtin module: `use base32::...` means this one, not a
`base32.ds` of your own.

```duckstruct
use base32::{ encode, decode }

print(encode("duck"))   // MR2WG2Y=

match decode("mr2w g2y") {
  Result::Ok { value } => print(value.to_text_lossy()),   // duck
  Result::Err { error } => print(error.message()),
}
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`decode`](#decode) | Returns the bytes base32 `text` holds. |
| [`encode`](#encode) | Returns `data` as base32 text. |

### Types

| Name | Description |
| --- | --- |
| [`Base32Error`](#base32error) | What's wrong with the text, and at which character. |

## Functions

### `decode`

```duckstruct nocheck
f decode(text: string | bytes): Result<bytes, Base32Error>
```

Returns the bytes base32 `text` holds. The text can be a string or bytes (as read from a
file, which can only be ASCII). For text, follow it with [`to_text()`](../bytes/).

What it accepts, and what it doesn't:

- **Letters in either case**: `mzxw6` is `MZXW6`, as secrets are often written in lowercase.
- **Whitespace** (spaces, tabs, `\r` and `\n`) anywhere is skipped, so a secret shown in
  groups (`JBSW Y3DP`) decodes as it is.
- **Padding left out** is fine: `MZXQ` decodes as `MZXQ====` does. Padding that's there must
  be all of it, and nothing can come after it.
- **A last group** of 1, 3 or 6 characters is an error: they can't make whole bytes.
- **Bits left over** in the last character must be 0, so each bytes value has one encoding.

**Errors:** a [`Base32Error`](#base32error) for any of the text above that it doesn't
accept, saying what's wrong and where.

```duckstruct
use base32::{ decode }

f show(text: string) = match decode(text) {
  Result::Ok { value } => print(value.to_hex()),
  Result::Err { error } => print(error.message()),
}

show("MZXW6YTBOI======")   // 666f6f626172
show("mzxw6ytboi")         // 666f6f626172
show("MZXW1")              // unexpected `1` at character 4
show("MZXQ===")            // the padding should be 4 `=`, not 3 at character 7
show("MZX")                // a last group of 3 characters can't be whole bytes at character 2
```

### `encode`

```duckstruct nocheck
f encode(data: string | bytes, padding: boolean = true): string
```

Returns `data` as base32 text: eight characters for each five bytes, in capitals.

`data` is a string or bytes; a string is encoded as its UTF-8 bytes. Encoding can't fail.
`padding = false` leaves out the `=` that fill the last group of eight, as one-time password
URIs (`otpauth://`) have it.

```duckstruct
use base32::{ encode }

print(encode("foobar"))                    // MZXW6YTBOI======
print(encode("foobar", padding = false))   // MZXW6YTBOI
```

## Types

### `Base32Error`

```duckstruct nocheck
pub struct Base32Error {
  reason: string,
  at: i32,         // which character, counted from 0 (for bytes, which byte)
}
```

What's wrong with the text, and at which character. It implements `Error`: its `message()`
is `reason`, then ` at character ` and `at`. The reasons are:

- ``"unexpected `x`"``, for a character outside the alphabet (or `character ` or `byte ` and
  its code, when it can't be shown)
- ``"unexpected `x` after the padding"``
- ``"the padding should be 4 `=`, not 3"``, when the padding isn't all of it
- `"padding after a whole group"`
- `"a last group of 3 characters can't be whole bytes"`
- `"the last character has bits left over"`

## See also

- [`base64`](../base64/): the shorter encoding, for data URLs and JSON.
- [`hex`](../hex/): two digits for each byte.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/data-formats.md).
