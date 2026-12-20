---
title: base64
description: Bytes as text and back, for data URLs, JSON and anything else that carries only text.
tableOfContents:
  maxHeadingLevel: 4
---

Bytes written as text and read back, for data URLs, JSON and anything else that carries only
text, following [RFC 4648](https://www.rfc-editor.org/rfc/rfc4648).

```duckstruct nocheck
use base64::{ encode, decode, Base64Error }
```

**Backends:** both. `base64` is a builtin module: `use base64::...` means this one, not a
`base64.ds` of your own. In a page it uses the browser's own base64 where that returns the
same answer, so large data is quick there too.

```duckstruct
use base64::{ encode, decode }

print(encode("duck"))                          // ZHVjaw==
print(encode(b"\x89PNG"))                      // iVBORw==
print("data:image/png;base64," + encode(b"\x89PNG"))   // data:image/png;base64,iVBORw==

match decode("ZHVjaw==") {
  Result::Ok { value } => print(value.to_text_lossy()),   // duck
  Result::Err { error } => print(error.message()),
}
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`decode`](#decode) | Returns the bytes `text` encodes. |
| [`encode`](#encode) | Returns `data` as base64 text. |

### Types

| Name | Description |
| --- | --- |
| [`Base64Error`](#base64error) | What's wrong with the text, and at which character. |

## Functions

### `decode`

```duckstruct nocheck
f decode(text: string | bytes, url: boolean = false): Result<bytes, Base64Error>
```

Returns the bytes `text` encodes.

It always returns bytes, since base64 can hold anything. For text, follow it with
[`to_text()`](../bytes/), which says if the bytes aren't UTF-8. The text to decode can be a
string or bytes (as read from a file, which can only be ASCII), and `url = true` reads the
URL-safe alphabet.

What it accepts, and what it doesn't:

- **Whitespace** (spaces, tabs, `\r` and `\n`) anywhere is skipped, so text wrapped onto
  lines, as PEM files and email have it, decodes as it is.
- **Padding left out** is fine: `Zm8` decodes as `Zm8=` does. Padding that's there must be
  right: an `=` after only one character of a group, more `=` than the group needs, fewer
  (`Zm9vYg=`), or anything after them is an error.
- **A character of the other alphabet** is an error that says so: `-` without `url = true`,
  or `+` with it. So is any other character outside the alphabet.
- **A lone character at the end** is an error: its 6 bits can't make a byte.
- **Bits left over** in the last character must be 0: `Zh==` is an error, where `Zg==` is
  `f`. So each bytes value has one encoding, and text that was changed doesn't quietly
  decode to the same bytes.

**Errors:** a [`Base64Error`](#base64error) for any of the text above that it doesn't
accept, saying what's wrong and where.

```duckstruct
use base64::{ decode }

f show(text: string) = match decode(text) {
  Result::Ok { value } => print(value.to_hex()),
  Result::Err { error } => print(error.message()),
}

show("Zm9v\nYmFy")   // 666f6f626172
show("Zm9vYg")       // 666f6f62
show("Zm9v!")        // unexpected `!` at character 4
show("-_8")          // unexpected `-` (from the URL-safe alphabet: decode with `url = true`) at character 0
show("Zm9vYg=")      // the padding isn't finished at character 7
```

### `encode`

```duckstruct nocheck
f encode(data: string | bytes, url: boolean = false, padding: boolean = true): string
```

Returns `data` as base64 text.

`data` is a string or bytes. A string is encoded as its UTF-8 bytes, so `encode("é")` and
`encode("é".to_bytes())` are the same. Encoding can't fail.

- `url = true` uses the URL-safe alphabet, with `-` and `_` in place of `+` and `/`,
  for text that goes in a URL or a file name.
- `padding = false` leaves out the `=` that fill the last group of four characters, as
  JSON Web Tokens and some URLs have it.

```duckstruct
use base64::{ encode }

let data = b"\xfb\xff\xbf\xff"
print(encode(data))                                  // +/+//w==
print(encode(data, url = true))                      // -_-__w==
print(encode(data, url = true, padding = false))     // -_-__w
```

## Types

### `Base64Error`

```duckstruct nocheck
pub struct Base64Error {
  reason: string,
  at: i32,         // which character, counted from 0 (for bytes, which byte)
}
```

What's wrong with the text, and at which character. It implements `Error`: its `message()`
is `reason`, then ` at character ` and `at`. The reasons are:

- ``"unexpected `x`"``, for a character outside the alphabet (or `character ` and its code,
  when it can't be shown), with what's wrong added for one from the other alphabet:
  ``(from the URL-safe alphabet: decode with `url = true`)`` or
  ``(from the standard alphabet, which `url = true` leaves out)``
- ``"unexpected `=` (padding comes only after two or three characters of a group)"``
- `"too much padding"`
- ``"unexpected `x` after the padding"``
- `"the padding isn't finished"`
- `"a lone character at the end can't be a byte"`
- `"the last character has bits left over"`

## Notes

### Bytes in JSON

A `bytes` value has no JSON form of its own, and `Shape::encode` doesn't make one up. To
send bytes in JSON, put them in a `string` field as base64, and decode it on the way back:

```duckstruct
use base64::{ encode, decode }

struct Upload { name: string, data: string }

let file = b"\x00\x01\x02"
let text = Upload::encode(Upload { name: "a.bin", data: encode(file) })
print(text)   // {"name":"a.bin","data":"AAEC"}
```

## See also

- [Bytes](../bytes/): `to_text`, `to_hex` and the rest of what bytes can do.
- [`json`](../json/): encoding and decoding JSON.
