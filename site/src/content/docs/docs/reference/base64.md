---
title: base64
description: Bytes as text and back, for data URLs, JSON and anything else that carries only text.
---

```duckstruct nocheck
use base64::{ encode, decode, Base64Error }
```

`base64` is a builtin module, on both backends: `use base64::...` means this one, not a
`base64.ds` of your own. It follows [RFC 4648](https://www.rfc-editor.org/rfc/rfc4648).
In a page it uses the browser's own base64 where that gives the same answer, so large
data is quick there too.

| Function | Gives |
| --- | --- |
| `encode(data, url = false, padding = true)` | a `string`: `data`, a string or bytes, as base64 |
| `decode(text, url = false)` | a `Result<bytes, Base64Error>`: the bytes `text`, a string or bytes, encodes |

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

## Encoding

`encode` takes a string or bytes. A string is encoded as its UTF-8 bytes, so
`encode("é")` and `encode("é".to_bytes())` are the same. Encoding can't fail.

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

## Decoding

`decode` always gives bytes, since base64 can hold anything. For text, follow it with
[`to_text()`](../bytes/), which says if the bytes aren't UTF-8. The text to decode can be a
string or bytes (as read from a file), and `url = true` reads the URL-safe alphabet.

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

A `Base64Error` implements `Error`: `message()` says what's wrong and at which character,
counted from 0 (for bytes, which byte), as its `reason` and `at` fields hold.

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

## JSON

A `bytes` value has no JSON form of its own, and `Shape::encode` doesn't make one up. To
send bytes in JSON, put them in a `string` field as base64, and decode it on the way back:

```duckstruct
use base64::{ encode, decode }

struct Upload { name: string, data: string }

let file = b"\x00\x01\x02"
let text = Upload::encode(Upload { name: "a.bin", data: encode(file) })
print(text)   // {"name":"a.bin","data":"AAEC"}
```
