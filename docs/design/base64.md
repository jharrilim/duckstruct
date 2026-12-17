# Base64: the `base64` module

Status: built.

Asked for in [jharrilim/duckstruct#9](https://github.com/jharrilim/duckstruct/issues/9). The user
docs are `site/src/content/docs/docs/reference/base64.md`.

## The API

```duckstruct nocheck
use base64::{ encode, decode, Base64Error }

encode(data: string | bytes, url = false, padding = true): string
decode(text: string | bytes, url = false): Result<bytes, Base64Error>
```

## Decisions

- **A module, not methods.** `use base64::{ encode, decode }` keeps the names out of every
  string's and bytes value's method list, and leaves room for other encodings beside it.
- **Strings and bytes both go in.** A string is encoded as its UTF-8 bytes. `decode` takes
  bytes too, for base64 read from a file, without a `to_text()` first.
- **`decode` always gives bytes.** Base64 can hold anything; `to_text()` after it says when the
  bytes aren't UTF-8, rather than `decode` guessing.
- **One function per direction, with flags.** `url = true` picks RFC 4648's URL-safe alphabet,
  and `padding = false` leaves out the `=`. `decode` has no padding flag: it accepts both.
- **Lenient where it's safe, strict where it hides mistakes.** Whitespace is skipped (PEM files
  and email wrap their base64) and missing padding is fine. Wrong padding, a lone last
  character, non-zero leftover bits and characters outside the alphabet are errors, so each
  bytes value has one encoding. A character from the other alphabet gets an error saying to
  flip `url`.
- **`Base64Error { reason, at }`** implements `Error`; `at` counts characters (bytes for bytes
  input) from 0.
- **No JSON integration.** `bytes` fields are not turned into base64 by `Shape::encode` and
  `Shape::decode`. Doing that silently would surprise anyone who expected an array of numbers or
  another encoding; a `string` field and an explicit `encode`/`decode` say what happens.
- **Written in duckstruct, with the engine's base64 in front on JavaScript.** The module is
  duckstruct source over two leaves (a character's code and a code's character), and that
  code is what natively runs. On JavaScript (`js_source`), `encode` uses the engine's
  `toBase64`, or `btoa` where that's missing, which gives the same text. `decode` checks
  the text against every rule above and decodes it with `fromBase64`, or `atob`; anything
  it isn't sure of (bad text, `""`, whitespace only) gives empty bytes and goes to the
  module's own decoder, so what's accepted and every error stay the module's. A 3 MB round
  trip takes about 0.2 s on JavaScript (the own code alone: about 2.6 s) and 0.5 s
  natively. `programs.rs`'s `base64_on_each_javascript_path` runs the program test through
  the `btoa` path and through the own decoder too.
