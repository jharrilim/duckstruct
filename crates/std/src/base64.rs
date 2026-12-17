//! Standard library `base64` module (`use base64::{ encode, decode, Base64Error }`): bytes
//! as text and back, by RFC 4648, on both backends.
//!
//! Written in Duckstruct. `encode` takes a string (its UTF-8 bytes) or bytes; `decode`
//! takes the text as a string or bytes and gives bytes. Both take `url` (the URL-safe
//! alphabet, `-` and `_` for `+` and `/`); `encode` takes `padding`. Decoding:
//!
//! - skips spaces, tabs, `\r` and `\n`, as wrapped text (PEM, MIME) has them;
//! - accepts text with its padding left out, but not padding that's wrong: `=` before the
//!   last group's end, more or fewer `=` than the group needs, or anything after it;
//! - rejects a character of the other alphabet (saying so), any other character, a lone
//!   character at the end (6 bits can't make a byte), and a last character with bits
//!   left over that aren't 0, so each bytes value has one encoding.
//!
//! Two leaves on both backends: `__code_of(text)`, as the `json` module has it, and
//! `__from_code(n)`. On JavaScript, `encode` and `decode` go through the engine's own
//! base64 first (`JS_SOURCE`).

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

/// What both backends share: everything but `encode` and `decode` themselves.
macro_rules! common {
  () => {
    r#"
// What's wrong with the text, and at which character (counted from 0; for bytes, which
// byte).
pub struct Base64Error { reason: string, at: i32 }

impl Error for Base64Error {
  f message(self) = self.reason + " at character " + self.at
}

f __alphabet(url: boolean): [string] =
  (if url { "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_" }
  else { "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" }).chars()

f __bytes_of(data: string | bytes): bytes = if data is string { data.to_bytes() } else { data }

// The text for `data`'s bytes, three to four characters, with `=` to fill the last four
// when `padding`.
f __encode(data: string | bytes, url: boolean, padding: boolean): string = {
  let b = __bytes_of(data)
  let table = __alphabet(url)
  let n = b.length()
  let fill = if padding { "=" } else { "" }
  let groups = for g in 0..((n + 2) / 3) {
    let i = g * 3
    let two = i + 1 < n
    let three = i + 2 < n
    let v = (b[i] as i32) * 65536 + (if two { b[i + 1] as i32 } else { 0 }) * 256 + (if three { b[i + 2] as i32 } else { 0 })
    table[v / 262144] + table[v / 4096 % 64] + (if two { table[v / 64 % 64] } else { fill }) + (if three { table[v % 64] } else { fill })
  }
  groups.join("")
}

// A character's value in the alphabet: 0 to 63, -1 for one of the other alphabet's, -2 for
// whitespace, -3 for `=` and -4 for anything else.
f __value(c: i32, url: boolean): i32 =
  if c >= 65 && c <= 90 { c - 65 }
  else if c >= 97 && c <= 122 { c - 71 }
  else if c >= 48 && c <= 57 { c + 4 }
  else if c == 43 { if url { -1 } else { 62 } }
  else if c == 47 { if url { -1 } else { 63 } }
  else if c == 45 { if url { 62 } else { -1 } }
  else if c == 95 { if url { 63 } else { -1 } }
  else if c == 32 || c == 9 || c == 10 || c == 13 { -2 }
  else if c == 61 { -3 }
  else { -4 }

// Where the decoder is: the group being read (`count` characters, `bits` their value,
// `last` where the last was), the `=` read (`pads`, and `need`, how many the group takes),
// and what went wrong. It holds no array, so the loop that reads the text can grow its
// own in place.
struct Dec { bits: i32, count: i32, last: i32, pads: i32, need: i32, error: string, at: i32 }

f __fail(d: Dec, error: string, at: i32): Dec =
  Dec { bits: d.bits, count: d.count, last: d.last, pads: d.pads, need: d.need, error, at }

// At the end of the text, or at its first `=`: what's wrong with the last group, `count`
// characters long, if anything. Two or three are a byte or two, whose last character
// mustn't have bits left over that aren't 0.
f __finish(d: Dec): Dec =
  if d.count == 1 { __fail(d, "a lone character at the end can't be a byte", d.last) }
  else if d.count == 2 && d.bits % 16 != 0 { __fail(d, "the last character has bits left over", d.last) }
  else if d.count == 3 && d.bits % 4 != 0 { __fail(d, "the last character has bits left over", d.last) }
  else { d }

f __shown(c: i32): string = if c >= 32 && c < 127 { "`" + __from_code(c) + "`" } else { "character " + c }

// `d` after the character `c` (whose value is `v`) at `i`.
f __step(d: Dec, v: i32, c: i32, i: i32, url: boolean): Dec =
  if d.error != "" { d }
  else if v == -2 { d }
  else if v == -3 {
    if d.pads == 0 && d.count < 2 { __fail(d, "unexpected `=` (padding comes only after two or three characters of a group)", i) }
    else if d.pads > 0 && d.pads == d.need { __fail(d, "too much padding", i) }
    else {
      let need = if d.pads == 0 { 4 - d.count } else { d.need }
      let e = if d.pads == 0 { __finish(d) } else { d }
      Dec { bits: e.bits, count: e.count, last: e.last, pads: d.pads + 1, need, error: e.error, at: e.at }
    }
  }
  else if d.pads > 0 { __fail(d, "unexpected " + __shown(c) + " after the padding", i) }
  else if v == -1 {
    if url { __fail(d, "unexpected " + __shown(c) + " (from the standard alphabet, which `url = true` leaves out)", i) }
    else { __fail(d, "unexpected " + __shown(c) + " (from the URL-safe alphabet: decode with `url = true`)", i) }
  }
  else if v == -4 { __fail(d, "unexpected " + __shown(c), i) }
  else if d.count == 3 { Dec { bits: 0, count: 0, last: i, pads: 0, need: 0, error: "", at: 0 } }
  else { Dec { bits: d.bits * 64 + v, count: d.count + 1, last: i, pads: 0, need: 0, error: "", at: 0 } }

struct Read { values: [i32], dec: Dec }

// The bytes the values (6 bits each) make: three for each four, then one for two left
// over, or two for three.
f __bytes(values: [i32]): bytes = {
  let n = values.length()
  let out = for g in 0..((n + 3) / 4) |[]| |out| {
    let k = g * 4
    let left = n - k
    let v = values[k] * 262144 + values[k + 1] * 4096 + (if left > 2 { values[k + 2] * 64 } else { 0 }) + (if left > 3 { values[k + 3] } else { 0 })
    if left > 3 { out.push(v / 65536).push(v / 256 % 256).push(v % 256) }
    else if left == 3 { out.push(v / 65536).push(v / 256 % 256) }
    else { out.push(v / 65536) }
  }
  out.to_bytes()
}

// The bytes `text` encodes, as a string or as bytes (which can only be ASCII).
f __decode(text: string | bytes, url: boolean): Result<bytes, Base64Error> = {
  let codes = if text is string { for c in text.chars() __code_of(c) } else { for x in text x as i32 }
  let start = Read { values: [], dec: Dec { bits: 0, count: 0, last: 0, pads: 0, need: 0, error: "", at: 0 } }
  let read = for c in codes |start| |r, i| {
    let v = __value(c, url)
    let dec = __step(r.dec, v, c, i, url)
    if v >= 0 && dec.error == "" { Read { values: r.values.push(v), dec } } else { Read { values: r.values, dec } }
  }
  let d = read.dec
  let end = if d.error != "" { d }
    else if d.pads > 0 && d.pads < d.need { __fail(d, "the padding isn't finished", codes.length()) }
    else if d.pads > 0 { d }
    else { __finish(d) }
  if end.error != "" { Result::Err { error: Base64Error { reason: end.error, at: end.at } } }
  else { Result::Ok { value: __bytes(read.values) } }
}
"#
  };
}

/// The native version: `encode` and `decode` are the shared code.
const SOURCE: &str = concat!(
  common!(),
  r#"
// The text for `data`'s bytes (a string's are its UTF-8), in the standard alphabet or,
// with `url`, the URL-safe one, with `=` to fill the last group of four when `padding`.
pub f encode(data: string | bytes, url: boolean = false, padding: boolean = true): string =
  __encode(data, url, padding)

// The bytes `text` encodes, as a string or as bytes (which can only be ASCII).
pub f decode(text: string | bytes, url: boolean = false): Result<bytes, Base64Error> =
  __decode(text, url)
"#
);

/// JavaScript's, over the engine's own base64 (`js/base64.js`): `toBase64` and
/// `fromBase64` where it has them, `btoa` and `atob` where it doesn't. Encoding there
/// gives what the shared code would. `__b64_decode` gives empty bytes for anything it
/// isn't sure of (`""`, whitespace only, or text breaking a rule), and the shared code
/// then decides, so results and errors are the same as natively.
const JS_SOURCE: &str = concat!(
  common!(),
  r#"
// The text for `data`'s bytes (a string's are its UTF-8), in the standard alphabet or,
// with `url`, the URL-safe one, with `=` to fill the last group of four when `padding`.
pub f encode(data: string | bytes, url: boolean = false, padding: boolean = true): string =
  __b64_encode(__bytes_of(data), url, padding)

// The bytes `text` encodes, as a string or as bytes (which can only be ASCII).
pub f decode(text: string | bytes, url: boolean = false): Result<bytes, Base64Error> = {
  let fast = __b64_decode(text, url)
  if fast.length() > 0 { Result::Ok { value: fast } } else { __decode(text, url) }
}
"#
);

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "base64",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: Some(JS_SOURCE),
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__code_of",
      backends: BackendSet::ALL,
      signature: string_to_code,
    },
    ExternalDescriptor {
      name: "__from_code",
      backends: BackendSet::ALL,
      signature: number_to_string,
    },
    ExternalDescriptor {
      name: "__b64_encode",
      backends: BackendSet::JS,
      signature: js_encode_ty,
    },
    ExternalDescriptor {
      name: "__b64_decode",
      backends: BackendSet::JS,
      signature: js_decode_ty,
    },
  ],
};

fn string_to_code() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::i32())),
  }
}

fn number_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(Ty::String(None))),
  }
}

/// `__b64_encode(data, url, padding)`.
fn js_encode_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Bytes(None), Ty::Boolean(None), Ty::Boolean(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}

/// `__b64_decode(text, url)`: the bytes, or empty bytes to leave it to the shared code.
fn js_decode_ty() -> Ty {
  Ty::Function {
    params: vec![
      Ty::union(vec![Ty::String(None), Ty::Bytes(None)]),
      Ty::Boolean(None),
    ],
    ret: Some(Box::new(Ty::Bytes(None))),
  }
}
