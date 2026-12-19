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

// Each version is `base64.common.ds`, what both backends share (everything but `encode` and
// `decode` themselves), then its own `encode` and `decode`.

/// The native version: `encode` and `decode` are the shared code.
const SOURCE: &str = concat!(
  include_str!("../ds/base64.common.ds"),
  include_str!("../ds/base64.native.ds")
);

/// JavaScript's, over the engine's own base64 (`js/base64.js`): `toBase64` and
/// `fromBase64` where it has them, `btoa` and `atob` where it doesn't. Encoding there
/// gives what the shared code would. `__b64_decode` gives empty bytes for anything it
/// isn't sure of (`""`, whitespace only, or text breaking a rule), and the shared code
/// then decides, so results and errors are the same as natively.
const JS_SOURCE: &str = concat!(
  include_str!("../ds/base64.common.ds"),
  include_str!("../ds/base64.js.ds")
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
