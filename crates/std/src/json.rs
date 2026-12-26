//! Standard library `json` module (`use json::{ parse, stringify, pretty, encode, to_json,
//! Json, Field, JsonError, Access }`): JSON text to `Json` values and back.
//!
//! Written in Duckstruct, as one loop over the text's bytes, with no recursion to overflow on
//! long input. What it goes on with is what's wanted next, and a stack of the arrays and
//! objects still open. Bytes that are plain are passed over together: a string without escapes
//! is a slice of the text, and a number of up to 18 digits is worked out from them, which gives
//! the closest float. It stops at the first mistake.
//! Six leaves the backends implement by name do what the language can't yet:
//!
//! - `__parse_number(text)`: a JSON number's text (already checked against JSON's grammar)
//!   as a number. JavaScript's `Number`, C's `strtod` on LLVM.
//! - `__scaled(n, by)`: the float nearest to `n * 10^by`, or -1 where it can't tell, which
//!   `__parse_number` then does: always, on JavaScript. `number.c` on LLVM.
//! - `__code_of(text)`: the code point of its first character, `-1` for `""`.
//! - `__from_code(n)`: the character with code point `n`.
//! - `__json_text(value)`: any value as JSON text, for `encode` and `to_json`: written by
//!   each backend from the value's type, as `print`'s text is (`values.js`'s `json`, and
//!   `mir/lower/json.rs` on LLVM). The checker rejects a value JSON can't hold.
//! - `__json_quote(text)`: the text as a JSON string, in quotes and escaped: JavaScript's
//!   `JSON.stringify`, a loop over a table of each byte's escape on LLVM.
//!
//! Parsing follows RFC 8259: anything else at the top level is an error, and so is a
//! lone surrogate (`"\ud800"`), which no string can hold everywhere. An object keeps
//! its fields in order, repeated keys included; `get` finds the last. `stringify` writes
//! numbers as `print` does, a number that isn't finite as `null` (as JavaScript's
//! `JSON.stringify` does), and escapes `"`, `\` and control characters.

use tycheck::typed_hir::{NumTy, Ty};

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/json.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "json",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__parse_number",
      backends: BackendSet::ALL,
      signature: string_to_number,
    },
    ExternalDescriptor {
      name: "__scaled",
      backends: BackendSet::ALL,
      signature: integer_and_power_to_number,
    },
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
      name: "__json_text",
      backends: BackendSet::ALL,
      signature: any_to_string,
    },
    ExternalDescriptor {
      name: "__json_quote",
      backends: BackendSet::ALL,
      signature: string_to_string,
    },
  ],
};

fn string_to_number() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::f64())),
  }
}

fn integer_and_power_to_number() -> Ty {
  Ty::Function {
    params: vec![Ty::num(NumTy::I64), Ty::i32()],
    ret: Some(Box::new(Ty::f64())),
  }
}

fn string_to_code() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::i32())),
  }
}

/// `__json_text(value)`: any value as JSON text, written as the compiler knows its type to be.
fn any_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic],
    ret: Some(Box::new(Ty::String(None))),
  }
}

fn string_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}

fn number_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(Ty::String(None))),
  }
}
