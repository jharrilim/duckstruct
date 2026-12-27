//! Standard library `big` module (`use big::{ BigInt }`): whole numbers of any size, on both
//! backends (see docs/design/big.md).
//!
//! The type and its methods are Duckstruct, which also checks what's given (a division by zero, a
//! negative exponent). The arithmetic is in leaves: natively calls into `big.c`, linked only into a
//! program that uses one; in JavaScript `js/big.js`, over JavaScript's own `BigInt`. The one field of
//! a `BigInt` is only for the leaves: bytes natively, as it's declared, and a JavaScript `BigInt` there.
//! Two numbers are equal when it is, on both.

use tycheck::typed_hir::{NumTy, Ty};

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/big.ds");

/// A function's type, a letter for each: `b` for a number's bytes, `n` for an `f64`, `i` for an
/// `i64`, `u` for a `u64` and `s` for a string.
fn signature(params: &str, ret: char) -> Ty {
  let ty = |c: char| match c {
    'b' => Ty::Bytes(None),
    's' => Ty::String(None),
    'i' => Ty::num(NumTy::I64),
    'u' => Ty::num(NumTy::U64),
    _ => Ty::num(NumTy::F64),
  };
  Ty::Function {
    params: params.chars().map(ty).collect(),
    ret: Some(Box::new(ty(ret))),
  }
}

const fn leaf(name: &'static str, signature: fn() -> Ty) -> ExternalDescriptor {
  ExternalDescriptor {
    name,
    backends: BackendSet::ALL,
    signature,
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "big",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    leaf("__big_of", || signature("i", 'b')),
    leaf("__big_of_u64", || signature("u", 'b')),
    leaf("__big_add", || signature("bb", 'b')),
    leaf("__big_sub", || signature("bb", 'b')),
    leaf("__big_mul", || signature("bb", 'b')),
    // The divisor isn't 0.
    leaf("__big_div", || signature("bb", 'b')),
    leaf("__big_rem", || signature("bb", 'b')),
    leaf("__big_neg", || signature("b", 'b')),
    // -1, 0 or 1.
    leaf("__big_compare", || signature("bb", 'n')),
    leaf("__big_sign", || signature("b", 'n')),
    // How many bits the magnitude has.
    leaf("__big_bits", || signature("b", 'n')),
    // Times 2 to a whole power, rounded down.
    leaf("__big_shift", || signature("bn", 'b')),
    // Divided by 2 to a whole power above 0, to the nearest: from halfway, to the even one.
    leaf("__big_near", || signature("bn", 'b')),
    leaf("__big_pow", || signature("bn", 'b')),
    // The exponent isn't below 0, and the modulus is above it.
    leaf("__big_pow_mod", || signature("bbb", 'b')),
    leaf("__big_gcd", || signature("bb", 'b')),
    // 0 when there's none. The modulus is above 1.
    leaf("__big_inverse", || signature("bb", 'b')),
    leaf("__big_sqrt", || signature("b", 'b')),
    // Where the text stops being a number in the base, or -1.
    leaf("__big_misread", || signature("sn", 'n')),
    leaf("__big_parse", || signature("sn", 'b')),
    leaf("__big_text", || signature("bn", 's')),
    // (The last argument: whether the lowest byte is first.)
    leaf("__big_from_bytes", || signature("bn", 'b')),
    leaf("__big_to_bytes", || signature("bnn", 'b')),
    leaf("__big_to_i64", || signature("b", 'i')),
    leaf("__big_to_f64", || signature("b", 'n')),
  ],
};
