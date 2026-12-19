//! Standard library `random` module (`use random::{ bytes, uuid, int, float, choice,
//! shuffle }`): random values from the system's secure random source, on both backends.
//!
//! Written in Duckstruct over two leaves: `__random_bytes(n)`, `n` bytes from the system
//! (`getentropy`, natively; `crypto.getRandomValues` in JavaScript), or empty bytes if
//! the system gave none; and `__random_u32()`, 32 bits from a small buffer of the same,
//! refilled as it runs out (as `arc4random` does), or -1. Nothing can seed it, so nothing
//! can make it predictable: right for ids, salts and names, and fine for dice and
//! shuffles. Nothing here is ever worked out when compiling, and two calls are two draws.
//!
//! Every draw is unbiased: `int` rejects the top of the 32-bit range that doesn't divide
//! evenly by how many values it can give, `float` uses 53 bits (every `f64` it can give is
//! equally likely), and `shuffle` is Fisher-Yates over `int`.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/random.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "random",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__random_bytes",
      backends: BackendSet::ALL,
      signature: random_bytes_ty,
    },
    ExternalDescriptor {
      name: "__random_u32",
      backends: BackendSet::ALL,
      signature: random_u32_ty,
    },
  ],
};

/// `__random_bytes(n)`: `n` bytes from the system, or empty bytes if it gave none.
fn random_bytes_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(Ty::Bytes(None))),
  }
}

/// `__random_u32()`: 32 random bits as a whole number, or -1 if the system gave none.
fn random_u32_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::f64())),
  }
}
