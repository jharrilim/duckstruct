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

const SOURCE: &str = r#"
// `n` bytes from the system's secure random source.
pub f bytes(n: i32): bytes = {
  if n < 0 { __stop("random::bytes needs a count of 0 or more, not " + n) }
  let b = __random_bytes(n)
  if b.length() != n { __stop("the system gave no random bytes") }
  b
}

// A random version 4 UUID, as RFC 9562 writes it: 32 lowercase hex digits in groups of
// 8, 4, 4, 4 and 12, with the version (4) and variant (10) bits set.
pub f uuid(): string = {
  let b = bytes(16)
  let set = for i in 0..16 {
    if i == 6 { (b[i] as i32) % 16 + 64 }
    else if i == 8 { (b[i] as i32) % 64 + 128 }
    else { b[i] as i32 }
  }
  let h = set.to_bytes().to_hex()
  h.slice(0, 8) + "-" + h.slice(8, 12) + "-" + h.slice(12, 16) + "-" + h.slice(16, 20) + "-" + h.slice(20, 32)
}

// 32 random bits, as a whole number from 0 up to 2^32.
f __u32(): f64 = {
  let v = __random_u32()
  if v < 0.0 { __stop("the system gave no random bytes") }
  v
}

// A whole number from 0 up to `span`: 32 random bits, drawn again while they're at or
// above `limit`, the largest multiple of `span` that fits, so each value is as likely.
f __below(span: f64, limit: f64): f64 = {
  let v = __u32()
  if v < limit { v % span } else { __below(span, limit) }
}

// A random whole number from `low` up to, not including, `high`, as `low..high` counts.
pub f int(low: i32, high: i32): i32 = {
  if high <= low { __stop("random::int needs low below high, not " + low + " and " + high) }
  let span = (high as f64) - (low as f64)
  let limit = ((4294967296.0 / span) as i64) as f64 * span
  ((low as f64) + __below(span, limit)) as i32
}

// A random number from 0 up to, not including, 1, a multiple of 2^-53.
pub f float(): f64 = {
  let a = __u32()
  let b = __u32()
  (((a / 64.0) as i32) as f64 * 134217728.0 + ((b / 32.0) as i32) as f64) / 9007199254740992.0
}

// A random element of `xs`, or `None` when it's empty.
pub f choice<T>(xs: [T]): Option<T> =
  if xs.length() == 0 { Option::None } else { Option::Some { value: xs[int(0, xs.length())] } }

// `xs`'s elements in a random order, each order as likely. Fisher-Yates on the positions,
// from the last down: `moved` holds the positions that changed.
pub f shuffle<T>(xs: [T]): [T] = {
  let n = xs.length()
  let moved = for k in 0..n |[:]| |m| {
    let i = n - 1 - k
    let j = int(0, i + 1)
    let at_i = m.get_or(i, i)
    let at_j = m.get_or(j, j)
    m.set(i, at_j).set(j, at_i)
  }
  for i in 0..n { xs[moved.get_or(i, i)] }
}
"#;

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
