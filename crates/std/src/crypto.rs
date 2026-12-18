//! Standard library `crypto` module (`use crypto::{ sha256, sha512, hmac_sha256,
//! hmac_sha512, equal, pbkdf2_sha256, scrypt, Scrypt }`): hashes, on both backends (see
//! docs/design/crypto.md).
//!
//! Each function is a leaf: natively a call into `crypto.c` over the bundled Mbed TLS,
//! linked only into a program that uses one; in JavaScript `js/crypto.js`, in pure
//! JavaScript so it runs in a browser. Nothing here is worked out when compiling.
//!
//! - `sha256` and `sha512` give the FIPS 180-4 digest of the bytes: 32 and 64 bytes.
//! - `hmac_sha256` and `hmac_sha512` give the RFC 2104 HMAC of `data` under `key`, any key
//!   length (one longer than the hash's block is hashed first, an empty one is allowed).
//! - `equal` is whether two bytes values hold the same bytes, in a time that depends only
//!   on their lengths: for comparing a MAC or a hash with one that was sent.
//! - `pbkdf2_sha256` and `scrypt` are slow on purpose, so they're tasks: natively a job for
//!   `crypto.c`'s helper thread, through one `net` leaf, `__crypto_kdf`; in JavaScript worked
//!   out at once, the task already done. Parameters out of range stop the program.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
// The SHA-256 digest of `data`: 32 bytes. A string's is of its UTF-8, `text.to_bytes()`.
pub f sha256(data: bytes): bytes = __crypto_sha256(data)

// The SHA-512 digest of `data`: 64 bytes.
pub f sha512(data: bytes): bytes = __crypto_sha512(data)

// The HMAC-SHA-256 of `data` under `key`: 32 bytes.
pub f hmac_sha256(key: bytes, data: bytes): bytes = __crypto_hmac_sha256(key, data)

// The HMAC-SHA-512 of `data` under `key`: 64 bytes.
pub f hmac_sha512(key: bytes, data: bytes): bytes = __crypto_hmac_sha512(key, data)

// Whether `a` and `b` hold the same bytes. Every byte is looked at whatever they hold, so
// the time it takes gives away only their lengths: compare a MAC that was sent with this.
pub f equal(a: bytes, b: bytes): boolean = __crypto_equal(a, b) == 1.0

// How hard scrypt works: N = 2^`log_n` blocks of 128 * `r` bytes each, which it reads and
// rewrites at random (32 MiB with these), and `p` times over. The defaults are werkzeug's
// and OWASP's.
pub struct Scrypt { log_n: i32 = 15, r: i32 = 8, p: i32 = 1 }

f __check_length(name: string, length: i32) =
  if length < 1 || length > 4096 { __stop("crypto::" + name + " gives 1 to 4096 bytes, not " + length) }

// What a password hashing job gave: the bytes, or the program stops.
f __derived(name: string, r: { ok: boolean, n: number, data: bytes, text: string }): bytes = {
  if !r.ok { __stop("crypto::" + name + " couldn't get the memory it needs") }
  r.data
}

// `length` bytes from `password` and `salt` by PBKDF2-HMAC-SHA256 (RFC 8018), `iterations`
// times over: OWASP asks for 600,000. Slow on purpose: natively it's worked out on a thread
// of its own, so the program goes on meanwhile.
pub f pbkdf2_sha256(password: bytes, salt: bytes, iterations: i32, length: i32 = 32): Task<bytes> = {
  if iterations < 1 { __stop("crypto::pbkdf2_sha256 needs 1 iteration or more, not " + iterations) }
  __check_length("pbkdf2_sha256", length)
  __derived("pbkdf2_sha256", await __crypto_kdf(0, password, salt, iterations, 0, 0, length))
}

// `length` bytes from `password` and `salt` by scrypt (RFC 7914), as hard as `cost` says.
// Slow on purpose, and it takes memory: natively it's worked out on a thread of its own, so
// the program goes on meanwhile.
pub f scrypt(password: bytes, salt: bytes, cost: Scrypt = Scrypt {}, length: i32 = 32): Task<bytes> = {
  if cost.log_n < 1 || cost.log_n > 30 { __stop("crypto::scrypt needs a log_n from 1 to 30, not " + cost.log_n) }
  if cost.r < 1 || cost.p < 1 { __stop("crypto::scrypt needs an r and a p of 1 or more, not " + cost.r + " and " + cost.p) }
  if (cost.r as f64) * (cost.p as f64) >= 1073741824.0 { __stop("crypto::scrypt needs r times p below 2^30") }
  __check_length("scrypt", length)
  __derived("scrypt", await __crypto_kdf(1, password, salt, cost.log_n, cost.r, cost.p, length))
}
"#;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "crypto",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__crypto_sha256",
      backends: BackendSet::ALL,
      signature: digest_ty,
    },
    ExternalDescriptor {
      name: "__crypto_sha512",
      backends: BackendSet::ALL,
      signature: digest_ty,
    },
    ExternalDescriptor {
      name: "__crypto_hmac_sha256",
      backends: BackendSet::ALL,
      signature: hmac_ty,
    },
    ExternalDescriptor {
      name: "__crypto_hmac_sha512",
      backends: BackendSet::ALL,
      signature: hmac_ty,
    },
    ExternalDescriptor {
      name: "__crypto_equal",
      backends: BackendSet::ALL,
      signature: equal_ty,
    },
    ExternalDescriptor {
      name: "__crypto_kdf",
      backends: BackendSet::ALL,
      signature: kdf_ty,
    },
  ],
};

/// `__crypto_sha256(data)`: the digest.
fn digest_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Bytes(None)],
    ret: Some(Box::new(Ty::Bytes(None))),
  }
}

/// `__crypto_hmac_sha256(key, data)`: the HMAC.
fn hmac_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Bytes(None), Ty::Bytes(None)],
    ret: Some(Box::new(Ty::Bytes(None))),
  }
}

/// `__crypto_equal(a, b)`: 1 when they hold the same bytes, else 0.
fn equal_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Bytes(None), Ty::Bytes(None)],
    ret: Some(Box::new(Ty::f64())),
  }
}

/// `__crypto_kdf(what, password, salt, a, b, c, length)`: PBKDF2 (`what` 0) with `a`
/// iterations, or scrypt (1) with N = 2^`a`, r = `b` and p = `c`; `net`'s outcome, whose
/// `data` is the bytes, or which fails when scrypt's memory can't be had.
fn kdf_ty() -> Ty {
  let n = Ty::number();
  Ty::Function {
    params: vec![
      n.clone(),
      Ty::Bytes(None),
      Ty::Bytes(None),
      n.clone(),
      n.clone(),
      n.clone(),
      n,
    ],
    ret: Some(Box::new(crate::net::outcome())),
  }
}
