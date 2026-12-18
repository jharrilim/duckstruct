//! Standard library `crypto` module (`use crypto::{ sha256, sha512, hmac_sha256,
//! hmac_sha512, equal }`): hashes, on both backends (see docs/design/crypto.md).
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
