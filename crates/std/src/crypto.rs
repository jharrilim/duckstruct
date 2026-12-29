//! Standard library `crypto` module (`use crypto::{ sha1, sha256, sha512, Hasher, hmac_sha256,
//! hmac_sha512, equal, pbkdf2_sha256, scrypt, Scrypt, hash_password, verify_password,
//! CryptoError, sign_token, verify_token, TokenError }`): hashes, on both backends (see docs/design/crypto.md).
//!
//! Each function is a leaf: natively a call into `crypto.c` over the bundled Mbed TLS,
//! linked only into a program that uses one; in JavaScript `js/crypto.js`, in pure
//! JavaScript so it runs in a browser. Nothing here is worked out when compiling.
//!
//! - `sha256` and `sha512` give the FIPS 180-4 digest of the bytes: 32 and 64 bytes.
//! - `sha1` gives its 20 bytes: for formats that name things by it, and not for security.
//! - A `Hasher` hashes data given in parts. How far it has got is bytes: `__crypto_start(kind)`
//!   (1 for SHA-1, 2 for SHA-256, 3 for SHA-512) gives them, `__crypto_add(state, data)` gives
//!   those after `data`, and `__crypto_end(state)` the digest. `__crypto_start_checked()` starts
//!   a SHA-1 that looks for collision attacks, which `__crypto_attacked(state)` tells of. What
//!   the bytes are is each backend's own business.
//! - `hmac_sha256` and `hmac_sha512` give the RFC 2104 HMAC of `data` under `key`, any key
//!   length (one longer than the hash's block is hashed first, an empty one is allowed).
//! - `equal` is whether two bytes values hold the same bytes, in a time that depends only
//!   on their lengths: for comparing a MAC or a hash with one that was sent.
//! - `pbkdf2_sha256` and `scrypt` are slow on purpose, so they're tasks: natively a job for
//!   `crypto.c`'s helper thread, through one `net` leaf, `__crypto_kdf`; in JavaScript worked
//!   out at once, the task already done. Parameters out of range stop the program.
//! - `hash_password` and `verify_password` are Duckstruct over those: a PHC string written,
//!   and PHC's, passlib's and werkzeug's read, with limits on what a stored string may ask.
//! - `sign_token` and `verify_token` are an HMAC over a payload and a time, for signed
//!   cookies and links (see docs/design/cookies.md).

use tycheck::typed_hir::Ty;

use crate::compress::{leaf, signature};
use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/crypto.ds");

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
      name: "__crypto_sha1",
      backends: BackendSet::ALL,
      signature: digest_ty,
    },
    leaf("__crypto_start", || signature("n", 'b')),
    leaf("__crypto_start_checked", || signature("", 'b')),
    leaf("__crypto_add", || signature("bb", 'b')),
    leaf("__crypto_end", || signature("b", 'b')),
    leaf("__crypto_attacked", || signature("b", 'n')),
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
