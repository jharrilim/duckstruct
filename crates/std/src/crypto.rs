//! Standard library `crypto` module (`use crypto::{ sha256, sha512, hmac_sha256,
//! hmac_sha512, equal, pbkdf2_sha256, scrypt, Scrypt, hash_password, verify_password,
//! CryptoError, sign_token, verify_token, TokenError }`): hashes, on both backends (see docs/design/crypto.md).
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
//! - `hash_password` and `verify_password` are Duckstruct over those: a PHC string written,
//!   and PHC's, passlib's and werkzeug's read, with limits on what a stored string may ask.
//! - `sign_token` and `verify_token` are an HMAC over a payload and a time, for signed
//!   cookies and links (see docs/design/cookies.md).

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
use base64::{ encode as __base64_encode, decode as __base64_decode }
use random::{ bytes as __random_bytes }
use time::{ now as __now }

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

// Why `verify_password` couldn't check a password: the stored hash is in a form it can't
// read, or asks for more work or memory than is safe to give it.
pub struct CryptoError { reason: string }

impl Error for CryptoError {
  f message(self) = self.reason
}

// A password hashed for storing, as a PHC string: scrypt with the `Scrypt` defaults, a
// salt of 16 random bytes and a 32-byte hash, both in base64 without padding,
// `$scrypt$ln=15,r=8,p=1$<salt>$<hash>`. Each call gives a different string, as the salt is
// new; `verify_password` checks a password against it. Slow on purpose, as `scrypt` is.
pub f hash_password(password: string): Task<string> = {
  let salt = __random_bytes(16)
  let hash = await scrypt(password.to_bytes(), salt)
  "$scrypt$ln=15,r=8,p=1$" + __base64_encode(salt, padding = false) + "$" + __base64_encode(hash, padding = false)
}

// What a stored hash says to work out: scrypt with N = 2^`a`, `r` and `p`, or PBKDF2 with
// `a` iterations; over `salt`, giving as many bytes as `hash` has.
struct __Recipe { scrypt: boolean, a: i32, r: i32, p: i32, salt: bytes, hash: bytes }

f __unreadable(why: string): Result<__Recipe, CryptoError> =
  Result::Err { error: CryptoError { reason: "the stored password hash " + why } }

// The whole number `text` writes in at most `most` digits, or -1 when it writes something
// else.
f __digits(text: string, most: i32): f64 = {
  let digits = for c in text.chars() |text.length() > 0 && text.length() <= most| |ok| if "0123456789".contains(c) { ok } else { break false }
  if !digits { 0.0 - 1.0 }
  else {
    match text.to_number() {
      Option::Some { value } => value as f64,
      Option::None => 0.0 - 1.0,
    }
  }
}

// The whole number `text` writes in digits, or -1 when it writes something else or a number
// above 2^31 - 1.
f __whole(text: string): i32 = {
  let n = __digits(text, 10)
  if n > 2147483647.0 { 0 - 1 } else { n as i32 }
}

// The bytes base64 text writes, with or without padding, and with `.` for `+` as passlib
// writes it; empty bytes when it isn't base64.
f __base64(text: string): bytes =
  match __base64_decode(text.replace(".", "+")) {
    Result::Ok { value } => value,
    Result::Err { error } => b"",
  }

// The bytes hex text writes, in either case; empty bytes when it isn't hex.
f __hex(text: string): bytes = {
  let values = for c in text.to_lowercase().chars() "0123456789abcdef".index_of(c)
  let ok = for v in values |values.length() % 2 == 0| |ok| if v < 0 { break false } else { ok }
  if !ok { b"" } else { (for k in 0..(values.length() / 2) values[k * 2] * 16 + values[k * 2 + 1]).to_bytes() }
}

// The k with 2^k = `n`, or -1 when `n` isn't a power of two from 2 to 2^30.
f __log2(n: i32): i32 =
  for k in 1..31 |0 - 1| |found| if (1 << k) == n { break k } else { found }

// The recipe, when its numbers are ones that are safe to run: scrypt's memory, 128 * r * N
// bytes, at most 256 MiB, and p at most 16; PBKDF2's iterations at most 10 million; a salt of
// 1 to 1024 bytes and a hash of 16 to 4096.
f __recipe(scrypt: boolean, a: i32, r: i32, p: i32, salt: bytes, hash: bytes): Result<__Recipe, CryptoError> =
  if a < 0 || r < 0 || p < 0 { __unreadable("has a parameter that isn't a whole number") }
  else if salt.length() == 0 { __unreadable("has a salt that can't be read") }
  else if hash.length() == 0 { __unreadable("has a hash that can't be read") }
  else if salt.length() > 1024 { __unreadable("has a salt longer than 1024 bytes") }
  else if hash.length() < 16 || hash.length() > 4096 { __unreadable("has a hash of " + hash.length() + " bytes, not 16 to 4096") }
  else if scrypt && (a < 1 || r < 1 || p < 1) { __unreadable("has scrypt parameters below 1") }
  else if scrypt && (a > 21 || (r as f64) * 128.0 * ((1 << a) as f64) > 268435456.0) { __unreadable("asks scrypt for more than 256 MiB") }
  else if scrypt && p > 16 { __unreadable("asks scrypt for a p above 16") }
  else if !scrypt && a < 1 { __unreadable("asks PBKDF2 for no iterations") }
  else if !scrypt && a > 10000000 { __unreadable("asks PBKDF2 for more than 10 million iterations") }
  else { Result::Ok { value: __Recipe { scrypt, a, r, p, salt, hash } } }

// PHC's `$scrypt$ln=<log N>,r=<r>,p=<p>$<salt>$<hash>`, as passlib and `hash_password`
// write it.
f __read_phc_scrypt(parts: [string]): Result<__Recipe, CryptoError> = {
  let params = parts[2].split(",")
  if parts.length() != 5 || params.length() != 3 || !params[0].starts_with("ln=") || !params[1].starts_with("r=") || !params[2].starts_with("p=") {
    __unreadable("isn't `$scrypt$ln=...,r=...,p=...$<salt>$<hash>`")
  }
  else { __recipe(true, __whole(params[0].slice(3)), __whole(params[1].slice(2)), __whole(params[2].slice(2)), __base64(parts[3]), __base64(parts[4])) }
}

// PHC's `$pbkdf2-sha256$i=<iterations>$<salt>$<hash>` (with an `,l=<length>` the hash's
// length says), or passlib's `$pbkdf2-sha256$<iterations>$<salt>$<hash>`.
f __read_phc_pbkdf2(parts: [string]): Result<__Recipe, CryptoError> =
  if parts.length() != 5 { __unreadable("isn't `$pbkdf2-sha256$<iterations>$<salt>$<hash>`") }
  else {
    let rounds = if parts[2].starts_with("i=") { parts[2].slice(2).split(",")[0] } else { parts[2] }
    __recipe(false, __whole(rounds), 0, 0, __base64(parts[3]), __base64(parts[4]))
  }

// werkzeug's `scrypt:<N>:<r>:<p>$<salt>$<hex>` and `pbkdf2:sha256:<iterations>$<salt>$<hex>`
// (`scrypt` and `pbkdf2:sha256` alone are its defaults), whose salt is used as text.
f __read_werkzeug(parts: [string]): Result<__Recipe, CryptoError> = {
  let method = parts[0].split(":")
  let salt = if parts.length() == 3 { parts[1].to_bytes() } else { b"" }
  let hash = if parts.length() == 3 { __hex(parts[2]) } else { b"" }
  if parts.length() != 3 { __unreadable("isn't `<method>$<salt>$<hash>`") }
  else if method[0] == "scrypt" && method.length() == 1 { __recipe(true, 15, 8, 1, salt, hash) }
  else if method[0] == "scrypt" && method.length() == 4 {
    let n = __whole(method[1])
    let log_n = if n < 0 { 0 } else { __log2(n) }
    if log_n < 0 { __unreadable("has a scrypt N that isn't a power of two") }
    else { __recipe(true, log_n, __whole(method[2]), __whole(method[3]), salt, hash) }
  }
  else if method[0] == "pbkdf2" && method.length() <= 3 && (method.length() == 1 || method[1] == "sha256") {
    __recipe(false, if method.length() == 3 { __whole(method[2]) } else { 600000 }, 0, 0, salt, hash)
  }
  else if method[0] == "pbkdf2" && method[1] != "sha256" { __unreadable("uses a hash crypto doesn't have, " + method[1]) }
  else { __unreadable("isn't `scrypt:<N>:<r>:<p>` or `pbkdf2:sha256:<iterations>`") }
}

f __read_stored(stored: string): Result<__Recipe, CryptoError> = {
  let parts = stored.split("$")
  if stored.starts_with("$scrypt$") { __read_phc_scrypt(parts) }
  else if stored.starts_with("$pbkdf2-sha256$") { __read_phc_pbkdf2(parts) }
  else if stored.starts_with("scrypt") || stored.starts_with("pbkdf2") { __read_werkzeug(parts) }
  else { __unreadable("isn't in a form crypto reads (PHC's scrypt or pbkdf2-sha256, or werkzeug's)") }
}

// Whether `password` is the one `stored` was made from: `Ok(false)` when it isn't, `Err` when
// `stored` can't be read or asks too much (see `CryptoError`). It reads what `hash_password`
// writes, PHC's `$scrypt$...` and `$pbkdf2-sha256$...` (passlib's included), and werkzeug's
// `scrypt:...` and `pbkdf2:sha256:...`, so users kept by a Flask app can log in. The hashes
// are compared with `equal`. Slow on purpose, as the hash it checks against was.
pub f verify_password(password: string, stored: string): Task<Result<boolean, CryptoError>> = {
  match __read_stored(stored) {
    Result::Err { error } => Result::Err { error },
    Result::Ok { value } => {
      let got = if value.scrypt {
        await scrypt(password.to_bytes(), value.salt, Scrypt { log_n: value.a, r: value.r, p: value.p }, value.hash.length())
      } else {
        await pbkdf2_sha256(password.to_bytes(), value.salt, value.a, value.hash.length())
      }
      Result::Ok { value: equal(got, value.hash) }
    },
  }
}

// Why `verify_token` turned a token down: `expired` when it was signed too long ago, and
// otherwise its signature doesn't match or it isn't a token.
pub struct TokenError { reason: string, expired: boolean = false }

impl Error for TokenError {
  f message(self) = self.reason
}

// The HMAC a token carries, of its payload and time under `secret` for `purpose`.
f __token_mac(body: string, secret: bytes, purpose: string): bytes = {
  if secret.length() < 16 {
    __stop("crypto::sign_token and verify_token need a secret of 16 bytes or more, not " + secret.length() + ": random::bytes(32) makes one")
  }
  hmac_sha256(secret, (purpose.to_bytes().length() + ":" + purpose + ":" + body).to_bytes())
}

// `payload` signed with `secret`, for `purpose`, and the time: `<payload>.<seconds>.<mac>`,
// URL- and cookie-safe. Anyone can read the payload; only someone with the secret can make
// a token that `verify_token` takes. Give each use its own `purpose` (a "session", a
// "reset" link), so a token made for one can't be used for another.
pub f sign_token(payload: string, secret: bytes, purpose: string = ""): string = {
  let body = __base64_encode(payload, url = true, padding = false) + "." + ((__now() / 1000.0) as i64)
  body + "." + __base64_encode(__token_mac(body, secret, purpose), url = true, padding = false)
}

f __bad_token(reason: string): Result<string, TokenError> = Result::Err { error: TokenError { reason } }

// The payload of a token `sign_token` made with `secret` and `purpose`, or `Err` when its
// signature doesn't match, it isn't a token, or it was signed more than `max_age` seconds
// ago (below 0: no limit), with `expired` set.
pub f verify_token(token: string, secret: bytes, max_age: number = -1, purpose: string = ""): Result<string, TokenError> = {
  let parts = token.split(".")
  if parts.length() != 3 { __bad_token("not a signed token") }
  else {
    let mac = match __base64_decode(parts[2], url = true) { Result::Ok { value } => value, Result::Err { error } => b"" }
    let seconds = __digits(parts[1], 15)
    if !equal(mac, __token_mac(parts[0] + "." + parts[1], secret, purpose)) { __bad_token("the token's signature doesn't match") }
    else if seconds < 0.0 { __bad_token("not a signed token") }
    else if max_age >= 0 && __now() / 1000.0 - seconds > max_age {
      Result::Err { error: TokenError { reason: "the token is more than " + max_age + " seconds old", expired: true } }
    }
    else {
      match __base64_decode(parts[0], url = true) {
        Result::Ok { value } => match value.to_text() {
          Result::Ok { value } => Result::Ok { value },
          Result::Err { error } => __bad_token("not a signed token"),
        },
        Result::Err { error } => __bad_token("not a signed token"),
      }
    }
  }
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
