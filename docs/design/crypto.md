# Hashes and passwords: the `crypto` module

Status: built, all five steps. Users' docs: the reference page
(`site/.../reference/crypto.md`), listed on the modules page. Signed tokens
(`sign_token`, `verify_token`) came after, for cookies: [cookies.md](cookies.md).

Asked for in [jharrilim/duckstruct#30](https://github.com/jharrilim/duckstruct/issues/30): what a
web app needs to log people in and to name files by their content.
[sqlite.md](sqlite.md) lists the same set for Postgres's SCRAM-SHA-256 login. Signed cookies
([jharrilim/duckstruct#29](https://github.com/jharrilim/duckstruct/issues/29)) are built on it.

## Goal

```duckstruct nocheck
use crypto::{ sha256, hmac_sha256, hash_password, verify_password, equal }

let digest = sha256(file_bytes).to_hex()          // 64 hex digits
let mac = hmac_sha256(secret, payload.to_bytes())  // 32 bytes

let stored = hash_password("hunter2").await        // $scrypt$ln=15,r=8,p=1$...$...
print(verify_password("hunter2", stored).await?)   // true

print(equal(mac, sent_mac))                        // takes as long whatever they hold
```

## The API

```duckstruct nocheck
sha256(data: bytes): bytes                        // 32 bytes
sha512(data: bytes): bytes                        // 64 bytes
hmac_sha256(key: bytes, data: bytes): bytes
hmac_sha512(key: bytes, data: bytes): bytes
pbkdf2_sha256(password: bytes, salt: bytes, iterations: i32, length: i32): Task<bytes>
scrypt(password: bytes, salt: bytes, cost: Scrypt, length: i32): Task<bytes>
hash_password(password: string): Task<string>
verify_password(password: string, stored: string): Task<Result<boolean, CryptoError>>
equal(a: bytes, b: bytes): boolean

struct Scrypt { log_n: i32 = 15, r: i32 = 8, p: i32 = 1 }
struct CryptoError { reason: string }            // implements `Error`
```

Text is hashed as its UTF-8 bytes (`text.to_bytes()`), and a digest is `bytes`, which
`to_hex()` and `base64` write out. `hash_password` and `verify_password` take strings, as a
password comes from a form as one.

## Decisions

- **The algorithms are native code and a JavaScript file, not Duckstruct.** Even with bitwise
  operators, password hashing is slow on purpose: PBKDF2 at a sensible strength is about
  600,000 HMACs, and scrypt reads and rewrites a 32 MiB buffer at random. Written in
  Duckstruct, with arrays rebuilt at each step and floats in a browser, it would be many times
  slower than C, so logins would be slow or hashes weak for the time they take. Hashing a
  file to name it needs speed too. And whether a comparison takes the same time whatever it
  finds can't be promised from Duckstruct code on either backend.
- **Natively, from the vendored mbedtls**: SHA-256, SHA-512, HMAC and PBKDF2, audited, and
  already built (and cached) for TLS. (This Mbed TLS keeps its own HMAC out of its public
  interface, so `crypto.c` does RFC 2104's two hashes over the public `mbedtls_md_*`
  functions: a dozen lines. `equal` is its `mbedtls_ct_memcmp`.) A program that uses `crypto` links its library, as one
  that uses `https` does. scrypt isn't in mbedtls: its core (Salsa20/8, BlockMix, ROMix, RFC
  7914) is about 80 lines of our own C in a `crypto.c`, over mbedtls's PBKDF2.
- **SHA-1 and SHA-256 with the processor's own instructions**, where it has them (`sha.c`): x86-64's SHA
  extensions, and ARM's for SHA-1, as mbedtls uses those for SHA-256 itself. mbedtls has none of the others.
  Whether the processor has them is asked when the program runs, and what a `Hasher` holds is the same with
  and without. On an x86-64 server, SHA-256 went from 300 MB/s to 1,350, and SHA-1 from 630 to 1,400; of 256
  bytes, from 1.1 µs to 0.3, and 0.48 to 0.24. `sha1_checked` has to see each step of a hash, so it's as it was.
- **In JavaScript, `js/crypto.js`**, pure JavaScript, as the runtime files must run in a
  browser: Web Crypto's `subtle.digest` is asynchronous and only in secure pages, and Node's
  `crypto` isn't in a browser. SHA-256 and SHA-512 (the latter over `BigInt`s or pairs of 32
  bits), HMAC, PBKDF2 and scrypt, on `Uint8Array`s.
- **Password hashing is a task, run off the main thread natively.** It takes 50 to 100 ms by
  design; run on the main thread, a server would stop answering everyone else for each login.
  It goes to a helper thread of `crypto.c`'s own, which `net.c`'s wait loop hears from as it
  hears from `files.c`'s. One thread: two logins at once take turns. In JavaScript it's
  worked out at once, and the task given is already done, so the code is the same on both.
  `pbkdf2_sha256` and `scrypt` are tasks for the same reason. The digests and HMACs are plain
  calls: they take microseconds a kilobyte.
- **`hash_password` writes a PHC string**, the format passlib, argon2 and most libraries
  outside Python's werkzeug use: `$scrypt$ln=15,r=8,p=1$<salt>$<hash>`, the salt 16 random
  bytes (`random::bytes`), the hash 32, both in base64 without padding. scrypt with N = 2^15,
  r = 8, p = 1 (32 MiB, the werkzeug and OWASP figure) is the default, as it's harder to break
  with many processors at once than PBKDF2.
- **`verify_password` also reads werkzeug's**, so a Flask app's existing users can log in to a
  Duckstruct one: `scrypt:32768:8:1$<salt>$<hex>` and `pbkdf2:sha256:600000$<salt>$<hex>`,
  whose salt is text used as its UTF-8 bytes. And PHC's `$pbkdf2-sha256$i=...$<salt>$<hash>`
  (passlib writes its base64 with `.` for `+`). It gives `Ok(false)` for a wrong password and
  `Err` for a string it can't read, or parameters too large to be safe to run (a stored string
  could otherwise ask for gigabytes).
- **`equal` compares in the same time whatever the bytes hold**: every byte is looked at, the
  differences ORed together, and only the lengths are let out. Natively that's C; in
  JavaScript it's as close as a JIT allows. `verify_password` uses it.
- **SHA-1 is there for formats that name things by it,** git's first of all, and its docs say it
  isn't for security. It was left out at first.
- **Hashing in parts is a value, not a handle.** A `Hasher` holds how far a hash has got as bytes
  (its state's words, how much it has had, and what doesn't fill a block yet), and `add` gives
  another. So nothing is open, nothing leaks if it's dropped, and two hashes can go on from one
  start. It costs a new block of 100 to 200 bytes for each `add`: 44 ns natively for ten bytes, and
  nothing that can be measured for parts of a few kilobytes. Natively it's over Mbed TLS's
  `mbedtls_sha1_context` and the others, which are plain structs, as `mbedtls_md_context_t` is a
  pointer to more.
- **Looking for SHA-1 collision attacks is its own start,** `Hasher::sha1_checked`, not a setting of
  `sha1`: it's half as slow again, and only a program that takes others' objects wants it. Natively
  it's `sha1collisiondetection`, unchanged, in `vendor/sha1dc`, linked only into programs that call
  it. In JavaScript it's `js/sha1dc.js`: its `ubc_check` turned into JavaScript, checked against
  the C on 200,000 blocks, and its table of 32 differences worked out from their K and b rather than
  carried. Both find the attack in the files of the two published collisions (SHAttered's and
  "SHA-1 is a Shambles"'). The digest is SHA-1's even then: the library can give another, but then
  a program couldn't say which object it was.
- **No MD5, ciphers or signatures yet.** Encryption (AES-GCM, ChaCha20-Poly1305) and signatures (Ed25519) are for when
  something needs them: mbedtls has the first two.

## Tests

- RFC and FIPS vectors on both backends: SHA-256 and SHA-512 (FIPS 180-4, including the empty
  input and one of a million `a`s), HMAC (RFC 4231's seven cases), PBKDF2-HMAC-SHA256 (RFC
  7914's), scrypt (RFC 7914's, the large one natively only).
- `hash_password` then `verify_password`, right and wrong; strings werkzeug and passlib wrote;
  strings that don't parse and ones that ask too much.
- A server answering while a password is hashed (natively the hashing is off the main thread).

## Steps

1. Bitwise operators ([bitwise.md](bitwise.md)), which a few of the pieces around this (the
   base64 of salts, checking a hash's length) are easier with, and which are worth having on
   their own.
2. The digests, HMAC and `equal`, natively and in JavaScript, with their vectors. *(Done:
   `tests/programs/crypto_digests.ds`.)*
3. PBKDF2 and scrypt, as tasks off the main thread natively. *(Done:
   `tests/programs/crypto_kdfs.ds` and `crypto_off_thread.ds`. Natively they're a `net` leaf,
   `__crypto_kdf`, a job for a helper thread of `crypto.c`'s own (as `files.c` has one), so
   file jobs don't wait behind a hash. PBKDF2 is ours too, over `mbedtls_md_*`, with the
   padded keys hashed once and cloned for each iteration. `length` is capped at 4096 bytes.)*
4. `hash_password` and `verify_password`, written in Duckstruct over those. *(Done:
   `tests/programs/crypto_passwords.ds`, with strings made by Python's `hashlib` in each
   format. Too much to run is: scrypt over 256 MiB or with a `p` above 16, PBKDF2 over 10
   million iterations, a salt over 1024 bytes, a hash under 16 or over 4096. werkzeug's bare
   `scrypt` and `pbkdf2:sha256` are its defaults, as it reads them.)*
5. Docs: a reference page for `crypto`; [sqlite.md](sqlite.md)'s list. *(Done: the reference
   page came with steps 2 to 4; the modules page lists it.)*
