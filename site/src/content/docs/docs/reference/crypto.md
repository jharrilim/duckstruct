---
title: crypto
description: SHA-256 and SHA-512 digests, HMACs, and comparing secrets safely.
---

```duckstruct nocheck
use crypto::{ sha256, sha512, hmac_sha256, hmac_sha512, equal, pbkdf2_sha256, scrypt, Scrypt }
```

`crypto` is a builtin module, on both backends: `use crypto::...` means this one, not a
`crypto.ds` of your own. Natively it calls [Mbed TLS](https://www.trustedfirmware.org/projects/mbed-tls/),
which is bundled and linked only into programs that use the module; in a page it's plain
JavaScript, so it works in any browser, secure page or not.

| Function | Gives |
| --- | --- |
| `sha256(data)` | the SHA-256 digest of `data`, a `bytes`: 32 bytes |
| `sha512(data)` | the SHA-512 digest: 64 bytes |
| `hmac_sha256(key, data)` | the HMAC-SHA-256 of `data` under `key`, both `bytes`: 32 bytes |
| `hmac_sha512(key, data)` | the HMAC-SHA-512: 64 bytes |
| `equal(a, b)` | whether `a` and `b` hold the same bytes, in a time that gives away only their lengths |
| `pbkdf2_sha256(password, salt, iterations, length = 32)` | a `Task<bytes>`: PBKDF2-HMAC-SHA256's `length` bytes |
| `scrypt(password, salt, cost = Scrypt {}, length = 32)` | a `Task<bytes>`: scrypt's `length` bytes |

```duckstruct
use crypto::{ sha256, sha512 }

print(sha256("duck".to_bytes()).to_hex())   // 2d2370db2447ff8cf4f3accd68c85aa119a9c893effd200a9b69176e9fc5eb98
print(sha512("duck".to_bytes()).length())   // 64
```

They take `bytes`: hash text as its UTF-8 bytes, with `to_bytes()`. A digest is `bytes`
too; [`to_hex()`](../bytes/) or [`base64`](../base64/)'s `encode` write it out. They follow
FIPS 180-4 and RFC 2104, and nothing about them is worked out while compiling.

## Signing with an HMAC

An HMAC is a digest only someone with the key can make: send it with the data, and when the
data comes back, make it again and compare. Compare with `equal`, not `==`: `==` stops at
the first byte that differs, so how long it takes tells someone guessing how much of their
guess was right. `equal` looks at every byte whatever they hold.

```duckstruct
use crypto::{ hmac_sha256, equal }

let key = "secret".to_bytes()
let data = "user=7".to_bytes()
let mac = hmac_sha256(key, data)
print(mac.to_hex())   // f1e5fc74182d5d7550bd0bf416add2187cfeb4e5071b221f3ebd018c5a67ea47

let sent = hmac_sha256(key, "user=7".to_bytes())
print(equal(mac, sent))                                            // true
print(equal(mac, hmac_sha256(key, "user=8".to_bytes())))           // false
```

A key may be any length: one longer than the hash's block (64 bytes for SHA-256, 128 for
SHA-512) is hashed first, as RFC 2104 says. Use a random one, from
[`random`](../random/)'s `bytes(32)`, kept secret.

## Passwords

Don't store a password's `sha256`: digests are fast on purpose, so a stolen table of them
can be tried against billions of guesses a second. A password hash is slow on purpose, and
salted, so each guess costs as much as logging in, for each account. `scrypt` is the one to
use; `pbkdf2_sha256` is for reading hashes other programs made with it.

```duckstruct
use crypto::{ scrypt, pbkdf2_sha256, Scrypt }

f main() = {
  let salt = "NaCl".to_bytes()   // for a real one, `random::bytes(16)`, stored with the hash
  print(scrypt("hunter2".to_bytes(), salt, Scrypt { log_n: 10 }).await.to_hex())
  // 35d94cfc36894115dcc30a781395ee201e9885f63459957d644bc608abfeb050
  print(pbkdf2_sha256("hunter2".to_bytes(), salt, 600000).await.to_hex())
  // 65d91d085125b03184c1e4ce4269e8fd19716171dc05a603e9065cc5b25012b4
}
main().await
```

- `Scrypt { log_n, r, p }` says how hard scrypt works: N = 2^`log_n` blocks of
  128 × `r` bytes, read and rewritten at random, `p` times over. The defaults, `log_n` 15,
  `r` 8 and `p` 1, take 32 MiB and about a tenth of a second; they're what OWASP and
  werkzeug use. `log_n` is from 1 to 30, `r` and `p` 1 or more.
- `pbkdf2_sha256` runs `iterations` HMACs for each 32 bytes it gives: OWASP asks for
  600,000.
- `length` is from 1 to 4096 bytes. Parameters out of range stop the program with a message,
  as does scrypt asking for more memory than the system will give.

They give tasks, as they take a while. In a native program the work is done on a thread of
its own, so the program goes on meanwhile: a server answers others while one person logs
in, and `time::within` can give up on one. In a page the hash is worked out when it's asked
for, and the task given is already done.

Storing and checking passwords in a standard format, `hash_password` and `verify_password`,
is coming next (see the design notes, `docs/design/crypto.md`).
