---
title: crypto
description: SHA-256 and SHA-512 digests, HMACs, password hashing, signed tokens, and comparing secrets safely.
---

```duckstruct nocheck
use crypto::{ sha256, sha512, hmac_sha256, hmac_sha512, equal, pbkdf2_sha256, scrypt, Scrypt,
  hash_password, verify_password, CryptoError, sign_token, verify_token, TokenError }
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
| `hash_password(password)` | a `Task<string>`: the password hashed for storing |
| `sign_token(payload, secret, purpose = "")` | a `string`: `payload` and the time, signed (see [Signed tokens](#signed-tokens)) |
| `verify_token(token, secret, max_age = -1, purpose = "")` | a `Result<string, TokenError>`: the payload of a token that's unchanged and young enough |
| `verify_password(password, stored)` | a `Task<Result<boolean, CryptoError>>`: whether `password` is the one `stored` was made from |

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

## Signed tokens

A signed token carries some text (a user's id, an email address to confirm) to someone and
back, and shows it wasn't changed on the way: `sign_token` adds the time and an HMAC under
a secret only the program has, and `verify_token` gives the text back only if the HMAC is
right. It's what a [signed cookie](../http/#a-login-in-a-signed-cookie) keeps a login in, and
what a password reset link carries.

```duckstruct
use crypto::{ sign_token, verify_token }

let secret = "0123456789abcdef0123456789abcdef".to_bytes()   // for a real one, see below
let token = sign_token("user 7", secret, purpose = "reset")
print(token.split(".")[0])   // dXNlciA3

match verify_token(token, secret, max_age = 3600, purpose = "reset") {
  Result::Ok { value } => print(value),                           // user 7
  Result::Err { error } => print(error.message()),
}
match verify_token(token.replace("dXNlciA3", "dXNlciA4"), secret, purpose = "reset") {
  Result::Ok { value } => print(value),
  Result::Err { error } => print(error.message()),   // the token's signature doesn't match
}
```

- A token is `<payload>.<seconds>.<mac>`: the payload's UTF-8 in base64url, the Unix time it
  was signed at, and the HMAC-SHA256, so it can go in a URL or a cookie as it is.
  **Anyone can read the payload**: signing stops it being changed, not read.
- `max_age` is how many seconds old a token may be; below 0, the default, any age. It's
  checked when verifying, so it can change without making new tokens.
- `purpose` keeps tokens for different things apart: one signed for `"reset"` isn't taken
  as a `"session"`, even under the same secret. Give each use its own.
- `verify_token` gives `Err` with a `TokenError` (`reason`, and `expired`, true when the
  token was only too old) for a token that was changed, signed with another secret or
  purpose, isn't a token, or is too old.
- The secret is 16 bytes or more, or the program stops: a short one can be guessed. Make
  one with `random::bytes(32)` and keep it out of the source, in an environment variable,
  say, as hex or base64. Changing it makes every token made with the old one fail.

## Passwords

Don't store a password's `sha256`: digests are fast on purpose, so a stolen table of them
can be tried against billions of guesses a second. A password hash is slow on purpose, and
salted, so each guess costs as much as logging in, for each account.

`hash_password` gives the string to store, and `verify_password` checks a password against
it:

```duckstruct
use crypto::{ hash_password, verify_password }

f main() = {
  let stored = hash_password("hunter2").await
  print(stored.starts_with("\$scrypt\$ln=15,r=8,p=1\$"))   // true
  match verify_password("hunter2", stored).await {
    Result::Ok { value } => print(value),             // true
    Result::Err { error } => print(error.message()),
  }
  match verify_password("hunter3", stored).await {
    Result::Ok { value } => print(value),             // false
    Result::Err { error } => print(error.message()),
  }
}
main().await
```

`hash_password` writes a [PHC string](https://github.com/P-H-C/phc-string-format/blob/master/phc-sf-spec.md),
the format passlib and most password libraries use: scrypt with the `Scrypt` defaults (below),
a salt of 16 random bytes and a 32-byte hash, both in base64 without padding:

```text
$scrypt$ln=15,r=8,p=1$<salt>$<hash>
```

Hashing the same password twice gives two strings, as each has a new salt; store the whole
string, which holds what checking it needs. The settings are in it too, so a stronger default
later doesn't stop older strings being checked.

`verify_password` gives `Ok(true)` or `Ok(false)`, and reads strings other programs made as
well, so the users of an app you're moving from can log in:

| Written by | Looks like |
| --- | --- |
| `hash_password`, passlib's `scrypt` | `$scrypt$ln=15,r=8,p=1$<salt>$<hash>` |
| passlib's `pbkdf2_sha256` | `$pbkdf2-sha256$29000$<salt>$<hash>` (base64 with `.` for `+`) |
| PHC's PBKDF2 | `$pbkdf2-sha256$i=600000,l=32$<salt>$<hash>` |
| werkzeug (Flask) | `scrypt:32768:8:1$<salt>$<hex>`, `pbkdf2:sha256:600000$<salt>$<hex>` |

It gives `Err` with a `CryptoError` (whose `message()` says why) for a string it can't read:
another format, another hash such as `pbkdf2:sha1`, or text that isn't base64 or hex where
it should be. And for one asking for more than is safe to run, as a stored string could
otherwise ask for gigabytes or hours: scrypt with more than 256 MiB or a `p` above 16, PBKDF2
with more than 10 million iterations, a salt over 1024 bytes, or a hash under 16 or over 4096.
The hashes are compared with `equal`.

### scrypt and PBKDF2

`scrypt` and `pbkdf2_sha256` are what those two use, for when another format is wanted.
`scrypt` is the one to choose; `pbkdf2_sha256` is for reading hashes other programs made
with it.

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

All four give tasks, as they take a while. In a native program the work is done on a thread
of its own, so the program goes on meanwhile: a server answers others while one person logs
in, and `time::within` can give up on one. Two at once take turns on that thread. In a page
the hash is worked out when it's asked for, and the task given is already done.
