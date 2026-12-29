---
title: crypto
description: SHA-1, SHA-256 and SHA-512 digests, of data at once or in parts, HMACs, password hashing, signed tokens, and comparing secrets safely.
tableOfContents:
  maxHeadingLevel: 4
---

SHA-1, SHA-256 and SHA-512 digests, of data at once or in parts, HMACs, password hashing, signed
tokens, and comparing secrets safely.

```duckstruct nocheck
use crypto::{ sha1, sha256, sha512, Hasher, hmac_sha256, hmac_sha512, equal, pbkdf2_sha256, scrypt, Scrypt,
  hash_password, verify_password, CryptoError, sign_token, verify_token, TokenError }
```

**Backends:** both. `crypto` is a builtin module: `use crypto::...` means this one, not a
`crypto.ds` of your own. Natively it calls [Mbed TLS](https://www.trustedfirmware.org/projects/mbed-tls/),
which is bundled and linked only into programs that use the module; in a page it's plain
JavaScript, so it works in any browser, secure page or not.

The functions take `bytes`: hash text as its UTF-8 bytes, with `to_bytes()`. A digest is
`bytes` too; [`to_hex()`](../bytes/) or [`base64`](../base64/)'s `encode` write it out. They
follow FIPS 180-4 and RFC 2104, and nothing about them is worked out while compiling.

```duckstruct
use crypto::{ sha256, sha512 }

print(sha256("duck".to_bytes()).to_hex())   // 2d2370db2447ff8cf4f3accd68c85aa119a9c893effd200a9b69176e9fc5eb98
print(sha512("duck".to_bytes()).length())   // 64
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`equal`](#equal) | Returns whether `a` and `b` hold the same bytes, in a time that gives away only their lengths. |
| [`hash_password`](#hash_password) | Hashes a password for storing. |
| [`hmac_sha256`](#hmac_sha256) | Returns the HMAC-SHA-256 of `data` under `key`: 32 bytes. |
| [`hmac_sha512`](#hmac_sha512) | Returns the HMAC-SHA-512 of `data` under `key`: 64 bytes. |
| [`pbkdf2_sha256`](#pbkdf2_sha256) | Returns `length` bytes from `password` and `salt` by PBKDF2-HMAC-SHA256, as RFC 8018 defines it. |
| [`scrypt`](#scrypt) | Returns `length` bytes from `password` and `salt` by scrypt, as hard as `cost` says. |
| [`sha1`](#sha1) | Returns the SHA-1 digest of `data`: 20 bytes. |
| [`sha256`](#sha256) | Returns the SHA-256 digest of `data`: 32 bytes. |
| [`sha512`](#sha512) | Returns the SHA-512 digest of `data`: 64 bytes. |
| [`sign_token`](#sign_token) | Signs `payload` and the time with `secret`, for `purpose`. |
| [`verify_password`](#verify_password) | Checks whether `password` is the one `stored` was made from. |
| [`verify_token`](#verify_token) | Returns the payload of a token that's unchanged and young enough. |

### Types

| Name | Description |
| --- | --- |
| [`CryptoError`](#cryptoerror) | Why `verify_password` couldn't check a password. |
| [`Hasher`](#hasher) | A hash of data given in parts. |
| [`Scrypt`](#scrypt-type) | How hard scrypt works. |
| [`TokenError`](#tokenerror) | Why `verify_token` turned a token down. |

## Functions

### `equal`

```duckstruct nocheck
f equal(a: bytes, b: bytes): boolean
```

Returns whether `a` and `b` hold the same bytes, in a time that gives away only their
lengths.

Every byte is looked at whatever they hold. Compare a MAC that was sent with this, not `==`:
see [Signing with an HMAC](#signing-with-an-hmac).

```duckstruct
use crypto::{ hmac_sha256, equal }

let key = "secret".to_bytes()
let mac = hmac_sha256(key, "user=7".to_bytes())
print(equal(mac, hmac_sha256(key, "user=7".to_bytes())))   // true
print(equal(mac, hmac_sha256(key, "user=8".to_bytes())))   // false
```

### `hash_password`

```duckstruct nocheck
f hash_password(password: string): Task<string>
```

Hashes a password for storing.

It returns a
[PHC string](https://github.com/P-H-C/phc-string-format/blob/master/phc-sf-spec.md), the
format passlib and most password libraries use: scrypt with the [`Scrypt`](#scrypt-type)
defaults, a salt of 16 random bytes and a 32-byte hash, both in base64 without padding:

```text
$scrypt$ln=15,r=8,p=1$<salt>$<hash>
```

Hashing the same password twice returns two strings, as each has a new salt; store the whole
string, which holds what checking it needs. The settings are in it too, so a stronger default
later doesn't stop older strings being checked. [`verify_password`](#verify_password) checks
a password against it. It's slow on purpose: see [Passwords](#passwords) and
[Slow hashes](#slow-hashes).

```duckstruct
use crypto::{ hash_password, verify_password }

f main() = {
  let stored = hash_password("hunter2").await
  print(stored.starts_with("\$scrypt\$ln=15,r=8,p=1\$"))   // true
  match verify_password("hunter2", stored).await {
    Result::Ok(value) => print(value),             // true
    Result::Err(error) => print(error.message()),
  }
  match verify_password("hunter3", stored).await {
    Result::Ok(value) => print(value),             // false
    Result::Err(error) => print(error.message()),
  }
}
main().await
```

### `hmac_sha256`

```duckstruct nocheck
f hmac_sha256(key: bytes, data: bytes): bytes
```

Returns the HMAC-SHA-256 of `data` under `key`: 32 bytes.

A key may be any length: one longer than the hash's block (64 bytes for SHA-256) is hashed
first, as RFC 2104 says. Use a random one, from [`random`](../random/)'s `bytes(32)`, kept
secret. See [Signing with an HMAC](#signing-with-an-hmac).

```duckstruct
use crypto::{ hmac_sha256 }

let mac = hmac_sha256("secret".to_bytes(), "user=7".to_bytes())
print(mac.to_hex())   // f1e5fc74182d5d7550bd0bf416add2187cfeb4e5071b221f3ebd018c5a67ea47
```

### `hmac_sha512`

```duckstruct nocheck
f hmac_sha512(key: bytes, data: bytes): bytes
```

Returns the HMAC-SHA-512 of `data` under `key`: 64 bytes.

As for [`hmac_sha256`](#hmac_sha256), a key may be any length: one longer than the hash's
block, 128 bytes for SHA-512, is hashed first.

### `pbkdf2_sha256`

```duckstruct nocheck
f pbkdf2_sha256(password: bytes, salt: bytes, iterations: i32, length: i32 = 32): Task<bytes>
```

Returns `length` bytes from `password` and `salt` by PBKDF2-HMAC-SHA256, as RFC 8018
defines it.

It runs `iterations` HMACs for each 32 bytes it returns: OWASP asks for 600,000. It's for
reading hashes other programs made with it; for new ones, [`scrypt`](#scrypt) is the one to
choose. It's slow on purpose: see [Slow hashes](#slow-hashes).

**Stops the program** when `iterations` is below 1, when `length` isn't from 1 to 4096, or
when it can't get the memory it needs.

```duckstruct
use crypto::{ pbkdf2_sha256 }

f main() = {
  let salt = "NaCl".to_bytes()   // for a real one, `random::bytes(16)`, stored with the hash
  print(pbkdf2_sha256("hunter2".to_bytes(), salt, 600000).await.to_hex())
  // 65d91d085125b03184c1e4ce4269e8fd19716171dc05a603e9065cc5b25012b4
}
main().await
```

### `scrypt`

```duckstruct nocheck
f scrypt(password: bytes, salt: bytes, cost: Scrypt = Scrypt {}, length: i32 = 32): Task<bytes>
```

Returns `length` bytes from `password` and `salt` by scrypt, as hard as `cost` says. It's
scrypt as RFC 7914 defines it.

It's what [`hash_password`](#hash_password) uses, for when another format is wanted. It's
slow on purpose, and it takes memory: see [`Scrypt`](#scrypt-type) and
[Slow hashes](#slow-hashes).

**Stops the program** when `cost`'s `log_n` isn't from 1 to 30, its `r` or `p` is below 1,
or `r` times `p` isn't below 2^30; when `length` isn't from 1 to 4096; or when it asks for
more memory than the system will give.

```duckstruct
use crypto::{ scrypt, Scrypt }

f main() = {
  let salt = "NaCl".to_bytes()   // for a real one, `random::bytes(16)`, stored with the hash
  print(scrypt("hunter2".to_bytes(), salt, Scrypt { log_n: 10 }).await.to_hex())
  // 35d94cfc36894115dcc30a781395ee201e9885f63459957d644bc608abfeb050
}
main().await
```

### `sha1`

```duckstruct nocheck
f sha1(data: bytes): bytes
```

Returns the SHA-1 digest of `data`: 20 bytes.

**It isn't for security.** Two inputs with the same SHA-1 can be made, and have been. It's here for
formats that name things by it, such as git's objects: for anything new, use
[`sha256`](#sha256). [`Hasher::sha1_checked`](#hashersha1_checked) can tell when an input was made
to have another's.

```duckstruct
use crypto::{ sha1 }

print(sha1(b"duck").to_hex())   // 5ece240085b9ad85b64896082e3761c54ef581de
```

### `sha256`

```duckstruct nocheck
f sha256(data: bytes): bytes
```

Returns the SHA-256 digest of `data`: 32 bytes. A string's is of its UTF-8,
`sha256(text.to_bytes())`.

For data in parts, use a [`Hasher`](#hasher). Don't store a password's `sha256`: see
[Passwords](#passwords).

### `sha512`

```duckstruct nocheck
f sha512(data: bytes): bytes
```

Returns the SHA-512 digest of `data`: 64 bytes.

### `sign_token`

```duckstruct nocheck
f sign_token(payload: string, secret: bytes, purpose: string = ""): string
```

Signs `payload` and the time with `secret`, for `purpose`. [`verify_token`](#verify_token)
takes the token back.

The token is `<payload>.<seconds>.<mac>`, URL- and cookie-safe. **Anyone can read the
payload**: only someone with the secret can make a token that `verify_token` takes. Give each
use its own `purpose` (a `"session"`, a `"reset"` link), so a token made for one can't be
used for another. See [Signed tokens](#signed-tokens).

**Stops the program** when `secret` is shorter than 16 bytes.

```duckstruct
use crypto::{ sign_token }

let secret = "0123456789abcdef0123456789abcdef".to_bytes()   // for a real one, see Signed tokens
let token = sign_token("user 7", secret, purpose = "reset")
print(token.split(".")[0])   // dXNlciA3
```

### `verify_password`

```duckstruct nocheck
f verify_password(password: string, stored: string): Task<Result<boolean, CryptoError>>
```

Checks whether `password` is the one `stored` was made from: `Ok(true)` or `Ok(false)`.

It reads what [`hash_password`](#hash_password) writes, and strings other programs made as
well, so the users of an app you're moving from can log in:

| Written by | Looks like |
| --- | --- |
| `hash_password`, passlib's `scrypt` | `$scrypt$ln=15,r=8,p=1$<salt>$<hash>` |
| passlib's `pbkdf2_sha256` | `$pbkdf2-sha256$29000$<salt>$<hash>` (base64 with `.` for `+`) |
| PHC's PBKDF2 | `$pbkdf2-sha256$i=600000,l=32$<salt>$<hash>` |
| werkzeug (Flask) | `scrypt:32768:8:1$<salt>$<hex>`, `pbkdf2:sha256:600000$<salt>$<hex>` |

The hashes are compared with [`equal`](#equal). It's as slow as the hash it checks against
was: see [Slow hashes](#slow-hashes).

**Errors:** a [`CryptoError`](#cryptoerror) for a string it can't read: another format,
another hash such as `pbkdf2:sha1`, or text that isn't base64 or hex where it should be. And
for one asking for more than is safe to run, as a stored string could otherwise ask for
gigabytes or hours: scrypt with more than 256 MiB or a `p` above 16, PBKDF2 with more than 10
million iterations, a salt over 1024 bytes, or a hash under 16 or over 4096.

See [`hash_password`](#hash_password) for an example.

### `verify_token`

```duckstruct nocheck
f verify_token(token: string, secret: bytes, max_age: number = -1, purpose: string = ""): Result<string, TokenError>
```

Returns the payload of a token that's unchanged and young enough. The token is one
[`sign_token`](#sign_token) made with `secret` and `purpose`.

`max_age` is how many seconds old a token may be; below 0, the default, any age. It's
checked when verifying, so it can change without making new tokens. See
[Signed tokens](#signed-tokens).

**Errors:** a [`TokenError`](#tokenerror) for a token that was changed, signed with another
secret or purpose, isn't a token, or is too old (with `expired` set).

**Stops the program** when `secret` is shorter than 16 bytes.

```duckstruct
use crypto::{ sign_token, verify_token }

let secret = "0123456789abcdef0123456789abcdef".to_bytes()   // for a real one, see Signed tokens
let token = sign_token("user 7", secret, purpose = "reset")

match verify_token(token, secret, max_age = 3600, purpose = "reset") {
  Result::Ok(value) => print(value),                           // user 7
  Result::Err(error) => print(error.message()),
}
match verify_token(token.replace("dXNlciA3", "dXNlciA4"), secret, purpose = "reset") {
  Result::Ok(value) => print(value),
  Result::Err(error) => print(error.message()),   // the token's signature doesn't match
}
```

## Types

### `CryptoError`

```duckstruct nocheck
pub struct CryptoError { reason: string }
```

Why `verify_password` couldn't check a password: the stored hash is in a form it can't read,
or asks for more work or memory than is safe to give it. It implements `Error`: its
`message()` is `reason`, which starts `the stored password hash`, and then says why:

- `isn't in a form crypto reads (PHC's scrypt or pbkdf2-sha256, or werkzeug's)`
- `` isn't `$scrypt$ln=...,r=...,p=...$<salt>$<hash>` ``,
  `` isn't `$pbkdf2-sha256$<iterations>$<salt>$<hash>` ``,
  `` isn't `<method>$<salt>$<hash>` ``, or
  `` isn't `scrypt:<N>:<r>:<p>` or `pbkdf2:sha256:<iterations>` ``
- `uses a hash crypto doesn't have, ` and its name
- `has a scrypt N that isn't a power of two`
- `has a parameter that isn't a whole number`
- `has a salt that can't be read`, `has a hash that can't be read`
- `has a salt longer than 1024 bytes`
- `has a hash of <n> bytes, not 16 to 4096`
- `has scrypt parameters below 1`
- `asks scrypt for more than 256 MiB`, `asks scrypt for a p above 16`
- `asks PBKDF2 for no iterations`, `asks PBKDF2 for more than 10 million iterations`

### `Hasher`

```duckstruct nocheck
pub opaque struct Hasher
```

A hash of data given in parts.

It's for more data than there's memory for, or to put something before some data without copying
it. Start one with [`Hasher::sha256`](#hashersha256) or another, [`add`](#hasheradd) each part, and
take its [`digest`](#hasherdigest), which is that of all the parts joined.

It's a value like any other: `add` returns another and leaves the one it's called on as it was. So
there's nothing to close, and two hashes can go on from the same start.

```duckstruct
use crypto::{ Hasher, sha256 }

let hash = Hasher::sha256().add(b"du").add(b"ck")
print(hash.digest() == sha256(b"duck"))               // true
print(hash.add(b"s").digest() == sha256(b"ducks"))    // true
print(hash.digest() == sha256(b"duck"))               // true
```

A file, a piece at a time:

```duckstruct
use crypto::{ Hasher }
use file::{ open }

f hashed(path: string): Task<Result<string, FileError>> = with let file = open(path).await? {
  let hash = while true |Hasher::sha256()| |hash| match file.read().await? {
    Option::Some(value) => hash.add(value),
    Option::None => break hash,
  }
  hash.digest().to_hex()
}
```

#### `Hasher.add`

```duckstruct nocheck
f add(self, data: bytes): Hasher
```

Returns the hash with `data` after what it has had.

#### `Hasher.digest`

```duckstruct nocheck
f digest(self): bytes
```

Returns the digest of all the hash has had.

#### `Hasher.is_attack`

```duckstruct nocheck
f is_attack(self): boolean
```

Returns whether what the hash has had was made to have the same SHA-1 as something else.

Only one that [`Hasher::sha1_checked`](#hashersha1_checked) started looks: for any other, it's
`false`.

#### `Hasher::sha1`

```duckstruct nocheck
f sha1(): Hasher
```

Returns a SHA-1 of nothing yet. It isn't for security: see [`sha1`](#sha1).

```duckstruct
use crypto::{ Hasher }

// The name git gives a file's contents.
let contents = b"hello\n"
let name = Hasher::sha1().add("blob ${contents.length()}\0".to_bytes()).add(contents).digest()
print(name.to_hex())   // ce013625030ba8dba906f756967f9e9ca394464a
```

#### `Hasher::sha1_checked`

```duckstruct nocheck
f sha1_checked(): Hasher
```

Returns a SHA-1 of nothing yet, which also looks for collision attacks in what it's given.

[`is_attack`](#hasheris_attack) then says whether it found one. The digest is the same as
`Hasher::sha1`'s either way, so what to do about an attack is up to the program: git refuses the
object.

It's Marc Stevens' and Dan Shumow's
[`sha1collisiondetection`](https://github.com/cr-marcstevens/sha1collisiondetection), as git uses, or
in a page the same in JavaScript. It knows inputs made by any of the known ways to
make a SHA-1 collision, by looking at one of the two alone. It takes about half as long again as
`Hasher::sha1`.

```duckstruct
use crypto::{ Hasher }

let hash = Hasher::sha1_checked().add(b"duck")
print(hash.is_attack())                                 // false
print(hash.digest() == Hasher::sha1().add(b"duck").digest())   // true
```

#### `Hasher::sha256`

```duckstruct nocheck
f sha256(): Hasher
```

Returns a SHA-256 of nothing yet.

#### `Hasher::sha512`

```duckstruct nocheck
f sha512(): Hasher
```

Returns a SHA-512 of nothing yet.

### `Scrypt` (type)

```duckstruct nocheck
pub struct Scrypt { log_n: i32 = 15, r: i32 = 8, p: i32 = 1 }
```

How hard scrypt works: N = 2^`log_n` blocks of 128 × `r` bytes, read and rewritten at random,
`p` times over.

The defaults, `log_n` 15, `r` 8 and `p` 1, take 32 MiB and about a tenth of a second; they're
what OWASP and werkzeug use. `log_n` is from 1 to 30, `r` and `p` 1 or more.

### `TokenError`

```duckstruct nocheck
pub struct TokenError {
  reason: string,
  expired: boolean = false,   // true when the token was only too old
}
```

Why `verify_token` turned a token down. It implements `Error`: its `message()` is `reason`,
one of:

- `"the token's signature doesn't match"`
- `"not a signed token"`
- `"the token is more than <max_age> seconds old"`, with `expired` set

## Notes

### Signing with an HMAC

An HMAC is a digest only someone with the key can make: send it with the data, and when the
data comes back, make it again and compare. Compare with [`equal`](#equal), not `==`: `==`
stops at the first byte that differs, so how long it takes tells someone guessing how much of
their guess was right. `equal` looks at every byte whatever they hold.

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

### Signed tokens

A signed token carries some text (a user's id, an email address to confirm) to someone and
back, and shows it wasn't changed on the way: [`sign_token`](#sign_token) adds the time and
an HMAC under a secret only the program has, and [`verify_token`](#verify_token) returns the
text only if the HMAC is right. It's what a
[signed cookie](../../../guide/http-login-cookie/) keeps a login in, and what a password
reset link carries.

- A token is `<payload>.<seconds>.<mac>`: the payload's UTF-8 in base64url, the Unix time it
  was signed at, and the HMAC-SHA256, so it can go in a URL or a cookie as it is.
  **Anyone can read the payload**: signing stops it being changed, not read.
- `purpose` keeps tokens for different things apart: one signed for `"reset"` isn't taken
  as a `"session"`, even under the same secret. Give each use its own.
- The secret is 16 bytes or more, or the program stops: a short one can be guessed. Make
  one with `random::bytes(32)` and keep it out of the source, in an environment variable,
  say, as hex or base64. Changing it makes every token made with the old one fail.

### Passwords

Don't store a password's `sha256`: digests are fast on purpose, so a stolen table of them
can be tried against billions of guesses a second. A password hash is slow on purpose, and
salted, so each guess costs as much as logging in, for each account.

[`hash_password`](#hash_password) returns the string to store, and
[`verify_password`](#verify_password) checks a password against it. [`scrypt`](#scrypt) and
[`pbkdf2_sha256`](#pbkdf2_sha256) are what those two use, for when another format is wanted.

### Slow hashes

[`hash_password`](#hash_password), [`verify_password`](#verify_password),
[`scrypt`](#scrypt) and [`pbkdf2_sha256`](#pbkdf2_sha256) return tasks, as they take a while.
In a native program the work is done on a thread of its own, so the program goes on
meanwhile: a server answers others while one person logs in, and `time::within` can give up
on one. Two at once take turns on that thread. In a page the hash is worked out when it's
asked for, and the task returned is already done.

## See also

- [`random`](../random/): `bytes`, for keys, salts and secrets.
- [Logging in with a signed cookie](../../../guide/http-login-cookie/): a login kept in a signed cookie, with `sign_token` and `verify_token`.
- [`base64`](../base64/): writing digests and keys as text.
