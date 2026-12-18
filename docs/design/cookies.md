# Cookies and signed tokens

Status: built. Users' docs: the http reference page's Cookies section and the crypto
page's Signed tokens section. Tests: `tests/programs/http_cookies.ds` and `crypto_tokens.ds`.

Asked for in [jharrilim/duckstruct#29](https://github.com/jharrilim/duckstruct/issues/29): what a
login needs, as Flask's signed `session` and Starlette's `SessionMiddleware` give. A cookie
carrying a signed payload (a user's id), `HttpOnly`, `Path=/`, `SameSite=Lax`, set on login
and cleared on logout. Builds on `crypto` ([crypto.md](crypto.md)) and `http`
([http.md](http.md)); no runtime work.

## The API

In `http`, on the request and the response:

```duckstruct nocheck
pub struct Cookie {
  name: string,
  value: string,
  path: string = "/",
  domain: string = "",
  // Seconds the browser keeps it; below 0, until the browser closes (no `Max-Age`).
  max_age: number = -1,
  http_only: boolean = true,
  secure: boolean = false,
  same_site: string = "Lax",
}

req.cookie(name)          // Option<string>: the first cookie of that name the request sent
req.cookies()             // [Pair]: every one, in order
res.with_cookie(c)        // the response with a `set-cookie` header for `c`
res.clear_cookie(name, path = "/", domain = "")   // one telling the browser to drop it
```

In `crypto`, on both backends:

```duckstruct nocheck
pub struct TokenError { reason: string, expired: boolean = false }

sign_token(payload: string, secret: bytes, purpose: string = ""): string
verify_token(token: string, secret: bytes, max_age: number = -1, purpose: string = ""): Result<string, TokenError>
```

A login, then:

```duckstruct nocheck
let token = sign_token(json::stringify(Json::Object { ... user id ... }), secret, purpose = "session")
res.with_cookie(Cookie { name: "session", value: token, max_age: 604800, secure: true })
...
match req.cookie("session") {
  Option::Some { value } => verify_token(value, secret, max_age = 604800, purpose = "session"), ...
}
```

## Decisions

- **Signing is in `crypto`, not `http`.** It's an HMAC, base64 and a time, and it's useful
  beyond cookies: a password reset link or an email confirmation is the same token in a URL.
  `crypto` runs in a page too; `http` is native only.
- **A token of our own, not itsdangerous's.** Reading Flask's session cookies would need
  SHA-1, zlib and itsdangerous's key derivation, to save a moved app's users one login. Their
  passwords carry over (`verify_password` reads werkzeug's hashes), which matters more.
- **The token is `<payload>.<seconds>.<mac>`**: the payload's UTF-8 in base64url without
  padding, the Unix time it was signed at in whole seconds, and the HMAC-SHA256, in base64url
  without padding, under `secret` of `<purpose's byte length>:<purpose>:<payload>.<seconds>`.
  All three parts are URL- and cookie-safe. The payload can be read by anyone holding the
  token: signing stops it being changed, not read.
- **`purpose` keeps tokens apart**: one made for a reset link isn't a session cookie, even
  under the same secret. The length goes first so no two purposes and bodies make the same
  text.
- **The time is in the token, and the age is checked when verifying** (itsdangerous's
  `TimestampSigner`), so how long a session lasts can change without making new tokens.
  `max_age` below 0 means no limit. The signature is checked first, then the age, then the
  payload's text; `expired` says which failure it was, for "your session ended, log in
  again".
- **A secret shorter than 16 bytes stops the program.** It's configuration, not input, and a
  short or empty one makes every token forgeable. `random::bytes(32)`, kept out of the
  source, makes one.
- **Cookie values are percent-encoded when written and decoded when read** (as Express does),
  so any string can be a value: one with `;`, a space or a newline can't break the header or
  add another. A signed token has nothing to encode. A value another program wrote with
  `%` in it is decoded too; one with a `%` not followed by two hex digits stays as it is.
- **A bad name, path, domain or `same_site` stops the program**: they're written in the code.
  A name is an HTTP token; a path and a domain have no `;` or control characters; `same_site`
  is `Strict`, `Lax` or `None`, and `None` needs `secure`, as browsers drop the cookie
  otherwise.
- **`http_only` is on by default**, as a session cookie should be: scripts in the page can't
  read it. `secure` is off, so a server on `http://localhost` works; turn it on behind HTTPS.
- **`Max-Age`, not `Expires`.** Every browser in use reads it, and it needs no date.
- **Not yet:** a session middleware that reads and writes one for every request; several
  secrets, to change one without logging everyone out; cookies in the client.

## Tests

- `crypto`: a token made then verified; one changed in each part, signed with another secret
  or purpose, or cut short; one too old; a fixed token made by Python, so the format stays
  the same. On both backends.
- `http`: cookies read from one `cookie` header and from two, with spaces, quotes and
  percent-encoding; `set-cookie` written with each attribute, and cleared.
