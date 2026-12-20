---
title: Logging in with a signed cookie
description: Keeping who's logged in in a cookie, signed so that a browser can't change it, with http and crypto.
---

A browser keeps a cookie a response sets, and sends it back with each request to the site. So
a cookie can say who's logged in. But a cookie comes back as the browser has it, and anyone
can change what their browser has: a cookie that says `user=daisy` can be made to say
`user=admin`.

This guide keeps the user in a token that the [`crypto`](../../docs/reference/crypto/#signed-tokens)
module's `sign_token` signs, which `verify_token` takes back only unchanged and only from the
same secret. It uses the [`http`](../../docs/reference/http/) module's
[`Cookie`](../../docs/reference/http/#cookie) to set it, and
[`Request.cookie`](../../docs/reference/http/#requestcookie) to read it.

A server is a native program: build it with LLVM (see [Targets](../../docs/cli/#targets)).

## 1) The secret

Tokens are signed with a secret: a long random string, kept out of the source. Here it's
read from the environment, and the program stops if it isn't set:

```duckstruct nocheck
use os::{ env, eprint, exit }

let secret = match env("SESSION_SECRET") {
  Option::Some { value } => value.to_bytes(),
  Option::None => { eprint("SESSION_SECRET isn't set"); exit(1); b"" },
}
```

## 2) Who's asking

`user` reads the `session` cookie, and returns who it was signed for, if it was signed with
this secret, for this purpose, in the last week:

```duckstruct nocheck
use crypto::{ verify_token }

let week = 604800

f user(req: Request): Option<string> = match req.cookie("session") {
  Option::Some { value } => match verify_token(value, secret, max_age = week, purpose = "session") {
    Result::Ok { value } => Option::Some { value },
    Result::Err { error } => Option::None,
  },
  Option::None => Option::None,
}
```

## 3) Logging in and out

Logging in sets the cookie to a token for the user, which lasts as long as `verify_token`
takes it. Logging out tells the browser to drop it, with
[`clear_cookie`](../../docs/reference/http/#responseclear_cookie). Every other page reads
`user`:

```duckstruct nocheck
use http::{ Server, text, redirect, Request, Cookie }
use crypto::{ sign_token, verify_token }
use os::{ env, eprint, exit }

let secret = match env("SESSION_SECRET") {   // a long random string, kept out of the source
  Option::Some { value } => value.to_bytes(),
  Option::None => { eprint("SESSION_SECRET isn't set"); exit(1); b"" },
}
let week = 604800

f user(req: Request): Option<string> = match req.cookie("session") {
  Option::Some { value } => match verify_token(value, secret, max_age = week, purpose = "session") {
    Result::Ok { value } => Option::Some { value },
    Result::Err { error } => Option::None,
  },
  Option::None => Option::None,
}

let server = Server {}
  .post("/login", f(req: Request) = {
    // ... check the password with `crypto::verify_password` ...
    redirect(303, "/").with_cookie(Cookie {
      name: "session", value: sign_token("daisy", secret, purpose = "session"), max_age: week,
    })
  })
  .post("/logout", f(req: Request) = redirect(303, "/").clear_cookie("session"))
  .get("/", f(req: Request) = match user(req) {
    Option::Some { value } => text(200, "hello, " + value),
    Option::None => redirect(303, "/login"),
  })
```

The cookie is `http_only` and `same_site: "Lax"` unless you say otherwise: scripts in the page
can't read it, and another site's forms can't post as your logged-in user. Turn `secure` on
for a site served over HTTPS (see [`Cookie`](../../docs/reference/http/#cookie)).

## What it does and doesn't hide

The payload is signed, not hidden: anyone with the cookie can read it. Put an id in it, not
a secret. To log everyone out at once, change the secret.

## Next steps

- Checking a password against one stored is in [`crypto`](../../docs/reference/crypto/#passwords).
- Every option a cookie has is in the [`http` reference](../../docs/reference/http/#cookie).
- [Middleware in an HTTP server](../http-middleware/) turns away requests that aren't signed
  in before they reach a route.
