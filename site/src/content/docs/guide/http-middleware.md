---
title: Middleware in an HTTP server
description: Logging requests, keeping a part of a site for those who are signed in, and adding headers to every answer, with middleware before and after the handler.
---

A server's routes answer requests one at a time. Some work is for every request instead: say
who asked for what, turn away those who aren't signed in, add the same headers to every
answer. That's middleware. This guide adds some to a server from the
[`http`](../../docs/reference/http/) module, first before the handler, then after it, and
tries each without a socket, by calling the server as a function.

A server is a native program: build it with LLVM (see [Targets](../../docs/cli/#targets)).

## 1) Before the handler

A middleware added with [`middleware`](../../docs/reference/http/#servermiddleware) runs on
every request before the routes. It returns the request to pass on, changed or not, or a
`Response`, which answers the request itself: the routes don't run.

Here are two. `logged` says what was asked for and passes every request on. `signed_in`
answers `/admin` with a 401 unless the request says who's asking:

```duckstruct
use http::{ Server, text, Request, Pair }

// Passes every request on as it is.
f logged(req: Request) {
  print(req.method + " " + req.path)
  req
}

// Answers `/admin` itself unless the request says who's asking.
f signed_in(req: Request) =
  if !req.path.starts_with("/admin") { req }
  else match req.header("authorization") {
    Option::Some { value } => req,
    Option::None => text(401, "sign in"),
  }

let server = Server {}
  .middleware(logged)
  .middleware(signed_in)
  .get("/admin", f(req: Request) = text(200, "welcome"))

f status(headers: [Pair]) {
  let req = Request { method: "GET", target: "/admin", path: "/admin", query: [], headers, body: b"", params: [], remote: "test" }
  match server.handler()(req).await {
    Result::Ok { value } => print(value.status),
    Result::Err { error } => print(error.message()),
  }
}
status([]).await                                              // GET /admin, then 401
status([Pair { name: "Authorization", value: "duck" }]).await   // GET /admin, then 200
```

The middleware runs in the order it was added, each given the request the one before passed
on, so `logged` sees every request, even the ones `signed_in` turns away. Like a handler, a
middleware can wait and can fail: an `Err` from it is answered with a 500.

[`handler()`](../../docs/reference/http/#serverhandler) is the server as one function, so
`status` can try it with a request made by hand.

## 2) After the handler

A middleware before the handler doesn't see the response. One added with
[`after`](../../docs/reference/http/#serverafter) does: it's given the request and the
response, and returns the response to send, changed or not. Every answer goes through it,
the router's 404 too.

Here `headers` adds CORS and security headers to every answer, and `logged` writes an access
log line with each response's status:

```duckstruct
use http::{ Server, text, Request, Response }

// CORS and security headers on every answer.
f headers(req: Request, res: Response): Response =
  res.set_header("access-control-allow-origin", "*").set_header("x-content-type-options", "nosniff")

// An access log line.
f logged(req: Request, res: Response): Response = {
  print(req.method + " " + req.path + " " + res.status)
  res
}

let server = Server {}
  .get("/", f(req: Request) = text(200, "quack"))
  .after(logged)
  .after(headers)

f ask(path: string) {
  let req = Request { method: "GET", target: path, path, query: [], headers: [], body: b"", params: [], remote: "test" }
  match server.handler()(req).await {
    Result::Ok { value } => print(value.header("access-control-allow-origin")),
    Result::Err { error } => print(error.message()),
  }
}
ask("/").await         // GET / 200, then Option::Some { value: "*" }
ask("/nowhere").await  // GET /nowhere 404, then Option::Some { value: "*" }
```

The last added runs first, as if each wrapped the ones added after it. Here `headers` runs,
then `logged`, which sees the final response. So add a logger first.

## 3) How long each request took

A request's `received` is when the server started reading it, as
[`time::monotonic()`](../../docs/reference/time/#monotonic) returns, so the access log can
say how long each took:

```duckstruct nocheck
f logged(req: Request, res: Response): Response = {
  let ms = monotonic() - req.received
  print(req.method + " " + req.path + " " + res.status + " " + ms + " ms")
  res
}
```

It's `0` in a `Request` made by hand, as in the tests above.

## Next steps

- What each of `middleware` and `after` sees, and which answers don't go through them, is in
  the [`http` reference](../../docs/reference/http/#serverafter).
- [Building a JSON API](../json-api/) puts middleware in a whole service.
- [Logging in with a signed cookie](../http-login-cookie/) knows who's signed in from a
  cookie, rather than a header.
