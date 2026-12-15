---
title: http
description: HTTP/1.1 servers, with routes, path parameters, middleware, and responses as values.
---

```duckstruct nocheck
use http::{ Server, Timeouts, serve, serve_on, text, html, json, send, redirect, Request, Response, Pair }
```

`http` is a builtin module: `use http::...` means this one, not an `http.ds` of your own.
It's written in Duckstruct over [`net`](../net/), and like it needs a native build:
see [Targets](../../cli/#targets).

A `Server` is built from routes, each a method, a path and a handler. A handler is an
ordinary function: it gets a `Request` and gives back a `Response`.

```duckstruct
use http::{ Server, text, Request }
use net::{ listen, connect }

let server = Server {}
  .get("/", f(req: Request) = text(200, "hello"))
  .get("/hello/:name", f(req: Request) = text(200, "hello, " + req.param("name")))

let listener = listen("127.0.0.1:0").await?
let serving = server.listen_on(listener)

// A client, by hand: one request on a connection of its own.
let conn = connect(listener.address()).await?
conn.write_text("GET /hello/duck HTTP/1.1\r\nConnection: close\r\n\r\n").await?
print(conn.read_to_end().await?.to_text_lossy())
// HTTP/1.1 200 OK
// content-type: text/plain; charset=utf-8
// content-length: 11
// connection: close
//
// hello, duck
conn.close()
listener.close()
```

A real program serves on a fixed address until it's stopped:

```duckstruct nocheck
server.listen("127.0.0.1:8080").await?
```

## Building a server

`Server {}` is a server with nothing set: each of its fields has a
[default](../../core-types/#default-values). Each method gives a new `Server`, so one is
built by chaining, and building one never changes another.

| Expression | Gives |
|---|---|
| `Server {}` | a server with no routes and no middleware: every request is a 404 |
| `s.get(path, handler)`, `.post`, `.put`, `.patch`, `.delete` | `s` with a route for that method |
| `s.route(method, path, handler)` | the same, for any method |
| `s.middleware(m)` | `s` with `m` run on every request, after the middleware added before it |
| `s.handler()` | the server as one handler, giving a `Task<Result<Response, Error>>`: to test it without a socket, or to pass to `serve` |
| `s.timeouts(limits)` | `s` with [limits](#timeouts) on how long it waits for a client |
| `s.listen(address)` | a `Task<Result<..., NetError>>` that serves requests until listening fails |
| `s.listen_on(listener)` | the same, on a [`Listener`](../net/#listener) already made: listen on port `0`, then read the port it got from `address()` |

## Handlers

A handler is a function of a `Request` that gives any of:

- `Response`
- `Task<Response>`, when it awaits something
- `Result<Response, E>`, when it uses `?`
- `Task<Result<Response, E>>`, both

`E` is whatever the handler's `?`s give, and it must implement
[`Error`](../prelude/#error), as `FileError`, `JsonError` and `NetError` do: the server
writes its message. A handler that fails with a plain string is an error where it's
added to the server.

So a handler can read a file, or fail, like any other function. An `Err` that comes out
of a handler is answered with `500 Internal Server Error`, and its message is written to
stderr with the request's method and path; the client gets no detail. `Err` is for what
the handler didn't plan for: one that means to answer 404 gives `text(404, ...)`.

```duckstruct
use http::{ Server, text, Request }
use file::{ read }

let server = Server {}.get("/notes/:name", f(req: Request) =
  text(200, read("notes/" + req.param("name") + ".txt").await?))

// `handler()` is the server as one function: call it with a request to test it.
let req = Request {
  method: "GET", target: "/notes/today", path: "/notes/today",
  query: [], headers: [], body: b"", params: [], remote: "test",
}
match server.handler()(req).await {
  Result::Ok { value } => print(value.status),
  Result::Err { error } => print("error: " + error.message()),   // error: file not found: notes/today.txt
}
```

## Routes

- A path is matched a segment at a time. `:name` matches any one segment, read with
  `req.param("name")`. A `*` as the last segment matches the rest of the path, none of it
  included, read with `req.param("*")`.
- Routes are tried in the order they were added: the first that matches answers.
- A path no route has is answered with `404 Not Found`. A path with routes, but none for
  the request's method, is `405 Method Not Allowed`, with an `Allow` header listing the
  methods it has.
- A `GET` route answers `HEAD` too: the same headers, without the body.
- Each segment is percent-decoded before it's matched, so `%2F` is a `/` inside a
  segment, not between two.

```duckstruct
use http::{ Server, text, Request }

let server = Server {}
  .get("/users/:id", f(req: Request) = text(200, "user " + req.param("id")))
  .get("/files/*", f(req: Request) = text(200, "file " + req.param("*")))
  .post("/users", f(req: Request) = text(201, "made"))

f status(method: string, path: string) {
  let req = Request { method, target: path, path, query: [], headers: [], body: b"", params: [], remote: "test" }
  match server.handler()(req).await {
    Result::Ok { value } => print(method + " " + path + ": " + value.status + " " + value.body.to_text_lossy()),
    Result::Err { error } => print(error.message()),
  }
}
status("GET", "/users/7").await        // GET /users/7: 200 user 7
status("GET", "/files/a/b.txt").await  // GET /files/a/b.txt: 200 file a/b.txt
status("DELETE", "/users").await       // DELETE /users: 405 Method Not Allowed
status("GET", "/nowhere").await        // GET /nowhere: 404 Not Found
```

## Middleware

A middleware runs on every request before the routes. It's a function of the `Request`
that gives either the request to pass on, changed or not, or a `Response`, which answers
the request: the middleware after it and the routes don't run. Like a handler, it can
wait and can fail, and an `Err` from it is a 500. Its error must implement `Error`, as a
handler's must.

The middleware runs in the order added, each given the request the one before passed on.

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

A middleware doesn't see the response: there is no middleware after the handler yet.

## `Request`

```duckstruct nocheck
pub struct Request {
  method: string,   // "GET", in capitals
  target: string,   // the path and query as sent, not decoded
  path: string,     // the path, decoded
  query: [Pair],    // the query's names and values, decoded, in order
  headers: [Pair],  // as sent, in order
  body: bytes,
  params: [Pair],   // the route's parameters, filled in by the router
  remote: string,   // the client's address
}
pub struct Pair { name: string, value: string }
```

| Method | Gives |
|---|---|
| `req.header(name)` | the header's value, an `Option<string>`; names are matched without regard to case |
| `req.query_value(name)` | a query parameter's value, an `Option<string>` (the first, if it's repeated) |
| `req.param(name)` | a route parameter, a `string`; `""` if the route has none of that name |
| `req.text()` | the body as text, a `Result<string, TextError>`: `Err` if it isn't UTF-8 |

## Responses

```duckstruct nocheck
pub struct Response { status: number, headers: [Pair], body: bytes }
```

| Function or method | Gives |
|---|---|
| `text(status, body: string)` | a response with `content-type: text/plain; charset=utf-8` |
| `html(status, body: string)` | `text/html; charset=utf-8` |
| `json(status, value: Json)` | `application/json`, written with [`json::stringify`](../json/#writing) |
| `send(status, body: bytes, content_type: string)` | any bytes, with that content type |
| `redirect(status, location: string)` | an empty body, with a `location` header |
| `res.with_header(name, value)` | `res` with the header added |

The server adds `content-length`, and `connection: close` when the connection is closing.

```duckstruct
use http::{ json, redirect, Request, Response }

// A type of your own, written as JSON with its `to_json`.
struct Note { id: string, title: string }

let res = json(200, Note::to_json(Note { id: "1", title: "eggs" }))
print(res.body.to_text_lossy())   // {"id":"1","title":"eggs"}
let moved = redirect(301, "/notes").with_header("cache-control", "no-store")
print(moved.headers.length())     // 2
```

## The protocol

`http` speaks HTTP/1.1, the part a server behind a proxy or for local tools needs:

- A request's head (its first line and headers) can be up to 16 KiB: more is answered
  with `431`, as soon as that much has arrived. A line that doesn't parse is `400`. Both close the connection.
- A body is read whole, with `Content-Length`, up to 1 MiB (`413` above that). A chunked
  body (`Transfer-Encoding: chunked`) is answered with `411` for now.
- `Expect: 100-continue` is answered with `100 Continue` before the body is read.
- A connection is kept for the next request unless either side says
  `Connection: close`, or the request is HTTP/1.0. Requests on one connection are
  answered in order.

Each connection is served in a task of its own, so a slow client holds only its own
connection. A connection that fails is closed, and the server goes on.

With more connections at once than the system gives a program file handles, the server says
so on stderr and leaves new ones waiting until others close.

## Timeouts

The server doesn't wait for a client for ever. It has three limits, in milliseconds:

| Limit | Default | How long the server waits | What happens then |
|---|---|---|---|
| `idle` | `60000` | for a connection's next request: its whole first line | the connection is closed |
| `request` | `30000` | for the rest of the request, in all: sending it slowly doesn't extend it | `408 Request Timeout`, and the connection is closed |
| `response` | `30000` | for the client to take more of the response: a long download is fine while it keeps moving | the connection is closed |

`s.timeouts(limits)` gives the server with limits of your own. A limit left out of
`Timeouts { ... }` keeps its default, and `0` is no limit.

```duckstruct
use http::{ Server, text, Request, Timeouts }

let server = Server {}
  .timeouts(Timeouts { idle: 5000 })
  .get("/", f(req: Request) = text(200, "quack"))
```

The time a handler takes isn't limited. `serve` and `serve_on` use the defaults.

## Without routes

`serve(address, handler)` serves every request with one handler, for a program that
routes by itself; `serve_on(listener, handler)` does the same on a listener already made.
`s.listen(address)` is `serve(address, s.handler())`.
