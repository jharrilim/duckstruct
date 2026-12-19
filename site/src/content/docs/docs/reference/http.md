---
title: http
description: HTTP/1.1 servers, with routes, path parameters, middleware, and responses as values; and a client.
---

```duckstruct nocheck
use http::{ Server, Timeouts, serve, serve_on, text, html, json, send, redirect, Request, Response, Pair }
use http::{ Part, FormError, Client, Cookie }
```

`http` is a builtin module: `use http::...` means this one, not an `http.ds` of your own.
It's written in Duckstruct over [`net`](../net/), and like it needs a native build:
see [Targets](../../cli/#targets).

A `Server` is built from routes, each a method, a path and a handler. A handler is an
ordinary function: it gets a `Request` and gives back a `Response`. A
[`Client`](#client) sends requests, and gets the same `Response` back.

```duckstruct
use http::{ Server, Client, text, Request }
use net::{ listen }

let server = Server {}
  .get("/", f(req: Request) = text(200, "hello"))
  .get("/hello/:name", f(req: Request) = text(200, "hello, " + req.param("name")))

let listener = listen("127.0.0.1:0").await?
let serving = server.listen_on(listener)

let client = Client { base: "http://" + listener.address() }
let res = client.get("/hello/duck").await?
print(res.status)    // 200
print(res.text()?)   // hello, duck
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
| `s.after(m)` | `s` with `m` run on every response [on its way out](#middleware-after-the-handler), before the ones added before it |
| `s.handler()` | the server as one handler, giving a `Task<Result<Response, Error>>`: to test it without a socket, or to pass to `serve` |
| `s.timeouts(limits)` | `s` with [limits](#timeouts) on how long it waits for a client |
| `Server { max_body: n }` | a server that takes request bodies of up to `n` bytes (1 MiB if it isn't given), answering a larger one with `413`; `0` is no limit |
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

A middleware doesn't see the response. For that, add middleware after the handler.

## Middleware after the handler

`s.after(m)` runs `m` on every response on its way out: to add headers to every answer, log
each request, or change the server's own pages. It's a function of the `Request` and the
`Response`, and gives the response to send, changed or not. Like a handler, it can wait and
can fail.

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

- **Every answer goes through it:** a route's, the router's 404 and 405, a middleware's own
  (such as one answering a CORS preflight `OPTIONS`), and the 500 for an `Err`, whose message
  is on stderr before the middleware after sees the 500.
- **The last added runs first,** as if each wrapped the ones added after it. Here `headers`
  runs, then `logged`, which sees the final response. Add a logger first.
- **An `Err` from one is a 500** too, and the ones added before it still get it.
- **It gets the request as it arrived,** not as middleware before the handler changed it.
- **The server's own answers to a broken or slow request don't go through it:** a 400, 408 or
  431 for a request it couldn't read, and the 503 when `handler` [time](#timeouts) runs out.
  It counts toward that time.

With middleware after, `s.handler()` is always `Ok`: an `Err` has already become a 500.

`req.received` is when the server started reading the request, as
[`time::monotonic()`](../time/) gives, so an access log can say how long each took. It's `0`
in a `Request` made by hand.

```duckstruct nocheck
f logged(req: Request, res: Response): Response = {
  let ms = monotonic() - req.received
  print(req.method + " " + req.path + " " + res.status + " " + ms + " ms")
  res
}
```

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
  received: f64 = 0.0,  // when the server started reading it, as `time::monotonic()` gives
}
pub struct Pair { name: string, value: string }   // the url module's
```

| Method | Gives |
|---|---|
| `req.header(name)` | the header's value, an `Option<string>` (the first, if it's repeated); names are matched without regard to case |
| `req.header_values(name)` | the value of every header of that name, a `[string]` in the order sent |
| `req.query_value(name)` | a query parameter's value, an `Option<string>` (the first, if it's repeated) |
| `req.param(name)` | a route parameter, a `string`; `""` if the route has none of that name |
| `req.text()` | the body as text, a `Result<string, TextError>`: `Err` if it isn't UTF-8 |
| `req.form()` | the body as an HTML form sends it, a `Result<[Pair], FormError>` (see [Forms](#forms)) |
| `req.multipart()` | the parts of a `multipart/form-data` body, a `Result<[Part], FormError>` (see [Forms](#forms)) |
| `req.cookie(name)` | the value of the cookie of that name the browser sent, an `Option<string>` (see [Cookies](#cookies)) |
| `req.cookies()` | every cookie it sent, a `[Pair]` in order |

### Forms

An HTML form sends its fields in the body. Without a file, they're
`application/x-www-form-urlencoded`: `req.form()` gives their names and values, decoded, in
order, as [`url::parse_query`](../url/) reads a query (`+` is a space). A name sent without
`=` has the value `""`.

A form with a file (`enctype="multipart/form-data"`) sends each field as a part, and
`req.multipart()` gives them in order:

```duckstruct nocheck
pub struct Part {
  name: string,                // the field's name
  filename: Option<string>,    // the file's name, if it's a file; `Some("")` when none was chosen
  content_type: string,        // the part's media type: `text/plain` if it says none
  headers: [Pair],             // the part's own headers, as sent
  body: bytes,                 // as sent: a file's bytes, or a field's value
}
```

`p.text()` gives a part's body as text, a `Result<string, TextError>`.

Each gives a `FormError` if the body isn't what it reads: its `content-type` is another
(or there's none), a form isn't UTF-8, or a multipart body doesn't parse (no `boundary`, no
closing `--boundary--`, or a part without a `form-data` disposition and a `name`). Its
`message()` says which.

```duckstruct
use http::{ Server, Client, text, Request, Response }
use net::{ listen }

let upload = f (req: Request): Response = match req.multipart() {
  Result::Ok { value } => {
    let files = value.length()
    text(200, "got ${files} parts, the first named ${value[0].name}")
  },
  Result::Err { error } => text(400, error.message()),
}
let login = f (req: Request): Response = match req.form() {
  Result::Ok { value } => text(200, "fields: " + (for p in value { p.name }).join(", ")),
  Result::Err { error } => text(400, error.message()),
}

let listener = listen("127.0.0.1:0").await?
let serving = Server { max_body: 10485760 }
  .post("/upload", upload)
  .post("/login", login)
  .listen_on(listener)

let client = Client { base: "http://" + listener.address() }
let body = "--b\r\ncontent-disposition: form-data; name=\"photo\"; filename=\"duck.png\"\r\n\r\nPNG...\r\n--b--"
let sent = client.request("POST", "/upload", body.to_bytes(), "multipart/form-data; boundary=b").await?
print(sent.text()?)   // got 1 parts, the first named photo
let form = "user=ada&pass=quack+quack"
print(client.request("POST", "/login", form.to_bytes(), "application/x-www-form-urlencoded").await?.text()?)
// fields: user, pass
print(client.request("POST", "/login", form.to_bytes(), "text/plain").await?.status)   // 400
listener.close()
```

A form's whole body is read before the handler runs, so `max_body` must allow for the files
it takes.

## Responses

```duckstruct nocheck
pub struct Response { status: number, headers: [Pair], body: bytes, streams: [Streamed] = [] }
```

(`streams` is for a [body sent over time](#streaming-a-response): leave it out.)

| Function or method | Gives |
|---|---|
| `text(status, body: string)` | a response with `content-type: text/plain; charset=utf-8` |
| `html(status, body: string)` | `text/html; charset=utf-8` |
| `json(status, value: Json)` | `application/json`, written with [`json::stringify`](../json/#writing) |
| `send(status, body: bytes, content_type: string)` | any bytes, with that content type |
| `redirect(status, location: string)` | an empty body, with a `location` header |
| `res.with_header(name, value)` | `res` with one more header, even if it already has that name |
| `res.set_header(name, value)` | `res` with this header in place of any of that name |
| `res.header(name)` | the header's value, an `Option<string>` (the first, if it's repeated); names are matched without regard to case |
| `res.header_values(name)` | the value of every header of that name, a `[string]` in order |
| `res.text()` | the body as text, a `Result<string, TextError>`: `Err` if it isn't UTF-8 |

The server adds `content-length`, and `connection: close` when the connection is closing. It
leaves out any `content-length`, `transfer-encoding` or `connection` a response already has,
so a handler can give a [`Client`](#client)'s response as its own. Only an answer to `HEAD` with no body
keeps its `content-length`.

```duckstruct
use http::{ json, redirect, Request, Response }

// A type of your own, written as JSON with its `to_json`.
struct Note { id: string, title: string }

let res = json(200, Note::to_json(Note { id: "1", title: "eggs" }))
print(res.body.to_text_lossy())   // {"id":"1","title":"eggs"}
let moved = redirect(301, "/notes").with_header("cache-control", "no-store")
print(moved.headers.length())     // 2
```

A plain object needs no type of its own: [`json::to_json`](../json/#writing-any-value)
writes any value, so `json(200, to_json({ ok: true, count: 3 }))` sends `{"count":3,"ok":true}`.

A header's name can be sent more than once, as `set-cookie` is for each cookie ([Cookies](#cookies)
has `with_cookie` for those). Add those with `with_header`, and use `set_header` for one there should be only one of, such as a
`content-type` other than the one `text` gives:

```duckstruct
use http::{ text, Response }

let res = text(200, "body { color: teal }")
  .set_header("content-type", "text/css")
  .with_header("set-cookie", "theme=dark")
  .with_header("set-cookie", "lang=en")

print(res.header_values("content-type").join(", "))   // text/css
print(res.header_values("Set-Cookie").join(", "))     // theme=dark, lang=en
print(res.header_values("location").length())         // 0
```

A response with a line break in a header's value, or a name that can't be a header's, isn't
sent: the client gets `500 Internal Server Error`, and stderr says which header it was.
Otherwise text from a request, such as where to redirect to, could add headers of its own.

## Cookies

A browser keeps a cookie a response sets, and sends it back with each request to the site.
`req.cookie(name)` reads one; `res.with_cookie(c)` sets one, and `res.clear_cookie(name)`
tells the browser to drop it:

```duckstruct nocheck
pub struct Cookie {
  name: string,
  value: string,
  path: string = "/",        // sent with requests under this path ("" for the browser's default)
  domain: string = "",       // and to this domain's subdomains; "" for this host only
  max_age: number = -1,      // seconds to keep it; below 0, until the browser closes
  http_only: boolean = true, // hidden from scripts in the page
  secure: boolean = false,   // sent only over HTTPS
  same_site: string = "Lax", // "Lax", "Strict" or "None"
}
```

```duckstruct
use http::{ text, Request, Pair, Cookie }

let res = text(200, "saved")
  .with_cookie(Cookie { name: "theme", value: "dark", max_age: 31536000 })
  .clear_cookie("old")
for v in res.header_values("set-cookie") print(v)
// theme=dark; Path=/; Max-Age=31536000; HttpOnly; SameSite=Lax
// old=; Path=/; Max-Age=0; HttpOnly; SameSite=Lax

let req = Request {
  method: "GET", target: "/", path: "/", query: [], body: b"", params: [], remote: "",
  headers: [Pair { name: "cookie", value: "theme=dark; lang=en" }],
}
print(req.cookie("lang"))            // Option::Some { value: "en" }
print(req.cookies().length())        // 2
```

- A value can be any text: it's percent-encoded in the header and decoded when read, so a
  `;`, a space or a line break in it can't end it or start another header. Quotes around a
  value sent are taken off.
- `same_site` decides whether the browser sends the cookie with requests another site
  starts: with `"Lax"` only when following a link here, with `"Strict"` never, with
  `"None"` always, which browsers allow only with `secure`. `"Lax"` keeps another site's
  forms from posting as your logged-in user.
- `clear_cookie(name, path = "/", domain = "")` has to be given the path and domain the
  cookie was set with.
- A name that isn't an HTTP token (letters, digits and ``!#$%&'*+-.^_`|~``), a `;` or a control
  character in a path or domain, a `same_site` other than those three, or `"None"` without
  `secure`, stops the program with a message: they're written in the code, not sent.
- Turn `secure` on for a site served over HTTPS. It's off by default so that a server on
  `http://localhost` works.

### A login in a signed cookie

A cookie comes back as the browser has it, and anyone can change what their browser has.
To know who's logged in, keep the user in a token [`crypto`](../crypto/#signed-tokens)'s
`sign_token` signs, which `verify_token` takes back only unchanged and only from the same
secret:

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

The payload is signed, not hidden: anyone with the cookie can read it. Put an id in it, not
a secret. To log everyone out at once, change the secret.

## Streaming a response

A response's body can be sent a piece at a time, each piece going to the client as soon as
it's sent: a long job's progress, a model's answer as it's generated, or a feed of events
that stays open.

`stream(status, content_type, write)` gives a response whose body `write` sends. It's given a
`Sender`, whose `send(text)` sends a piece at once. `events(write)` is a stream of
[server-sent events](https://html.spec.whatwg.org/multipage/server-sent-events.html), which a
browser's `EventSource` reads, sent with `event`:

```duckstruct
use http::{ Server, Sender, Event, Request, stream, events }
use net::{ listen }
use time::{ sleep }

let listener = listen("127.0.0.1:0").await?
let serving = Server {}
  .get("/progress", f(req: Request) = stream(200, "text/plain", f(out: Sender) =
    for step in 1..4 |0| |sent| {
      out.send("step ${step} of 3\n").await?
      sleep(100).await
      sent + 1
    }))
  .get("/ticks", f(req: Request) = events(f(out: Sender) =
    for n in 1..4 |0| |sent| {
      out.event(Event { data: "tick ${n}", event: "tick", id: "${n}" }).await?
      sleep(1000).await
      sent + 1
    }))
  .listen_on(listener)
listener.close()
```

| `Sender` method | What it does |
|---|---|
| `out.send(text)` | sends `text` at once: a `Task<Result<number, NetError>>`, how many bytes |
| `out.send_bytes(data)` | the same, for bytes |
| `out.event(e)` | sends a server-sent `Event` at once |

`Event { data, event: "", id: "", retry: 0 }` is written as the format says: a line break in
`data` is another `data:` line, and `event`, `id` and `retry` (in milliseconds) are sent only if
they're set. A comment, which a browser passes over, is `out.send(": ping\n\n")`: one now and
then keeps a connection that's otherwise quiet from being closed by something in between.

- **It's sent chunked** (`transfer-encoding: chunked`), with no `content-length`, and the
  connection is closed after it. `events` adds `cache-control: no-cache`, and its status is
  200.
- **`write` starts at once**, when `stream` is called, and what it sends waits to go until the
  status and headers have. So it can't change them. An `Err` it gives is written to stderr,
  and the body ends there. It has to give a value, as above: one that ends in `print(...)`
  doesn't.
- **When the client goes**, such as a browser leaving the page, `write` is cancelled, as
  [`time::within`](../time/#what-cancelling-does) cancels a task: it stops at its next `await`,
  what it opened with `with let` is closed, and the tasks it started stop too. So work done only
  for that client stops with it. A `send` after the client has gone fails.
- **The `handler` timeout** (see [Timeouts](#timeouts)) is for all of it, the handler and the
  body together, counted from when the request was read. A stream that should stay open
  for long needs a server whose `handler` is 0, as it is unless you set it. Once the time is
  up, `write` is cancelled and the connection closed, so the client sees a body that ends in
  the middle. The `response` timeout is for each piece, as for any response.
- **A `HEAD`** gets the status and headers, and `write` is cancelled.
- Middleware after the handler gets the response before any of the body is sent, and can add
  headers with `with_header` and `set_header`. If it gives another response in its place, or
  the response can't be sent (a 500 for a header with a line break), `write` is cancelled.
  A stream a handler makes and doesn't give back, as when a `?` after `stream` fails, isn't
  the server's to know of: its `write` waits once it has sent as much as can wait to go (64 KiB
  on Linux), so call `stream` last.

## The protocol

`http` speaks HTTP/1.1, the part a server behind a proxy or for local tools needs:

- A request's head (its first line and headers) can be up to 16 KiB: more is answered
  with `431`, as soon as that much has arrived. A line that doesn't parse is `400`. Both close the connection.
- A request's body is read whole, by its `Content-Length` or its chunks (`Transfer-Encoding: chunked`),
  up to the server's `max_body`, 1 MiB unless it says otherwise: `413` above that. A chunked
  body's trailer headers are read, and left out. Any other `Transfer-Encoding` is answered
  with `501`, and a request with both a `Transfer-Encoding` and a `Content-Length` with
  `400`, since something between the client and the server could read it the other way.
- `Expect: 100-continue` is answered with `100 Continue` before the body is read.
- A connection is kept for the next request unless either side says
  `Connection: close`, or the request is HTTP/1.0. Requests on one connection are
  answered in order.

Each connection is served in a task of its own, so a slow client holds only its own
connection. A connection that fails is closed, and the server goes on.

With more connections at once than the system gives a program file handles, the server says
so on stderr and leaves new ones waiting until others close.

## Timeouts

The server doesn't wait for a client for ever, nor for your own code if you say so. It has
four limits, in milliseconds:

| Limit | Default | How long the server waits | What happens then |
|---|---|---|---|
| `idle` | `60000` | for a connection's next request: its whole first line | the connection is closed |
| `request` | `30000` | for the rest of the request, in all: sending it slowly doesn't extend it | `408 Request Timeout`, and the connection is closed |
| `response` | `30000` | for the client to take more of the response: a long download is fine while it keeps moving | the connection is closed |
| `handler` | `0`: no limit | for your own answer: the middleware, the handler and the middleware after together, and a [streamed body](#streaming-a-response) | they're cancelled, and it's `503 Service Unavailable`, and the connection is closed (a streamed body is cut short) |

`s.timeouts(limits)` gives the server with limits of your own. A limit left out of
`Timeouts { ... }` keeps its default, and `0` is no limit.

```duckstruct
use http::{ Server, text, Request, Timeouts }

let server = Server {}
  .timeouts(Timeouts { idle: 5000 })
  .get("/", f(req: Request) = text(200, "quack"))
```

`serve` and `serve_on` use the defaults.

A handler that runs out of time is [cancelled](../time/#what-cancelling-does): it stops at
an `await`, what it opened with `with let` is closed, and the tasks it started stop too,
except those it let go. The request's method and path are written to stderr. There's no limit
unless you set one, because stopping a handler halfway can leave something half done:

```duckstruct
use http::{ Server, text, Request, Timeouts }
use time::{ sleep }

f slow(req: Request) = {
  sleep(60000).await
  text(200, "at last")
}

// After ten seconds: 503, and on stderr
// http: GET /slow: took longer than 10000 ms
let server = Server {}
  .timeouts(Timeouts { handler: 10000 })
  .get("/slow", slow)
```

A handler that never waits can't be stopped, as nothing else runs until it's done.
`s.handler()`, the server as a function, has no limits.

## Without routes

`serve(address, handler)` serves every request with one handler, for a program that
routes by itself; `serve_on(listener, handler)` does the same on a listener already made.
`s.listen(address)` is `serve(address, s.handler())`.

## `Client`

A `Client` sends requests to servers. `Client {}` is one with nothing set, and each field
can be given when it's built:

| Field | Default | What it is |
|---|---|---|
| `base` | `""` | what a URL starting with `/` is added to, such as `"http://127.0.0.1:8080"` |
| `headers` | `[]` | `Pair`s sent with every request |
| `timeout` | `30000` | how long a request may take, in milliseconds, from looking up the host to the end of the response (of the last request, when redirects are followed); `0` is no limit |
| `max_body` | `16777216` | the most bytes a response's body may have; `0` is no limit. A `download` writes its body to a file instead, so it isn't limited |
| `follow_redirects` | `0` | how many redirects one request follows (see [Redirects](#redirects)); `0` follows none |

| Method | What it does |
|---|---|
| `c.get(url)`, `c.delete(url)` | sends a request with no body |
| `c.get(url, body)`, `c.delete(url, body)` | sends a `Json` value too, for servers that read one |
| `c.post(url, body)`, `.put`, `.patch` | sends a `Json` value, with `content-type: application/json` |
| `c.request(method, url, body, content_type)` | sends any method and any bytes; `body` can be left out, and so can `content_type`, which sends none |
| `c.download(url, path)` | sends a `GET`, and writes the body to the file at `path` as it comes (see [Downloads](#downloads)) |
| `c.with_header(name, value)` | gives a new `Client` that sends one more header |
| `c.set_header(name, value)` | gives a new `Client` that sends this header in place of any of that name |

All but the last two give a `Task<Result<Response, HttpError>>`.

```duckstruct
use http::{ Server, Client, json, Request, Response }
use net::{ listen }

struct Duck { name: string, quacks: number }

// Answers with the JSON it was sent.
let listener = listen("127.0.0.1:0").await?
let serving = Server {}
  .post("/ducks", f(req: Request) = Response { status: 201, headers: [], body: req.body })
  .listen_on(listener)

let client = Client { base: "http://" + listener.address(), timeout: 5000 }
  .with_header("authorization", "duck")
let res = client.post("/ducks", Duck::to_json(Duck { name: "Dot", quacks: 3 })).await?

print(res.status)                         // 201
print(Duck::decode(res.text()?)?.name)    // Dot
listener.close()
```

**Any response is an `Ok`**, whatever its status: a 404 is an answer, so check
`res.status`. A redirect isn't followed unless the client's `follow_redirects` says so: it's a
response with a `location` header.

**URLs** start with `https://` or `http://`, or with `/` when the client has a `base`. A URL is sent as written, and a space or
a character outside ASCII in it is an error, so pass any text you put in one through
the [`url`](../url/) module's `url::encode`, or build the query with `url::encode_query`:

```duckstruct
use url

print("/search?q=" + url::encode("bread & butter"))   // /search?q=bread%20%26%20butter
print("/search?" + url::encode_query([Pair { name: "q", value: "bread & butter" }]))   // /search?q=bread+%26+butter
```

**Over `https://`,** the connection uses TLS 1.2 or 1.3, and the server must prove it's the
host in the URL with a certificate from an authority the system trusts. If it can't, the
request isn't sent, and the error says why, such as
`can't trust example.com: its certificate has expired`. This can't be turned off.

```duckstruct
use http::{ Client }

let github = Client { base: "https://api.github.com" }.with_header("user-agent", "ducks")
match github.get("/zen").await {
  Result::Ok { value } => print(value.status),
  Result::Err { error } => print(error.message()),
}
```

The trusted certificates are the system's own. A small container image may have none: install
its `ca-certificates` package. To trust others instead, such as your own test server's, set
the environment variable `SSL_CERT_FILE` to a file of them in PEM form. On macOS,
certificates you added to the keychain aren't used.

The first program you build that uses `Client` takes a few seconds longer, while `ds`
compiles the TLS library it carries ([Mbed TLS](https://github.com/Mbed-TLS/mbedtls)).

**Connections are used again.** Once a response is read, its connection is kept for the
program's next request to the same host and port, from any `Client`, which saves connecting
and, over `https://`, agreeing on keys. It's closed instead if the server asks for that, and
after 30 seconds without a request. Connections being kept don't keep a program running.

A server can close a kept connection just as a request is sent on it. The client then sends
the request again on a new one, but only if its method is safe to repeat (`GET`, `HEAD`,
`PUT`, `DELETE`, `OPTIONS`, `TRACE`). For a `POST` or `PATCH` you get the error, since the
server may already have acted on it.

Requests can run at the same time, each on a connection of its own:
`[client.get("/a"), client.get("/b")].await`.

The client sends `host` and `content-length` itself. A `host` or `content-type` header of your own
is sent instead of the client's, but ones that say how the message is sent
(`content-length`, `transfer-encoding`, `connection`) are left out.

**Bodies** are read whole, whether the server gives their length, sends them in chunks, or
closes the connection at the end. Over `https://`, a server that says neither and then
closes without ending TLS properly gives `BadResponse`, since part could be missing.

### Redirects

With `follow_redirects` above `0`, a 301, 302, 303, 307 or 308 response with a `location`
header is followed: the client sends the next request there, and gives the response it ends
at. One redirect more than `follow_redirects` allows is `HttpError::TooManyRedirects`. One
without a `location` is given as it is.

```duckstruct
use http::{ Server, Client, text, redirect, Request }
use net::{ listen }

let listener = listen("127.0.0.1:0").await?
let serving = Server {}
  .get("/old", f(req: Request) = redirect(301, "/new"))
  .get("/new", f(req: Request) = text(200, "here now"))
  .listen_on(listener)

let base = "http://" + listener.address()
print(Client { base }.get("/old").await?.status)                                    // 301
print(Client { base, follow_redirects: 5 }.get("/old").await?.text()?)              // here now
listener.close()
```

- **Where to:** a `location` can be a whole `http://` or `https://` URL, one without a
  scheme (`//host/path`), a path, a query (`?page=2`), or a path from where the last
  request's ended (`next`, `../up`), resolved as [`url::join`](../url/#joining) does. Any
  other scheme is `HttpError::InvalidUrl`.
- **What's sent:** a 303 is followed with a `GET` (a `HEAD` stays one), and so is a 301 or
  302 to a `POST`. Those leave out the body and its `content-` headers. A 307 or 308 is the
  same request again, body and all.
- **To another place**, a different scheme, host or port, the client leaves out the headers
  that say who's asking: `authorization`, `cookie`, `proxy-authorization` and `host`.
- **One `timeout`** covers all the requests together.

### Downloads

`c.download(url, path)` sends a `GET`, following redirects as the client does. If the response's
status is a 2xx, its body is written to the file at `path` as it comes. The body is never held
whole, so it can be as large as the disk allows, and `max_body` doesn't apply. The file is
written as `path` + `.part` and moved to `path` once all of it has come, so `path` never holds
part of a body. If the download fails part of the way, the `.part` file is removed.

The response is given without its body. A response with any other status is given as `get`
gives it, its body held, and no file is written:

```duckstruct
use http::{ Server, Client, send, text, Request }
use net::{ listen }
use file::{ read }

let listener = listen("127.0.0.1:0").await?
let serving = Server {}
  .get("/duck.txt", f(req: Request) = send(200, "quack".repeat(1000).to_bytes(), "text/plain"))
  .listen_on(listener)

let client = Client { base: "http://" + listener.address(), timeout: 0, follow_redirects: 5 }
let res = client.download("/duck.txt", "duck.txt").await?
print(res.status)                               // 200
print(read("duck.txt").await?.length())         // 5000
print(client.download("/goose.txt", "goose.txt").await?.status)   // 404
listener.close()
```

`timeout` covers the whole download, so give a large file a large one, or `0`. A file that
can't be written, such as one in a folder that isn't there, is `HttpError::File`.

### Reading a body as it comes

`c.open(method, url, body, content_type)` sends a request, as `request` does, and gives the
response as soon as its status and headers have come: a `ResponseStream`, whose body is read
as it arrives. Use it for a body that's sent over time, such as a model's answer, or one too
large to hold. `body` and `content_type` can be left out.

```duckstruct
use http::{ Server, Client, Sender, Event, Request, events }
use net::{ listen }

let listener = listen("127.0.0.1:0").await?
let serving = Server {}
  .get("/words", f(req: Request) = events(f(out: Sender) =
    for word in ["streamed", "a", "word", "at", "a", "time"] |0| |sent| {
      out.event(Event { data: word }).await?
      sent + 1
    }))
  .listen_on(listener)

let client = Client { base: "http://" + listener.address() }
let said = with let res = (client.open("GET", "/words").await?) {
  print(res.status)   // 200
  while true |""| |text| {
    match res.next_event().await? {
      Option::Some { value } => if text == "" { value.data } else { text + " " + value.data },
      Option::None => break text,
    }
  }
}
print(said)   // streamed a word at a time
listener.close()
```

| `ResponseStream` | Gives |
|---|---|
| `res.status`, `res.headers` | as a `Response`'s |
| `res.header(name)`, `res.header_values(name)` | as a `Response`'s |
| `res.read()` | what has arrived of the body, an `Option<bytes>`: `None` at its end |
| `res.read_line()` | the next line without its line break (`\n` or `\r\n`), an `Option<string>`: `None` at the end |
| `res.read_all()` | the rest of the body, as `bytes` |
| `res.next_event()` | the next server-sent `Event`, an `Option<Event>`: `None` at the end |
| `res.close()` | closes the connection |

Each read is a task of a `Result` with an `HttpError`. The reads take the body alone, however
it's sent: by its `content-length`, in chunks, which they put back together, or up to the end
of the connection. A body that ends before its length says, or chunks that don't parse, are
`HttpError::BadResponse`.

`next_event` reads the [server-sent events](https://html.spec.whatwg.org/multipage/server-sent-events.html#parsing-an-event-stream)
format: an event's `data` lines are joined with line breaks, comments are passed over, and an
event with no `data` isn't one. Its `event` and `id` are `""`, and its `retry` 0, when they
weren't sent.

- **`timeout` is for getting the status and headers.** The body's reads have no limit, so a
  long answer can take as long as it takes; to give up on one, put the reading in a
  [`time::within`](../time/#within).
- **`max_body` doesn't apply**, as none of the body is held but what you read.
- **Redirects aren't followed**: a redirect is given as it is.
- **The connection is the response's own.** Close it when you're done (`with let` does, as
  above); one left open stays open. It's never kept for another request.

## `HttpError`

```duckstruct nocheck
enum HttpError {
  Network { error: NetError },                   // couldn't connect or trust it, timed out
  InvalidUrl { url: string },
  InvalidRequest { problem: string },            // a line break in a header, say
  BadResponse { url: string, problem: string },  // what came back isn't HTTP/1.1
  TooLarge { url: string },                      // more than `max_body`
  TooManyRedirects { url: string },              // more than `follow_redirects`, the last from `url`
  File { error: FileError },                     // a download couldn't write its file
}
```

A program that uses `http` has `HttpError` without importing it, and
[`NetError`](../net/#neterror) and [`FileError`](../file/#fileerror) with it. Like it, `HttpError` implements
[`Error`](../prelude/#error). A request that took longer than `timeout` is a
`NetError::TimedOut`:

```duckstruct
use http::{ Client }
use net::{ listen }

// It takes connections, but never answers them.
let silent = listen("127.0.0.1:0").await?

let hasty = Client { timeout: 100 }
match hasty.get("http://" + silent.address()).await {
  Result::Ok { value } => print(value.status),
  Result::Err { error: HttpError::Network { error: NetError::TimedOut { address } } } => print("too slow"),
  Result::Err { error } => print(error.message()),
}   // too slow
silent.close()
```
