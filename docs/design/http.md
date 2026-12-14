# The `http` module: servers in the shape of Express

Status: planned. Builds on [net.md](net.md) (done) and `json` ([json.md](json.md)). Some
checker gaps come first (see "Before `http`").

## Goal

A program can serve HTTP/1.1 in a few lines, on both backends, with the same results:
routes for methods and paths, path parameters, middleware, and responses as values.
Modelled on Express (`app.get(path, handler)`, `app.listen(address)`), changed where
duckstruct's values make something simpler:

- **A handler returns its response.** Express's handler writes into `res`, and one that
  forgets to send leaves the request hanging. Here a handler gives back a `Response`, or a
  `Task<Response>` when it waits on something, so it can't forget, and testing it is
  calling it.
- **Middleware wraps handlers; there's no `next`.** Express passes `next` because the
  response is written, not returned. A duckstruct middleware is a function from handler to
  handler: it can run code before, decide not to call the handler, and look at or change
  the response after.
- **Building an app gives values.** `app.get(...)` gives a new `App`, so routes are added
  by chaining, and the same pieces can be put together twice.

The module is written in duckstruct over `net`, with no new runtime code in either
backend: this is also a test of the language.

## The model at a glance

```duckstruct nocheck
use http::{ app, Handler, Request, Response, text, json }
use json::{ Json, Field }

// Middleware: a function from a handler to a handler.
f logged(handle: Handler) = f (req: Request) = {
  let res = handle(req).await
  print("${req.method} ${req.path} ${res.status}")
  res
}

f signed_in(handle: Handler) = f (req: Request) = match req.header("authorization") {
  Option::Some { value } => handle(req).await,
  Option::None => text(401, "sign in"),
}

let server = app()
  .wrap(logged)
  .get("/", f (req) = text(200, "hello"))
  .get("/users/:id", f (req) = json(200, Json::Object { fields: [
    Field { key: "id", value: Json::String { value: req.param("id") } },
  ] }))
  .post("/admin/notes", signed_in(f (req) = text(201, req.body.to_text_lossy())))

server.listen("127.0.0.1:8080").await?
```

`/admin/notes` shows that middleware for one route needs no feature of its own: wrap that
route's handler.

## The API

### Building an app

| Function or method | Gives |
|---|---|
| `app()` | an `App` with no routes and no middleware |
| `a.get(path, handler)`, `.post`, `.put`, `.patch`, `.delete` | `a` with a route for that method |
| `a.route(method, path, handler)` | the same, for any method |
| `a.wrap(middleware)` | `a` with `middleware` around every route (`use` is a keyword, so not Express's name) |
| `a.handler()` | the `Handler` the app is: routing with the middleware around it, for tests |
| `a.listen(address)` | a `Task<Result<..., NetError>>` that serves until the listener fails |

A `Handler` is `f(Request): Response | Task<Response>`: a handler can wait or not, and the
same parameter takes both. (Checked on both backends: one parameter of this type runs a
plain closure and one that awaits a file read.)

A `Middleware` is `f(Handler): Handler`. The first `wrap` is the outermost: it sees the
request first and the response last, as Express's first `use` does.

### Routes

- A path is matched segment by segment. `:name` matches one segment and is read with
  `req.param("name")`. A last segment `*` matches the rest of the path, read with
  `req.param("*")`.
- Routes are tried in the order they were added; the first that matches answers.
- No route for the path: 404. A route for the path but not the method: 405, with an
  `Allow` header (Express gives 404 here; 405 is what HTTP asks for).
- A `GET` route answers `HEAD` too, with the headers and no body.
- Paths are matched after percent-decoding each segment; the query string isn't part of
  the match.

### Requests

```duckstruct nocheck
pub struct Request {
  method: string,          // "GET", as sent
  path: string,            // "/users/7", decoded, without the query
  query: [Pair],           // decoded pairs from after the `?`
  headers: [Pair],         // in the order sent; names as sent
  body: bytes,
  params: [Pair],          // filled in by the router
  remote: string,          // the client's address
}
pub struct Pair { name: string, value: string }
```

Methods: `req.header(name)` (case-insensitive, `Option<string>`), `req.query_value(name)`
(`Option<string>`), `req.param(name)` (`string`: the router only calls a handler when its
parameters are there), and `req.text()` (the body as text, `Result<string, HttpError>`).

There's no map type, so headers, query and parameters are arrays of pairs with lookups.
They're short enough that a search costs nothing that matters. A `Map` in the language
would replace them later without changing the lookup methods.

### Responses

```duckstruct nocheck
pub struct Response { status: number, headers: [Pair], body: bytes }
```

| Helper | Gives |
|---|---|
| `text(status, body: string)` | `text/plain; charset=utf-8` |
| `html(status, body: string)` | `text/html; charset=utf-8` |
| `json(status, value: Json)` | `application/json`, written with `json::stringify` |
| `send(status, body: bytes, content_type: string)` | any bytes |
| `redirect(status, location: string)` | an empty body with `Location` |
| `res.with_header(name, value)` | `res` with the header added |

The server adds `Content-Length` and, when the request asked to close, `Connection: close`.

## The protocol: what's read and written

HTTP/1.1, the part a server behind a proxy or for local tools needs:

- **The request head**: the request line, then header lines, read with `read_line`, up
  to a blank line. More than 16 KiB of head is 431; a line that doesn't parse is 400.
  Both close the connection.
- **The body**: with `Content-Length`, read with `read_exact`, up to 1 MiB (413 above
  that). With `Transfer-Encoding: chunked`, 411 for now. With neither, empty.
- **`Expect: 100-continue`**: answered with `100 Continue` before reading the body, as
  `curl` sends it for large bodies.
- **Keep-alive**: HTTP/1.1 keeps the connection for the next request unless either side
  says `Connection: close`; HTTP/1.0 closes after one. Requests on one connection are
  answered in order (pipelining comes free with reading in order).
- **The response**: the status line with the standard reason phrase, the headers, then
  the body, always with `Content-Length`, so no chunked writing is needed.

Each connection runs in its own task, so a slow client holds only its own connection. A
failure on one connection (it's reset, it sends nonsense) ends that connection and is
otherwise ignored: the server goes on.

### Errors

- A handler can't give `Result` in this design: `Handler` is `Response | Task<Response>`.
  For `?` inside a handler, `fallible(f)` turns a `f(Request): Task<Result<Response, E>>`
  into a `Handler` that gives 500 for an `Err`, printing its `message()` to stderr and
  sending no detail to the client. (To be checked in step 3: whether `E` can stay any type
  with `message()`.)
- `listen` gives `Err` only for the listener itself: `InUse`, `InvalidAddress`, ...
- A runtime error inside a handler (dividing a `bytes` out of range, ...) ends the
  program, as it would anywhere else; duckstruct has no way to catch one.

## Before `http`: checker gaps it runs into

Trying this design's shape against today's compiler (December 2026) turned up five gaps.
Each is its own branch, with its tests, before the module:

1. **A struct's function field can't be called.** `struct R { handle: f(string): string }`,
   then `r.handle("x")`: "`R` has no method `handle`". An object's function field works.
   Routes are structs holding handlers, so this is needed first.
2. **Using fields of a function-typed parameter's result narrows it.** In
   `f (s: string): Res = { let r = h(s); print(r.status); r }`, with `h: f(string): Res`,
   `r` becomes `{ status: _ }` and the closure "returns the wrong type". Without the
   `print`, or without the closure's annotation, it compiles. Middleware is exactly this.
3. **A fold whose accumulator is a function** gives a value that "is not a function",
   even through a named function annotated to return `f(number): number`. Applying the
   middleware list is this fold.
4. **`Option` of a struct, from `find`, loses its fields**: `routes.find(...)` then
   `value.handle(r)` is "`object` has no method `handle`". The router can fold instead, but
   users will write `find`.
5. **A standard library module can't `use` another.** `http` needs `net`'s functions and
   `Connection`, and `json`'s `Json` and `stringify`. The module loader has to load a
   module's own `use`s, and keep each module's names to itself.

A smaller one, not blocking: `f(string): Res` isn't accepted where `f(string): Task<Res>`
is expected. The union handler type above makes this not matter here.

## Tests

Like `net`'s, each test is one program that is both the server and its client: it
listens on port 0 and connects to itself with `net`, writing requests by hand, so the
tests check the bytes on the wire and need no HTTP client.

- `http_basic`: a route, 404, 405 with `Allow`, `HEAD`.
- `http_params`: `:id`, `*`, percent-decoding, the query.
- `http_body`: `Content-Length` bodies, 413, 411 for chunked, `100-continue`.
- `http_keepalive`: two requests on one connection, `Connection: close`, HTTP/1.0.
- `http_middleware`: order of `wrap`s, one that answers early, one that changes the
  response, one on a single route.
- `http_errors`: bad request lines, an oversized head, `fallible` giving 500.

Handlers are also tested without a socket, through `a.handler()`.

## Steps

0. **The checker gaps** above, one branch each.
1. **The protocol**: reading a request and writing a response over a `Connection`, and a
   plain `serve(address, handler)` that runs one handler for everything. `http_body`,
   `http_keepalive`, `http_errors` (without `fallible`).
2. **The router**: `app`, routes, parameters, 404/405, `HEAD`, `listen`. `http_basic`,
   `http_params`.
3. **Middleware and helpers**: `wrap`, `json`, `html`, `redirect`, `with_header`,
   `fallible`. `http_middleware`, the rest of `http_errors`.
4. **Docs**: a reference page for `http`, and a guide page building a small JSON API.

## Later

- **A client**: `get(url)`, `request(...)`. Then tests can use it, and programs can call
  other servers.
- **Timeouts**: for reading a request and for keeping an idle connection. Needs async's
  `first` and `sleep` (phase 3 of [async.md](async.md)). Until then a client that sends
  nothing holds its connection forever, so this isn't for the open internet yet.
- **Chunked request bodies**, streaming responses, and server-sent events.
- **Mounting** one app under a path of another (`a.mount("/api", api)`), Express's
  `Router`.
- **Static files** from a folder, and cookies.
- **TLS**, which needs a library in each backend; and HTTP/2, which isn't planned.

## Decisions

- **Express's shape, not Go's.** Routes and middleware read as a list of what the app
  does; Go's single handler with `if`s is what step 1's `serve` gives anyone who wants it.
- **Responses are returned, and middleware wraps.** No `res` to mutate, no `next` to call
  once: a handler is an ordinary function, and so is middleware.
- **`wrap`, not `use`**, since `use` is a keyword.
- **Handlers can be sync or async**, through the `Response | Task<Response>` type.
- **405 for a known path with another method**, unlike Express.
- **Bodies are read whole**, up to a limit, with `Content-Length`; chunked bodies later.
- **All in duckstruct over `net`**: no new leaves, so both backends get it at once, and the
  gaps it finds in the language get fixed rather than worked around.
