# The `http` module: servers in the shape of Express

Status: planned. Builds on [net.md](net.md) (done) and `json` ([json.md](json.md)). Some
checker gaps come first (see "Before `http`").

## Goal

A program can serve HTTP/1.1 in a few lines, on both backends, with the same results:
routes for methods and paths, path parameters, middleware, and responses as values.
Modelled on Express (`app.get(path, handler)`, `app.listen(address)`), changed where
duckstruct's values make something simpler:

- **A handler returns its response.** Express's handler writes into `res`, and one that
  forgets to send leaves the request hanging. Here a handler gives back a `Response`, so it
  can't forget, and testing it is calling it. It can wait (`Task`), and it can fail
  (`Result`): `?` works in a handler as in any function, and an `Err` is a 500.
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
use http::{ app, Request, Response, text, json }
use file::{ read }
use json::{ parse }

// Middleware: a function from a handler to a handler. The handler it gets always gives
// `Task<Result<Response, _>>`, whatever shape the route's own handler has.
f logged(handle: f(Request): Task<Result<Response, _>>) = f (req: Request) = {
  let res = handle(req).await?          // an error goes on out, to become a 500
  print("${req.method} ${req.path} ${res.status}")
  res
}

f signed_in(handle: f(Request): Task<Result<Response, _>>) = f (req: Request) =
  match req.header("authorization") {
    Option::Some { value } => handle(req).await,
    Option::None => text(401, "sign in"),
  }

// Middleware that answers one kind of error itself.
f missing_is_404(handle: f(Request): Task<Result<Response, _>>) = f (req: Request) = {
  let res = handle(req).await
  match res {
    Result::Err { error: FileError::NotFound { path } } => text(404, "no ${path}"),
    _ => res,
  }
}

let server = app()
  .wrap(logged)
  .wrap(missing_is_404)
  .get("/", f (req) = text(200, "hello"))
  .get("/notes/:name", f (req) = text(200, read("notes/" + req.param("name")).await?))
  .post("/echo", f (req) = json(200, parse(req.text()?)?))
  .post("/admin/notes", signed_in(f (req) = text(201, req.text()?)))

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
| `a.handler()` | the app as one handler, `f(Request): Task<Result<Response, _>>`: routing with the middleware around it, for tests |
| `a.listen(address)` | a `Task<Result<..., NetError>>` that serves until the listener fails |
| `a.listen_on(listener)` | the same, on a listener already made (port 0, in tests) |

A handler is a function of a `Request` that gives any of:

- `Response`
- `Task<Response>`, when it awaits something
- `Result<Response, E>`, when it uses `?` (a function that uses `?` wraps its value in
  `Ok` itself, so the handler still ends with `text(...)`)
- `Task<Result<Response, E>>`, both

The parameter that takes handlers is typed with all four:
`f(Request): Response | Task<Response> | Result<Response, _> | Task<Result<Response, _>>`.
`E` is left open: it's whatever the handler's `?`s give (`FileError`, `JsonError`, or
several), and the server only needs it to have `message()`. Checked on both backends, with
one parameter of this type taking each shape, and an error mixing `FileError` and
`JsonError`.

The app turns each handler into one shape, `f(Request): Task<Result<Response, _>>`, before
anything else sees it. A middleware takes a handler of that shape and gives a handler of
any of the four; the app turns that into the one shape again for the next middleware out.
So a middleware always knows what it's calling, and can use `?` on it.

The first `wrap` is the outermost: it sees the request first and the response last, as
Express's first `use` does.

The app applies the middleware when a request comes, by position, rather than folding
them into one handler ahead of time: middleware `i` is given a handler that runs
middleware `i + 1` (and the router after the last). On LLVM, a fold whose value is a
new closure each step, holding the step before's, isn't supported (see gap 3); calling
them in turn is, and it's what `a.handler()` gives.

There are no type aliases, so the types are written out in full; `Handler` would be the
first alias if the language gets them (see "Before `http`").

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
  target: string,          // "/users/7?x=1", the path and query as sent, not decoded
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
parameters are there), and `req.text()` (the body as text, `Result<string, TextError>`).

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

- An `Err` that reaches the server, past every middleware, is a 500. Its `message()` is
  printed to stderr, with the method and path; the client gets no detail, as with
  Express's default error handler.
- `Err` is for what the handler didn't plan for. A handler that means to answer 404 or
  400 returns `text(404, ...)`, an `Ok`.
- A middleware can turn errors into responses (`missing_is_404` above), which is what
  Express's four-argument error middleware is for.
- `HttpError { status, message }`, an error whose status the server uses, could come
  later; the design doesn't need it.
- `listen` gives `Err` only for the listener itself: `InUse`, `InvalidAddress`, ...
- A runtime error inside a handler (dividing a `bytes` out of range, ...) ends the
  program, as it would anywhere else; duckstruct has no way to catch one.

## Before `http`: checker gaps it runs into

Trying this design's shape against today's compiler (December 2026) turned up these
gaps. Each is its own branch, with its tests, before the module:

1. **A struct's function field can't be called.** `struct R { handle: f(string): string }`,
   then `r.handle("x")`: "`R` has no method `handle`". An object's function field works.
   Routes are structs holding handlers, so this is needed first. **Done**: a call of a
   struct's function-typed field is checked against the field's type, its arguments by
   position, and has its declared result, wherever the struct comes from.
2. **Using fields of a function-typed parameter's result narrows it.** In
   `f (s: string): Res = { let r = h(s); print(r.status); r }`, with `h: f(string): Res`,
   `r` becomes `{ status: _ }` and the closure "returns the wrong type". Without the
   `print`, or without the closure's annotation, it compiles. Middleware is exactly this.
   **Done**, with 6: a call of a parameter annotated with a function type is checked
   against it, and gives its declared result instead of an unknown one.
3. **A fold whose accumulator is a function** gives a value that "is not a function",
   even through a named function annotated to return `f(number): number`. Applying the
   middleware list is this fold. **Done** in the checker: a function value from a fold,
   a `match`, a `while` or an array element can be called, and the call has its type's
   result. LLVM runs all of these except a fold whose value is a different function from
   step to step (a closure holding the step before's would need a kind containing
   itself), and says so; the app applies middleware in turn instead (see "Building an app").
4. **`Option` of a struct, from `find`, loses its fields**: `routes.find(...)` then
   `value.handle(r)` is "`object` has no method `handle`". The router can fold instead, but
   users will write `find`. **Done**: struct
   elements already kept their type once gap 1 was fixed; what lost its fields was an
   array of objects, whose element type was a bare `object`. Objects with the same fields
   now join field by field, and a call of an object's function field is checked against
   its type, as a struct's is.

5. **A standard library module can't `use` another.** `http` needs `net`'s functions and
   `Connection`, and `json`'s `Json` and `stringify`. The module loader has to load a
   module's own `use`s, and keep each module's names to itself. **Done**: a standard
   library module's top-level `use`s of others are linked when it's checked on its own,
   and loaded before it when a program uses it, so a program importing only `http` gets
   `net`'s runtime on both backends. A cycle, or a `use` of a module that isn't the
   standard library's, is an error in the library. A standard library module's code can
   `print`, and its check's errors give their line in its source.

6. **`?` on a call of a function-typed parameter.** With `h: f(string): Result<Res, _>`,
   `h(p)?` is "`?` needs a `Result` or an `Option`", with or without a task, and with the
   error named. Middleware with `?` is this. **Done**, with 2. On LLVM it also needed
   closures to capture what's used only inside a `?`: the capture walk now covers every
   kind of expression.
7. **A variant isn't accepted for its enum inside a function type.** A handler giving
   only `Result::Ok { ... }` has type `f(string): Result::Ok<Res, _>`, which doesn't fit
   `f(string): Result<Res, _>`, nor `Task<Result::Ok<...>>` a `Task<Result<...>>`.
   Values already widen this way; function types and tasks should too.
8. **An error without `message()` gets past the checker.** A `Result` whose error is a
   plain string, with `error.message()` called on it: JavaScript compiles it and would
   fail when that branch runs; LLVM stops with "can't read field `message` of string".
   Both should report it when checking.

Found while building step 1, and fixed with it:

- **A function checked ahead didn't see the structs and values defined before it.** A
  function body calling one defined further down has the call typed by checking that
  function early ("ahead"). That check didn't define the structs and top-level `let`s
  between the two, so it failed, its errors were dropped (they're the later function's
  own to report when it's reached), and the call's type became `_`. In `http` that
  removed a branch: every request was answered 400. Now checking ahead defines them
  first. (`forward_calls` relied on the old behaviour in one case: `x + k`, with `x` of
  unknown type and `k` a number, is typed as a number, though `x` could be a string.
  That's a gap of its own; the test now annotates `x`.)
- **On JavaScript, a trait method called on `bytes` from code whose types aren't known**
  (`self.body.to_text()` in an `impl`) wasn't found: the runtime didn't recognise a
  `Uint8Array` as `bytes`.
- **A standard library module's types come with their traits**, as an opaque type's do:
  `req.header(...)` works with only `Request` imported, without importing
  `RequestParts`.

Smaller, not blocking:

- `+` with an operand of unknown type and a number is typed as a number, though the
  unknown one could be a string (`"a" + 1` is `"a1"`).
- Strings have no `replace` and arrays of strings no `join`, and there's no way to read
  a number from a string; tests and `http` write these as folds.

- `f(string): Res` isn't accepted where `f(string): Task<Res>` is expected. The handler
  type with all four shapes makes this not matter here.
- `FileError` and the other prelude errors can't be named in a type annotation ("cannot
  find type `FileError`"), though they can in patterns.
- No type aliases: middleware signatures spell out
  `f(Request): Task<Result<Response, _>>`. A `type Handler = ...` would read better.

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
- `http_errors`: bad request lines, an oversized head, a handler's `Err` giving 500,
  a middleware answering an error, an error from a middleware's own `?`.

Handlers are also tested without a socket, through `a.handler()`.

## Steps

0. **The checker gaps** above, one branch each.
1. **The protocol**: reading a request and writing a response over a `Connection`, and a
   plain `serve(address, handler)` that runs one handler for everything. `http_body`,
   `http_keepalive`, `http_errors` (a handler's `Err`). **Done**, with `serve_on(listener,
   handler)` beside `serve`, for a listener already made (the tests listen on port 0 and
   need its address). `req.text()` gives `bytes.to_text()`'s `Result<string, TextError>`
   rather than an `HttpError`, which nothing else needs yet. A handler's error goes to
   stderr through a `net` leaf, `__net_log`, which only modules built on `net` can call.
   A request line or header line has no length limit of its own until it ends: a client
   can send one endless line (as with timeouts, below, not for the open internet yet).
2. **The router**: `app`, routes, parameters, 404/405, `HEAD`, `listen`. `http_basic`,
   `http_params`. **Done**, with these changes and additions:
   - An app's routes are an array of `Route { method, segments, handle }`. On LLVM each
     closure has a kind of its own, and `push` refused a route whose handler was a
     different closure. Now `push` widens the array's element kind to a union of both,
     converting the elements already there (`pushing_different_functions`), and `await`
     on a value that may or may not be a task awaits whichever it holds. The middleware
     array of step 3 relies on the same.
   - `Request` has `target`, the path and query as sent. Routes are matched against its
     segments, each decoded, so an encoded `/` (`%2F`) stays inside its segment; `path`
     is decoded whole, for reading.
   - `req.param(name)` is `""` for a name the route doesn't have.
   - `HEAD` is answered by the server, not the router: the response to a `HEAD` is
     written without its body, so `serve` with a plain handler gets it too.
   - `a.listen_on(listener)`, beside `a.listen(address)`, as `serve_on` is beside
     `serve`.
   - An annotated parameter given an array whose elements aren't known (a fold's that
     started from `[]`) keeps its written type, as it does for an argument of unknown
     type.
   - Fixed on the way, on LLVM: a fold that starts from `[]` and fills it leaked the
     elements it held when its last step kept the accumulator as it was (a path with a
     trailing `/`). The accumulator kept the empty array's kind, so it was released as
     an array of nothing. (`folds_skipping_the_last_element`.)
   - Found, not fixed: pushing an array onto a fold's `[]` (`acc.push([n, n * 10])`) is
     refused by the checker, which takes the pushed array for an object of array
     methods.
3. **Middleware and helpers**: `wrap`, `json`, `html`, `redirect`, `with_header`.
   `http_middleware`, the rest of `http_errors`.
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
- **Handlers can wait and can fail**: any of `Response`, `Task<Response>`,
  `Result<Response, E>`, `Task<Result<...>>`, through one parameter type. `?` works in
  handlers, and an `Err` is a 500 with its message on stderr. (The first draft allowed
  only the first two, with a `fallible` wrapper for `?`; trying `Result` showed one type
  takes all four on both backends.)
- **Middleware sees one shape**, `Task<Result<Response, _>>`, so it can use `?` and match
  errors.
- **405 for a known path with another method**, unlike Express.
- **Bodies are read whole**, up to a limit, with `Content-Length`; chunked bodies later.
- **All in duckstruct over `net`**: no new leaves, so both backends get it at once, and the
  gaps it finds in the language get fixed rather than worked around.
