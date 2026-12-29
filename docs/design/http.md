# The `http` module: servers in the shape of Express, and a client

Status: done (steps 0 to 4 below). Builds on [net.md](net.md) (done) and `json` ([json.md](json.md)). Some
checker gaps come first (see "Before `http`").

## Goal

A program can serve HTTP/1.1 in a few lines, on both backends, with the same results:
routes for methods and paths, path parameters, middleware, and responses as values.
Modelled on Express (`server.get(path, handler)`, `server.listen(address)`), changed
where duckstruct's values make something simpler:

- **A handler returns its response.** Express's handler writes into `res`, and one that
  forgets to send leaves the request hanging. Here a handler gives back a `Response`, so it
  can't forget, and testing it is calling it. It can wait (`Task`), and it can fail
  (`Result`): `?` works in a handler as in any function, and an `Err` is a 500.
- **Middleware is a step on the request's way in; there's no `next`.** Express passes
  `next` because the response is written, not returned. A duckstruct middleware is a
  function of the request that gives either the request to pass on (changed or not) or a
  response, which answers it: `req -> signed_in -> handler` is a straight line.
- **Building a server gives values.** `server.get(...)` gives a new `Server`, so routes
  are added by chaining, and the same pieces can be put together twice.

The module is written in duckstruct over `net`, with no new runtime code in either
backend: this is also a test of the language.

## The model at a glance

```duckstruct nocheck
use http::{ Server, Request, Response, text, json }
use file::{ read }
use json::{ parse }

// Middleware: a function of the request, giving the request to pass on or a response.
f logged(req: Request) {
  print("${req.method} ${req.path}")
  req
}

f signed_in(req: Request) =
  if !req.path.starts_with("/admin") { req }
  else match req.header("authorization") {
    Option::Some(value) => req,
    Option::None => text(401, "sign in"),
  }

let server = Server {}
  .middleware(logged)
  .middleware(signed_in)
  .get("/", f(req) = text(200, "hello"))
  .get("/notes/:name", f(req) = text(200, read("notes/" + req.param("name")).await?))
  .post("/echo", f(req) = json(200, parse(req.text()?)?))
  .post("/admin/notes", f(req) = text(201, req.text()?))

server.listen("127.0.0.1:8080").await?
```

## The API

### Building a server

| Expression | Gives |
|---|---|
| `Server {}` | a server with no routes and no middleware (each field's default) |
| `s.get(path, handler)`, `.post`, `.put`, `.patch`, `.delete` | `s` with a route for that method |
| `s.route(method, path, handler)` | the same, for any method |
| `s.middleware(m)` | `s` with `m` run on every request, after the middleware added before it (`use` is a keyword, so not Express's name) |
| `s.handler()` | the server as one handler, `f(Request): Task<Result<Response, Error>>`: the middleware, then routing, for tests |
| `s.listen(address)` | a `Task<Result<..., NetError>>` that serves until the listener fails |
| `s.listen_on(listener)` | the same, on a listener already made (port 0, in tests) |

A handler is a function of a `Request` that gives any of:

- `Response`
- `Task<Response>`, when it awaits something
- `Result<Response, E>`, when it uses `?` (a function that uses `?` wraps its value in
  `Ok` itself, so the handler still ends with `text(...)`)
- `Task<Result<Response, E>>`, both

The parameter that takes handlers is typed with all four:
`f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>`.
`E` is whatever the handler's `?`s give (`FileError`, `JsonError`, or several), and it
must implement `Error`, since the server writes its `message()`: a handler whose error
is a plain string is refused where it's passed in. Checked on both backends, with one
parameter of this type taking each shape, and an error mixing `FileError` and
`JsonError`.

A middleware is a function of a `Request` that gives the request to pass on, changed or
not, or a `Response`, which answers the request with nothing after it running. Like a
handler it can wait and fail, so it gives any of `Request | Response`, a task of that, a
`Result` of that, or a task of a `Result`. Its parameter type spells out all of them:
`f(Request): Request | Response | Task<Request | Response> | Result<Request | Response, Error>
| Task<Result<Request | Response, Error>>`.

The server runs the middleware in the order added, in a loop: each gets the request the one
before passed on. The first to answer or fail ends the loop; if none did, the routes get
the last request. An `Err` from a middleware is a 500, as a handler's is.

A middleware runs before the handler and doesn't see the response: there is nothing to
wrap, so nothing nests.

### Middleware after the handler

`s.after(m)` adds a step on the way out: `m` is a function of the `Request` and the
`Response`, giving the response to send in any of a handler's shapes:
`f(Request, Response): Response | Task<Response> | Result<Response, Error> |
Task<Result<Response, Error>>`. Still no `next` and no nesting: the server runs these in a
second loop, after the first.

- **The last added runs first.** Read as if each wrapped those added after it, the first
  added is the outermost and sees the final response, which is what a logger wants; and
  `after(cors)` added first puts its headers on whatever the rest did. The middleware before
  the handler runs in the order added for the same reason, the first outermost.
- **Every answer goes through it,** the router's 404 and 405, a middleware's own answer (a
  CORS preflight answered before routing still needs CORS headers), and an `Err` as the 500
  it becomes, logged first. An `Err` from one is a 500 the rest still see, so headers every
  response needs are on that one too. It doesn't get the `Err` itself: a step that turns an
  error into a 404 is an `on_error`, under "Later".
- **It gets the request as it arrived,** not as the middleware before the handler changed it:
  the first loop doesn't hand its last request back, and what a logger wants (method, path,
  `received`) doesn't change.
- **The server's own answers to a request it couldn't read (400, 408, 431) and the 503 for a
  handler out of time don't go through it.** They aren't the program's answers, and the 503
  is given when the program's own work, this included, is cancelled.
- **`Request.received`** is `time::monotonic()` when the request's first line arrived, with a
  default of 0 so a `Request` built by hand still is one. It's what an access log's time
  needs, as the step only sees the request and response.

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

Methods: `req.header(name)` (case-insensitive, `Option<string>`), `req.header_values(name)`
(every one of that name, `[string]`), `req.query_value(name)`
(`Option<string>`), `req.param(name)` (`string`: the router only calls a handler when its
parameters are there), and `req.text()` (the body as text, `Result<string, TextError>`).

Headers, query and parameters are arrays of pairs with lookups. They came before `Map`,
and stay as they are with it: a header's name or a query's can come more than once. Two
cookies are two `set-cookie` headers, which can't be joined into one, since a cookie's date
has a comma in it. They're short enough that a search costs nothing that matters.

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
| `res.with_header(name, value)` | `res` with one more header, for names that are repeated |
| `res.set_header(name, value)` | `res` with the header in place of any of that name |

The server adds `Content-Length` and, when the request asked to close, `Connection: close`.
Those and `Transfer-Encoding` are always the server's own, as they are the client's own in a
request: one in a response's headers is left out. A handler that gives a `Client`'s response
would otherwise send two lengths, or say a body is in chunks that isn't. An answer to `HEAD`
with no body keeps its `Content-Length`, which is the length `GET` would have.

## The protocol: what's read and written

HTTP/1.1, the part a server behind a proxy or for local tools needs:

- **The request head**: the request line, then header lines, read with `read_line`, up
  to a blank line. More than 16 KiB of head is 431; a line that doesn't parse is 400.
  Both close the connection.
- **The body**: with `Content-Length`, read with `read_exact`, up to 1 MiB (413 above
  that). With `Transfer-Encoding: chunked`, 411 for now. With neither, empty. **Changed
  after**: the limit is the server's `max_body` (1 MiB by default, 0 for none), and chunked
  bodies are read (see "Request bodies and forms").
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

### Timeouts

`Timeouts { idle, request, response, handler }`, in milliseconds, set with `.timeouts(...)`. Each has a default, so
`Timeouts { idle: 5000 }` changes only one:

- **`idle`** (60 s): for a request's first line, on a new connection or a kept one. Past
  it the connection is closed without an answer, as one left idle would be.
- **`request`** (30 s): for the headers and body together. A deadline, not a wait for each
  read, so a client sending a byte at a time gains nothing. Past it, 408 and a close.
- **`response`** (30 s): for the client to take *some* of what's being written. Not a
  deadline: a long download is fine while it moves.
- **`handler`** (none): for the program's own answer, middleware included. Past it, it's
  cancelled ([cancelling.md](cancelling.md)), and it's a 503 and a close.

The first three were going to wait for async's `first([...])` and `sleep`. They're deadlines in
`net`'s C runtime instead: each connection has a time its waiting reads fail by and one
for its writes, and `poll()` waits no longer than the nearest. `first` needs tasks that
can be cancelled, and would make two tasks and a timer for every read. `http` sets them
with `net`'s `__limit_reads` and `__limit_writes`, which aren't documented for programs:
for them, `first` is still the plan.

### Too much at once

- **A line that doesn't end**: `net`'s `read_line` keeps what has arrived until the line
  ends. `http` reads with `__read_line_within`, which fails (`EMSGSIZE`, a 431) as soon as
  more has arrived than is left of the head's 16 KiB.
- **No file handles left**: `accept` fails with `EMFILE`, which would end the server. `http`
  makes its listener wait instead (`__accept_patiently`): it tries again every 50 ms, the
  connections waiting with the system, and says so on stderr at most once a minute.
  `net`'s own `accept` still gives the error: a program using it may have nothing that
  would ever close.

### Errors

- A response with a header that can't be sent (a line break in its value, or a name that
  isn't one) is a 500 too, and stderr says which. It's checked as the response is written,
  so it covers a middleware's answer, and one built by hand. Until then, a handler that
  redirected to a query's value let whoever wrote the URL add headers. Leaving out the line
  break or the header would send something the handler didn't mean.
- An `Err` that reaches the server, past every middleware, is a 500. Its `message()` is
  printed to stderr, with the method and path; the client gets no detail, as with
  Express's default error handler.
- `Err` is for what the handler didn't plan for. A handler that means to answer 404 or
  400 returns `text(404, ...)`, an `Ok`.
- Nothing turns a handler's error into a response yet, as Express's four-argument error
  middleware does: a handler that means to answer an error matches on it itself. See
  "Later".
- `HttpError { status, message }`, an error whose status the server uses, could come
  later; the design doesn't need it.
- `listen` gives `Err` only for the listener itself: `InUse`, `InvalidAddress`, ...
- A runtime error inside a handler (dividing a `bytes` out of range, ...) ends the
  program, as it would anywhere else; duckstruct has no way to catch one.

### The client

`Client` is `Server`'s other side: a struct built with a literal, with defaulted fields
(`base`, `headers`, `timeout`, `max_body`, `follow_redirects`), whose requests give the same
`Response` a handler does.

- **Every response is an `Ok`.** The server did answer; what a 404 means is the caller's
  to say. `HttpError` is for when there's no response to give: `Network { error }` wraps
  `net`'s error, and `BadResponse` says what was wrong with what came back.
- **`post`, `put` and `patch` take `Json`**, the common case; `request` takes any method,
  bytes and content type.
- **`get` and `delete` can take `Json` too**, since some servers read a body there. The
  parameter is `body: Json | NoBody = NoBody {}`: a default of `Json::Null` would leave no
  way to send `null`.
- **Connections are used again** (built later; a request used to be one connection, with
  `connection: close`). An immutable `Client` has nowhere to put the ones it's done with, so
  they're kept by `net`'s runtime, for the whole program: `__keep` gives one up, and `__kept`
  asks for one to an address. See "Keeping connections".
- **One `timeout` for the whole request**, so a server that answers a byte at a time can't
  hold it past that. `net`'s runtime takes it when connecting (`__connect_within`): it
  covers the name's lookup and each address tried (each gets an equal share of what's
  left), and then the connection's reads and writes have the same deadline. The system's
  lookup can't be stopped: one that takes too long is given up on, and its result dropped.
- **Nothing a program passes can add to the message.** A URL with a space, a control
  character or a byte outside ASCII, or a header with a line break, is an error; the
  headers that frame a message are always the client's own.
- **`https://`** is the same over TLS (built later: [https.md](https.md)).
- **Redirects are followed only when asked** (built later), with `follow_redirects`, a
  number, `0` by default: a redirect is an answer, as a 404 is. One past the number is
  `HttpError::TooManyRedirects`, not the last redirect, so a program asking for the page
  doesn't take a redirect for it. What's sent next is what browsers send (the Fetch
  standard): a 303 becomes a `GET`, as does a 301 or 302 to a `POST`, both without the body;
  a 307 or 308 is sent again as it was. Going to another scheme, host or port leaves out
  `authorization`, `cookie`, `proxy-authorization` and a `host` of the program's own. The
  `timeout` is for all the requests together, as it's for all of one.
- **`download(url, path)` streams a body to a file** (built later). A `GET`, following
  redirects as the client does; a 2xx's body is written as it comes to `path` + `.part`,
  read in pieces of up to 1 MiB, then moved to `path`, so `path` never holds part of a body,
  and the `.part` is removed if it fails. `max_body` is for what's held, so it doesn't apply.
  Any other status is read as `get` reads it, and nothing is written. The `.part` is one
  `file::open`ed `File` for the whole body, and `HttpError::File` wraps a `FileError`. A body to read as it comes, without a file,
  isn't a `Response`'s: one would hold its connection, so it couldn't be kept or closed when
  the response is made. It's `open`'s `ResponseStream` (see "Streaming").

A response's body is read by its `Transfer-Encoding: chunked`, then its `Content-Length`,
then to the end of the connection; there's none for `HEAD`, 204 and 304. Up to ten `1xx`
answers before the real one are skipped.

#### Keeping connections

- **When one is kept:** the response is HTTP/1.1, doesn't say `connection: close`, and says
  where it ends in exactly one way (a length, chunks, or having no body). Nothing may be
  left over, and all of the request must have been sent.
- **When one is used again:** it's checked to be open and silent first. One that has ended,
  or has something to say, is closed.
- **Sending again:** a server can still close it as the request arrives. If nothing of an
  answer came, a request with a method that's the same done twice as once is sent again on a
  new connection, in the time that's left. Any other is the program's to decide, as in Go.
  One that timed out isn't sent again.
- **Limits:** 32 in all, the oldest closed to make room, each for 30 seconds. They're also
  closed, oldest first, when the system runs out of file handles.
- **Not to the program itself.** A server's connection waits for the next request, which
  keeps the program running. If the other end is a client in the same program, as in tests
  and examples, the program would go on until the server's `idle` limit. So the runtime
  doesn't keep a connection whose other side it holds too.

## Before `http`: checker gaps it runs into

Trying this design's shape against today's compiler (December 2026) turned up these
gaps. Each is its own branch, with its tests, before the module:

1. **A struct's function field can't be called.** `struct R { handle: f(string): string }`,
   then `r.handle("x")`: "`R` has no method `handle`". An object's function field works.
   Routes are structs holding handlers, so this is needed first. **Done**: a call of a
   struct's function-typed field is checked against the field's type, its arguments by
   position, and has its declared result, wherever the struct comes from.
2. **Using fields of a function-typed parameter's result narrows it.** In
   `f(s: string): Res { let r = h(s); print(r.status); r }`, with `h: f(string): Res`,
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
   itself), and says so. The server runs its middleware in a loop instead (see
   "Building a server").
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
   only `Result::Ok(...)` has type `f(string): Result::Ok<Res, _>`, which doesn't fit
   `f(string): Result<Res, _>`, nor `Task<Result::Ok<...>>` a `Task<Result<...>>`.
   Values already widen this way; function types and tasks should too. **Done** in step
   3: function types already did; a task's rule compared its results the wrong way
   round.
8. **An error without `message()` gets past the checker.** A `Result` whose error is a
   plain string, with `error.message()` called on it: JavaScript compiles it and would
   fail when that branch runs; LLVM stops with "can't read field `message` of string".
   Both should report it when checking. **Done**: by the time it was taken up, a string
   error's `message()` was reported wherever the checker saw the error's type, through
   a function type's `_` included. What was left was `http` itself, whose handler type
   left the error open (`_`) and called `message()` on it, checked once with no handler:
   a handler failing with a string crashed the server. Now `http` asks for `Error`, and a
   trait inside a parameter's type (a function's result, a type argument, a task) is
   checked against the impls, so that handler is refused where it's passed in. A value
   known only as a trait, such as an `Error` from a function type's result, has the
   trait's methods. Found then, and fixed after: once `number` implemented a trait, a
   number passed to a function-typed parameter (`h(2)`, `h: f(number): ...`) was
   compared as an object of the trait's methods (`expected number, found { area: f():
   _ }`). It's now compared by its own type first, and as its fields and methods only
   for a shape-typed parameter (`number_trait_arguments`).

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

- Fixed after: `+` with an operand of unknown type and a number is typed as a number,
  though the unknown one could be a string (`"a" + 1` is `"a1"`). A call by name checks
  the body with the real arguments, so that only went wrong where a function value was
  judged by its type alone: given for a function-typed parameter (`apply(inc, "a")`,
  `g: f(string): string`) or called through an array element. Both now check the
  body with the argument types they have, as a call by name does
  (`function_values_by_argument`); `+` itself is unchanged, since typing it as unknown
  lost what folds and recursion over numbers know.
- Fixed after: strings had no `replace` and arrays of strings no `join`, and there was
  no way to read a number from a string. `join` is built in on both backends; the
  prelude writes `replace` with `split` and `join`, and `to_number` (an `Option`) with a
  hidden `__to_number` that reads decimal notation alone, the same on both. `http`'s
  `Content-Length` keeps its own `__digits`, as a length is digits only.

- `f(string): Res` isn't accepted where `f(string): Task<Res>` is expected. The handler
  type with all four shapes makes this not matter here.
- `FileError` and the other prelude errors can't be named in a type annotation ("cannot
  find type `FileError`"), though they can in patterns.
- No type aliases: the handler and middleware parameter types are spelled out in full.
  A `type Handler = ...` would read better.

## Tests

Like `net`'s, each test is one program that is both the server and its client: it
listens on port 0 and connects to itself with `net`, writing requests by hand, so the
tests check the bytes on the wire and need no HTTP client.

- `http_basic`: a route, 404, 405 with `Allow`, `HEAD`.
- `http_params`: `:id`, `*`, percent-decoding, the query.
- `http_body`: `Content-Length` bodies, 413, `100-continue`. (It answered chunked bodies
  with 411, before they were read.)
- `http_request_bodies`: chunked bodies, `max_body` (413 either way, and 0), 501, 400 for a
  body said two ways.
- `http_forms`: `form()` and `multipart()`, and the bodies they refuse.
- `http_streaming`: `stream` and `events`, a client that goes, a writer's `Err`, the handler
  timeout cutting a stream short, `HEAD`, a stream middleware replaces and one with a header
  that can't be sent; and `Client.open` on chunks that split lines, a
  length, the end of the connection, chunks that don't parse, and a body that ends early.
- `http_keepalive`: two requests on one connection, `Connection: close`, HTTP/1.0.
- `http_middleware`: the order middleware runs in, one that answers early, one that
  changes the request, one that waits and fails.
- `http_responses`: `html`, `json`, `redirect`, `send`, `with_header`.
- `http_repeated_headers`: `with_header`, `set_header` and `header_values`, on both sides.
- `http_bad_headers`: line breaks in headers' values and names, which are 500s.
- `http_framing`: a response's own `Content-Length`, `Transfer-Encoding` and `Connection`,
  and a `Client`'s response given as a handler's.
- `http_timeouts`: silent, idle, dripping and stuck clients, beside ones served in time.
- `http_errors`: bad request lines, an oversized head, a handler's `Err` giving 500,
  an error from a middleware's own `?` giving 500.

Handlers are also tested without a socket, through `s.handler()`.

## Steps

0. **The checker gaps** above, one branch each.
1. **The protocol**: reading a request and writing a response over a `Connection`, and a
   plain `serve(address, handler)` that runs one handler for everything. `http_body`,
   `http_keepalive`, `http_errors` (a handler's `Err`). **Done**, with `serve_on(listener,
   handler)` beside `serve`, for a listener already made (the tests listen on port 0 and
   need its address). `req.text()` gives `bytes.to_text()`'s `Result<string, TextError>`
   rather than an `HttpError`, which nothing else needs yet. A handler's error goes to
   stderr through a `net` leaf, `__net_log`, which only modules built on `net` can call.
   A request line or header line had no length limit of its own until it ended. **Fixed
   after**: see "Too much at once".
2. **The router**: `Server` (first called `app`), routes, parameters, 404/405, `HEAD`, `listen`. `http_basic`,
   `http_params`. **Done**, with these changes and additions:
   - A server's routes are an array of `Route { method, segments, handle }`. On LLVM each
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
   - `s.listen_on(listener)`, beside `s.listen(address)`, as `serve_on` is beside
     `serve`.
   - An annotated parameter given an array whose elements aren't known (a fold's that
     started from `[]`) keeps its written type, as it does for an argument of unknown
     type.
   - Fixed on the way, on LLVM: a fold that starts from `[]` and fills it leaked the
     elements it held when its last step kept the accumulator as it was (a path with a
     trailing `/`). The accumulator kept the empty array's kind, so it was released as
     an array of nothing. (`folds_skipping_the_last_element`.)
   - Found then, and fixed after: pushing an array onto a fold's `[]`
     (`acc.push([n, n * 10])`) was refused by the checker, which took the pushed array
     for an object of array methods. It was the cause of the number trait bug (an
     argument for a function-typed parameter, here `push`'s, compared as an object of
     methods before its own type), and its fix fixed this too (`folds_pushing_arrays`).
3. **Middleware and helpers**: `wrap`, `json`, `html`, `redirect`, `with_header`.
   `http_middleware`, the rest of `http_errors`. **Done**, with these changes:
   - Middleware is a step before routing, `s.middleware(m)`, not a wrapper around the
     handler, `s.wrap(m)`. Wrapping needed the middleware nested, either built when the
     server is (a fold whose value is a new closure each step, gap 3's limit on LLVM) or
     when a request comes (a function calling itself through a closure and the
     middleware, whose result kind LLVM can't settle). A step in a line needs neither:
     the server runs the middleware in a loop. What it gives up is under "Later".
   - `with_header` came with step 1. `http_responses` tests the helpers.
   - Gap 7 is fixed: a task fitted where its required result fitted the task's, the
     wrong way round, so `Task<Result::Ok<..>>` didn't fit `Task<Result<..>>`. A
     function type giving a variant already fitted one giving its enum.
   - On LLVM, a function declared to give a struct with wider fields than its body builds
     (`Result<Request | Response, Error>`, the body giving `Result::Ok` of a `Request`) now
     converts its value to the declared kind (`wider_declared_results`).
   - Found then, and fixed after: a fold that started from one variant of an enum took
     the enum's type arguments from one look at its body, each from the first variant
     that knew it, so starting from `Result::Ok` of a `Request`, a step's `Result::Ok`
     of a `Response` was lost, and the `match` case for it left out of the JavaScript
     with no error. Now the arguments the variants give are joined, and the body is
     checked again until they settle (`folds_widening_type_arguments`). A fold over
     known elements was worked out element by element without the check that the
     body's type is the accumulator's, so a body giving a `Dog` from a `Cat` ran with
     its `Dog` case missing; it now gets the same error as over unknown elements. The
     middleware loop starts from a value declared wide enough all the same.
   - Found then, and fixed after: on LLVM, a fold's value couldn't widen to take a
     variant its start lacked (an `Err` after starting with an `Ok`, or `Result::Ok` of
     a `Dog` after one of a `Cat`). The fold's type had no LLVM kind when one of its
     members couldn't have one (`Result::Err` of an unknown error), so the accumulator
     kept its start's. It now takes the kind of the members that have one, and a
     union of structs of one name converts into the one whose fields are wider
     (`folds_widening_type_arguments`, on both backends).
4. **Docs**: a reference page for `http`, and a guide page building a small JSON API.
   **Done**: `site/src/content/docs/docs/reference/http.md` and
   `site/src/content/docs/guide/json-api.md`, a notes service kept in a file, whose
   program is checked with the docs' examples and gives the same answers on LLVM.

## Proxies

- **The environment's by default,** as curl, git, Go and Python's `requests` do. Where a network needs
  a proxy, whoever runs a program has set these for all the others, and it would otherwise fail in a
  way that says nothing of why. It changed what programs already built with `ds` do, but only where
  someone had set a proxy.
- **Which is said the way most agree on:** the lowercase name first (curl), an empty one as unset (Go), names
  in `NO_PROXY` with those under them, with a dot before or not (curl), ranges of addresses (Go), and
  never for this machine (Go), which a proxy would take for itself. Programs that serve and
  ask in one, as tests do, then work with a proxy set.
- **`HTTP_PROXY` isn't read under CGI** (`REQUEST_METHOD` is set), as in Go: it's the request's `Proxy` header
  there (CVE-2016-5385 and its like).
- **Another kind of proxy is an error.** Going straight to the server instead would tell it, and anyone on the way,
  what whoever set the proxy may have meant to hide.
- **A tunnel's connection is an ordinary one** once it's made: `net`'s `__start_tls` starts TLS on a connection
  there is, within the time its reads have. Anything that has come before TLS starts is refused, as
  anyone on the way could have put it there. It's kept to be used again by the server, the proxy
  and the credentials together.
- **An error has the proxy's URL without its password.**

## Request bodies and forms

Built after the steps above, for uploads and HTML forms (#28):

- **`Server { max_body }`**, a field like `Client`'s (1 MiB by default, 0 for none), and not a
  part of `Timeouts`, which are all times. A larger body is a 413, by its `content-length`
  before any of it is read, or once its chunks pass it.
- **Chunked request bodies** are read as a client reads a chunked response; trailer headers
  are read and dropped. A `transfer-encoding` other than `chunked` is a 501. One with a
  `content-length` too is a 400, not "the chunks win" as RFC 9112 allows: a proxy that reads
  the length could see a second request in the body (request smuggling), and refusing is
  what costs nothing.
- **`req.form()` and `req.multipart()`**, giving a `Result` with a `FormError`, a struct of
  the module's (as `url`'s `UrlError` is), not part of the prelude: it's only for those two.
  Both check the `content-type`, through `mime::parse`, so a form isn't read from a body that
  isn't one. A form's pairs are `url::parse_query`'s. Multipart is split on `\r\n--boundary`
  as bytes, so a file's bytes are kept as sent; a part's `content-disposition` is read with
  `mime::__token_params`, `mime`'s parameter reading for a value without a `/`. `filename` is
  an `Option`, as a field and a file with no name are different things.
- What's left of #28 is a body read as it comes, for uploads larger than a server should
  hold: the request side of `Client.open`'s reads, under "Later".

## Streaming

Built for a chat app's two directions (#27): a server sending an answer as it's generated,
over server-sent events, and a client reading a model's streamed answer.

- **A streamed body is a `Response` too**, so routes, middleware and `with_header` work on it
  as on any other. It has one more field, `streams: [Streamed] = []`, an array of at most
  one, which `stream(status, content_type, write)` and `events(write)` fill in. A handler
  gives it as it gives any other.
- **`Streamed` holds a pipe's read end and the task writing into its other end**, not the
  function that would write. Natively a struct's layout comes from its declared type, and a
  function type has none (each closure has its own), so a `Response` holding one couldn't
  meet another at a `match` or a loop: the first try, `writes: [f(Sender): Task<number>]`,
  broke the middleware's folds. A task and a connection have layouts. So `stream` makes a
  pipe (`net`'s `__pipe`, two of `net.c`'s slots) and starts `write` at once, on a `Sender`
  over the write end; what it sends waits in the pipe, which `write` closes when it's done or
  cancelled (`with let`), so the pipe's end is the body's end.
- **`stream` is generic in what `write` gives**: it awaits it, and writes an `Err` to stderr
  (a match on its value, `_` for anything else). The task's type can't be generic, and
  handlers' long unions of what they may give would be one more thing to spell out.
- **The server writes the head, chunked and closing, then pumps the pipe into chunks while it
  races the writer against a read of the connection** (`task::race`, #62). The client sends
  nothing more, so that read ends only when it goes; then the writer is cancelled, with what
  it opened closed, so a model isn't asked for an answer nobody will read. When the writer is
  done, the read is cancelled, and once the pump has sent what's left, the last chunk. The
  race is inside a `within` for what's left of the `handler` timeout, counted from when the
  request was read; one that runs out sends no last chunk, so the client sees a body cut
  short. A `HEAD`'s writer is cancelled by racing it against a task that ends next turn.
- **A stream that isn't sent is cancelled where the server drops it.** Its writer has started,
  and once the pipe is full it would wait for ever. Each stream has an id (its pipe's read
  end), and where the server gives one response in place of another (each middleware after
  the handler, and the 500 for a header that can't be sent) it cancels the writer of a stream
  the new one doesn't have (`__dropped`). A stream a handler makes and doesn't give back can't
  be seen from there: cancelling whatever a request leaves running would catch it, but would
  also cancel tasks a handler keeps without letting them go, which nothing else does.
- **No `flush`**: each piece is a chunk as soon as the pump reads it. Pieces sent between two
  of its reads go as one chunk.
- **A converted task stands for the one it converts.** The writer is a `Task<i32>` where a
  `Task<number>` is declared, so natively it's wrapped in a task that waits for it and
  converts its value; cancelling the wrapper didn't reach the writer, which went on writing
  after its client had gone. The wrapper now adopts the task it converts as one it started
  (`ds_task_adopt`), so cancelling it cancels that one (`cancel_converted_task`).
- **The client's `open` gives a `ResponseStream` once the head has come**, holding the
  connection. Its reads are the connection's, through a mode `net.c` has for `http`
  (`__frame_body`): from where reads have got to, they take only the body, of a length or
  chunked, and end where it does. Chunks are taken apart in the runtime's buffer, as bytes
  arrive (`unframe`), so `read_line` reads lines that span chunks, as a server-sent event's
  can. In Duckstruct it would need state carried from one read to the next, which a struct
  can't hold.
- **`next_event` is the format's parsing**, over `read_line`: `data` lines joined, comments
  and events with no `data` passed over. The last event ID isn't remembered from one event to
  the next, as a browser's `EventSource` does to reconnect.
- **`open` doesn't follow redirects, and its connection is never kept.** It's for streams, not
  for every request; following them could come later with no change to what it gives.

### A request's body, sent as it's made

`Client.upload(method, url, write, length)` is the other way round: `write` is given a `Sender`, as a
handler's `stream` gives it, and what it sends goes through a pipe to the connection, in chunks or as a body of
`length` bytes. A method of its own rather than another kind of `body` for `request` and `open`, as so much
of what it does differs:

- **It gives a `ResponseStream`,** as `open` does, since what's too large to hold one way often is the other.
- **The answer is waited for from the start,** beside the sending. A server that turns a body away says so and
  closes, and a client that only reads once it has sent everything sees a reset connection instead. A 2xx before
  the end lets the rest be sent meanwhile; any other cancels `write`.
- **The `timeout` is for the server, not for `write`:** for connecting, for how long it may take nothing, and for
  the answer once all of it is sent.
- **What isn't a whole body never looks like one.** When `write` fails, or `length` was wrong, the last chunk isn't sent, and
  the connection is closed.
- **It's never sent twice:** redirects aren't followed, and it's on a new connection, as a kept one the server is just closing
  would lose it.

## Compression

Gzip, over the `compress` module's `Gzip` (from [compress.md](compress.md)):

- **The client asks for it by default**, as browsers and Go's client do: `Client.decompress`
  (true) adds `accept-encoding: gzip` and decompresses a gzipped response, taking away its
  `content-encoding` and `content-length`, so a program sees the body as it would uncompressed.
  `max_body` limits the body decompressed (`limit` on `Gzip::decompress`), so a small response
  can't become a large one. A body that isn't gzip is `HttpError::BadResponse`, and one too
  large `TooLarge`. A request with its own `accept-encoding` is left alone, as is its
  response, and so are `download` and `open`, which take the body as it comes: there's no
  streaming decompressor yet.
- **The server gzips when told to**, with a finisher: `.after(gzip)`. Not by default: what
  a server sends is the program's to say, and gzipping costs time for every response. It
  takes a body of 1 KiB or more, of a type on a list that gets smaller (text, JSON,
  JavaScript, XML, SVG, WebAssembly, NDJSON); one that's streamed, encoded already, or a 204
  or 304, is left. `accept-encoding` is read for `gzip`, `x-gzip` or `*` without `q=0`. Such a
  response gets `vary: accept-encoding` either way.
- **Only gzip**: it's what every client accepts. `deflate` is ambiguous in practice (zlib or
  raw), and brotli and zstd would need libraries `ds` doesn't carry.
- **zlib in every client program**: the client's decompressing is reached from every request,
  so a program with a `Client` links `compress.c` and zlib (compiled once, and about 100 KB).
  A server alone doesn't, unless it uses `gzip`.
- **Not yet**: decompressing a request's body sent with `content-encoding: gzip`, and
  gzipping a streamed response.

## Later

- **More of the client** (see "The client"): `open` following redirects.
- **A request body a handler reads as it comes**, for uploads larger than it should hold
  (chunked bodies are read whole: see "Request bodies and forms"). The server's side of what
  `Client.open` does, through the same `__frame_body`.
- **Middleware after the handler**: an `s.after(m)` whose `m` gets the response (or the
  error) on its way out, to add headers to every response, log statuses, or turn an
  error into a 404. With it, Express's four-argument error middleware. **Fixed after:**
  `s.after(m)`, from [jharrilim/duckstruct#33](https://github.com/jharrilim/duckstruct/issues/33),
  with `m` a function of the request and the response. It sees an `Err` as the 500 it
  became, so turning an error into something else is still for later: an
  `s.on_error(f(Request, Error))` that gives the response, which the middleware after
  would then see.
- **Middleware for one route**, beside a handler calling a check itself.
- **Mounting** one server's routes under a path of another (`s.mount("/api", api)`), Express's
  `Router`.
- **Static files** from a folder. (Cookies are built: [cookies.md](cookies.md).) (The `mime` module's `mime::type_of` gives a file's
  `content-type`, and the `url` module parses and resolves URLs: both from
  [jharrilim/duckstruct#36](https://github.com/jharrilim/duckstruct/issues/36). The client's
  URLs and redirects go through `url` since.)
- **TLS for servers** ([https.md](https.md)). Done: `Server.listen_tls`. And HTTP/2, which
  isn't planned.

## Decisions

- **Express's shape, not Go's.** Routes and middleware read as a list of what the
  server does; Go's single handler with `if`s is what step 1's `serve` gives anyone who wants it.
- **Responses are returned, and middleware is a step before the handler.** No `res` to
  mutate, no `next` to call once: a handler is an ordinary function, and so is
  middleware, passing the request on or answering it. (The first design had middleware
  wrap the handler, from handler to handler; nesting it is what LLVM couldn't compile,
  and a line of steps is simpler to read.)
- **A `Server`, not an `app()`.** The module first copied Express's name too. What it
  makes is a server, and a struct is built with a literal, as any struct is:
  `Server {}`. Structs got default field values for it
  ([struct-defaults.md](struct-defaults.md)).
- **`middleware`, not `use`**, since `use` is a keyword.
- **Handlers can wait and can fail**: any of `Response`, `Task<Response>`,
  `Result<Response, E>`, `Task<Result<...>>`, through one parameter type. `?` works in
  handlers, and an `Err` is a 500 with its message on stderr. (The first draft allowed
  only the first two, with a `fallible` wrapper for `?`; trying `Result` showed one type
  takes all four on both backends.)
- **405 for a known path with another method**, unlike Express.
- **Bodies are read whole**, up to a limit, with `Content-Length` or in chunks.
- **All in duckstruct over `net`**: no new leaves, so both backends get it at once, and the
  gaps it finds in the language get fixed rather than worked around.
