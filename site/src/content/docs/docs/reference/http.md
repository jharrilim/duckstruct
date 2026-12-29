---
title: http
description: HTTP/1.1 servers, with routes, path parameters, middleware, and responses as values; and a client.
tableOfContents:
  maxHeadingLevel: 4
---

HTTP/1.1 servers, over HTTPS too, built from routes, each a method, a path and a handler, with middleware
around them; and a [`Client`](#client) that sends requests and gets the same
[`Response`](#response) back.

```duckstruct nocheck
use http::{ Server, Timeouts, serve, serve_on, text, html, json, send, redirect, Request, Response, Pair }
use http::{ Part, FormError, Client, Cookie, ResponseStream, stream, events, Sender, Event, gzip }
```

**Backends:** native only. See [Targets](../../cli/#targets). `http` is a builtin module:
`use http::...` means this one, not an `http.ds` of your own. It's written in Duckstruct over
[`net`](../net/), and like it needs a native build.

A handler is an ordinary function: it gets a [`Request`](#request) and returns a
[`Response`](#response) (see [Handlers](#handlers) for what else it can return).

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

One thread answers every request, taking turns between those that wait. To use all of the machine's processors, ask for
[threads](#serverthreads): `server.threads().listen("127.0.0.1:8080").await?`.

## Index

### Functions

| Name | Description |
| --- | --- |
| [`events`](#events) | Returns a response whose body is a stream of server-sent events, which `write` sends. |
| [`gzip`](#gzip) | Returns `res` gzipped, when `req` accepts gzip and it's worth it: a finisher for `Server.after`. |
| [`html`](#html) | Returns a response with `body` as `text/html; charset=utf-8`. |
| [`json`](#json) | Returns a response with `value` written as JSON, as `application/json`. |
| [`redirect`](#redirect) | Returns an empty response sending the client to `location`. |
| [`send`](#send) | Returns a response with any bytes as its body, and that content type. |
| [`serve`](#serve) | Listens on `address` and serves every request with one handler, until listening fails. |
| [`serve_on`](#serve_on) | Serves every request on a listener already made with one handler, until accepting fails. |
| [`stream`](#stream) | Returns a response whose body `write` sends a piece at a time. |
| [`text`](#text) | Returns a response with `body` as `text/plain; charset=utf-8`. |

### Types

| Name | Description |
| --- | --- |
| [`Client`](#client) | What sends requests to servers. |
| [`Cookie`](#cookie) | A cookie to set, for `with_cookie`. |
| [`Event`](#event) | A server-sent event. |
| [`FormError`](#formerror) | Why a request's body couldn't be read as a form. |
| [`HttpError`](#httperror) | Why a client's request failed. |
| [`OnThreads`](#onthreads) | A server that answers on several threads. |
| [`Pair`](#pair) | A header's name and value, or a query parameter's. |
| [`Part`](#part) | A part of a `multipart/form-data` body. |
| [`Proxy`](#proxy) | The proxy a client's requests go through. |
| [`Request`](#request) | A request a server got. |
| [`Response`](#response) | A response: what a handler returns, and what a client gets back. |
| [`ResponseStream`](#responsestream) | A response whose body is read as it arrives. |
| [`Sender`](#sender) | What a streamed body is sent through, a piece at a time. |
| [`Server`](#server) | A server: its routes, its middleware and its limits. |
| [`Timeouts`](#timeouts) | How long a server waits for a client, and for its own handlers, in milliseconds. |

## Functions

### `events`

```duckstruct nocheck
f events<T>(write: f(Sender): Task<T>): Response
```

Returns a response whose body is a stream of server-sent events, which `write` sends. A
browser's `EventSource` reads
[server-sent events](https://html.spec.whatwg.org/multipage/server-sent-events.html).

It's [`stream`](#stream) with status 200 and content type `text/event-stream`, and a
`cache-control: no-cache` header. `write` sends each [`Event`](#event) with
[`Sender.event`](#senderevent). See [Streaming a response](#streaming-a-response) for when
`write` runs and what ends it, and [`ResponseStream.next_event`](#responsestreamnext_event)
for reading the events in a client.

```duckstruct
use http::{ Server, Sender, Event, Request, events }
use net::{ listen }
use time::{ sleep }

let listener = listen("127.0.0.1:0").await?
let serving = Server {}
  .get("/ticks", f(req: Request) = events(f(out: Sender) =
    for n in 1..4 |0| |sent| {
      out.event(Event { data: "tick ${n}", event: "tick", id: "${n}" }).await?
      sleep(1000).await
      sent + 1
    }))
  .listen_on(listener)
listener.close()
```

### `gzip`

```duckstruct nocheck
f gzip(req: Request, res: Response): Response
```

Returns `res` gzipped, when `req` accepts gzip and it's worth it: a finisher for
[`Server.after`](#serverafter).

It's worth it for a body of 1 KiB or more, of a type that gets smaller: `text/*`, JSON
(`application/json` and `+json` types), JavaScript, XML (`application/xml` and `+xml`), SVG,
WebAssembly and NDJSON. A response that's streamed, that has a `content-encoding` already,
or whose status is 1xx, 204 or 304, is left as it is. Images, audio, video and archives are
compressed already, so they're left too.

The request accepts gzip when its `accept-encoding` names `gzip`, `x-gzip` or `*` without
`q=0`. A response worth gzipping gets `vary: accept-encoding` whether it's gzipped or not, so
that a cache keeps the two apart. It calls [`compress`](../compress/)'s `Gzip::compress`, at
level 6, so the program is linked with zlib.

```duckstruct
use http::{ Server, Client, gzip, text, Request }
use net::{ listen }

let listener = listen("127.0.0.1:0").await?
let serving = Server {}
  .get("/", f(req: Request) = text(200, "quack ".repeat(1000)))
  .after(gzip)
  .listen_on(listener)

let raw = Client { base: "http://" + listener.address(), decompress: false }
let res = raw.with_header("accept-encoding", "gzip").get("/").await?
print(res.header("content-encoding"))   // Option::Some("gzip")
print(res.body.length())                // 52
listener.close()
```

### `html`

```duckstruct nocheck
f html(status: number, body: string): Response
```

Returns a response with `body` as `text/html; charset=utf-8`.

### `json`

```duckstruct nocheck
f json(status: number, value): Response
```

Returns a response with `value` written as JSON, as `application/json`. `value` is a
[`Json`](../json/#json), or anything JSON can hold, written as [`json::encode`](../json/#encode) writes it.

```duckstruct
use http::{ json }

struct Note { id: string, title: string }

let res = json(200, Note { id: "1", title: "eggs" })
print(res.body.to_text_lossy())   // {"id":"1","title":"eggs"}
```

A plain object needs no type of its own: `json(200, { ok: true, count: 3 })` sends
`{"count":3,"ok":true}`.

### `redirect`

```duckstruct nocheck
f redirect(status: number, location: string): Response
```

Returns an empty response sending the client to `location`. `status` is 301, 302, 303, 307
or 308, and `location` is sent as the `location` header.

```duckstruct
use http::{ redirect }

let moved = redirect(301, "/notes").with_header("cache-control", "no-store")
print(moved.headers.length())     // 2
```

### `send`

```duckstruct nocheck
f send(status: number, body: bytes, content_type: string): Response
```

Returns a response with any bytes as its body, and that content type.

### `serve`

```duckstruct nocheck
f serve(
  address: string,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
): Task<Result<number, NetError>>
```

Listens on `address` and serves every request with one handler, until listening fails. It's
for a program that routes by itself: [`Server.listen`](#serverlisten) is
`serve(address, s.handler())`, with the server's own limits.

`serve` uses the default [`Timeouts`](#timeouts) and `max_body`.

### `serve_on`

```duckstruct nocheck
f serve_on(
  listener: Listener,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
): Task<Result<number, NetError>>
```

Serves every request on a listener already made with one handler, until accepting fails. Each
connection is served in a task of its own, and it ends when the
[`Listener`](../net/#listener) is closed.

`serve_on` uses the default [`Timeouts`](#timeouts) and `max_body`.

### `stream`

```duckstruct nocheck
f stream<T>(status: number, content_type: string, write: f(Sender): Task<T>): Response
```

Returns a response whose body `write` sends a piece at a time. Each piece goes to the client
as soon as it's sent: a long job's progress, a model's answer as it's generated, or a feed of
events that stays open.

`write` is given a [`Sender`](#sender), whose [`send`](#sendersend) sends a piece at once. It
starts at once, when `stream` is called; see [Streaming a response](#streaming-a-response)
for the rest. It has to return a value, as below: one that ends in `print(...)` doesn't.

```duckstruct
use http::{ Server, Sender, Request, stream }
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
  .listen_on(listener)
listener.close()
```

### `text`

```duckstruct nocheck
f text(status: number, body: string): Response
```

Returns a response with `body` as `text/plain; charset=utf-8`.

## Types

### `Client`

```duckstruct nocheck
pub struct Client {
  base: string = "",              // what a URL starting with `/` is added to, such as "http://127.0.0.1:8080"
  headers: [Pair] = [],           // sent with every request
  timeout: number = 30000,        // how long a request may take, in milliseconds; 0 is no limit
  max_body: number = 16777216,    // the most bytes a response's body may have; 0 is no limit
  follow_redirects: number = 0,   // how many redirects one request follows; 0 follows none
  decompress: boolean = true,     // whether to ask for gzip, and decompress a gzipped body
  proxy: Proxy = Proxy::Environment,   // the proxy its requests go through
}
```

What sends requests to servers. `Client {}` is one with nothing set, and each field can be
given when it's built.

- `timeout` runs from looking up the host to the end of the response (of the last request,
  when [redirects](#redirects) are followed).
- `max_body` doesn't limit a [`download`](#clientdownload), which writes its body to a file
  instead, nor an [`open`](#clientopen) response.
- `decompress` sends `accept-encoding: gzip` and decompresses a response that comes gzipped,
  as browsers do, so a program sees the body as it would uncompressed: without its
  `content-encoding` and `content-length`. The body decompressed is what `max_body` limits,
  and one that isn't gzip is an `HttpError::BadResponse`. A request with its own
  `accept-encoding` is sent as it is and its response left alone, and so are `download` and
  `open`, which take the body as it arrives. This links the program with zlib, from
  [`compress`](../compress/).
- `proxy` is the one the environment says, such as in `HTTPS_PROXY`, unless it's set: see
  [Proxies](#proxies).

Each request returns a `Task<Result<Response, HttpError>>`. **Any response is an `Ok`**,
whatever its status: a 404 is an answer, so check `res.status`. A redirect isn't followed
unless the client's `follow_redirects` says so: it's a response with a `location` header. See
[Sending requests](#sending-requests) for URLs, HTTPS, and connections being used again.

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

#### `Client.delete`

```duckstruct nocheck
f delete(self, url: string): Task<Result<Response, HttpError>>
f delete(self, url: string, body: Json): Task<Result<Response, HttpError>>
```

Sends a `DELETE` request, with no body, or with a `Json` value for servers that read one.

#### `Client.download`

```duckstruct nocheck
f download(self, url: string, path: string): Task<Result<Response, HttpError>>
```

Sends a `GET`, and writes the body to the file at `path` as it comes, following redirects as
the client does.

If the response's status is a 2xx, its body is written to the file. The body is never held
whole, so it can be as large as the disk allows, and `max_body` doesn't apply. The file is
written as `path` + `.part` and moved to `path` once all of it has come, so `path` never holds
part of a body. If the download fails part of the way, the `.part` file is removed.

The response is returned without its body. A response with any other status is returned as
[`get`](#clientget) returns it, its body held, and no file is written.

`timeout` covers the whole download, so give a large file a large one, or `0`.

**Errors:** as [`get`](#clientget), and `HttpError::File` for a file that can't be written,
such as one in a folder that isn't there.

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

#### `Client.get`

```duckstruct nocheck
f get(self, url: string): Task<Result<Response, HttpError>>
f get(self, url: string, body: Json): Task<Result<Response, HttpError>>
```

Sends a `GET` request, with no body, or with a `Json` value for servers that read one.

**Errors:** an [`HttpError`](#httperror): the URL isn't one the client can send to, the
connection failed or took longer than `timeout`, what came back isn't HTTP/1.1, the body is
larger than `max_body`, or there were more redirects than `follow_redirects`.

#### `Client.open`

```duckstruct nocheck
f open(self, method: string, url: string, body: bytes = b"", content_type: string = ""): Task<Result<ResponseStream, HttpError>>
```

Sends a request, as [`request`](#clientrequest) does, and returns the response as soon as its
status and headers have come: a [`ResponseStream`](#responsestream), whose body is read as it
arrives.

Use it for a body that's sent over time, such as a model's answer, or one too large to hold. To
send one that is, see [`upload`](#clientupload).

- **`timeout` is for getting the status and headers.** The body's reads have no limit, so a
  long answer can take as long as it takes; to give up on one, put the reading in a
  [`time::within`](../time/#within).
- **`max_body` doesn't apply**, as none of the body is held but what you read.
- **Redirects aren't followed**: a redirect is returned as it is.
- **The connection is the response's own.** Close it when you're done (`with let` does, as
  below); one left open stays open. It's never kept for another request.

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
      Option::Some(value) => if text == "" { value.data } else { text + " " + value.data },
      Option::None => break text,
    }
  }
}
print(said)   // streamed a word at a time
listener.close()
```

#### `Client.patch`

```duckstruct nocheck
f patch(self, url: string, body: Json): Task<Result<Response, HttpError>>
```

Sends a `PATCH` request with a `Json` value, with `content-type: application/json`.

#### `Client.post`

```duckstruct nocheck
f post(self, url: string, body: Json): Task<Result<Response, HttpError>>
```

Sends a `POST` request with a `Json` value, with `content-type: application/json`.

#### `Client.put`

```duckstruct nocheck
f put(self, url: string, body: Json): Task<Result<Response, HttpError>>
```

Sends a `PUT` request with a `Json` value, with `content-type: application/json`.

#### `Client.request`

```duckstruct nocheck
f request(self, method: string, url: string, body: bytes = b"", content_type: string = ""): Task<Result<Response, HttpError>>
```

Sends a request with any method and any bytes. `body` can be left out, and so can
`content_type`, which sends no `content-type` header.

#### `Client.set_header`

```duckstruct nocheck
f set_header(self, name: string, value: string): Client
```

Returns a new `Client` that sends this header in place of any of that name.

#### `Client.upload`

```duckstruct nocheck
f upload(self, method: string, url: string, write: f(Sender), length: number = -1, content_type: string = ""): Task<Result<ResponseStream, HttpError>>
```

Sends a request whose body `write` sends a piece at a time, and returns the response as
[`open`](#clientopen) does.

None of the body is held but the piece being sent, so it can be larger than there's memory for. `write` is
given a [`Sender`](#sender), as [`stream`](#stream)'s is. With a `length` the body has to be that many bytes,
and the server is told so. Without, it's sent in chunks (`transfer-encoding: chunked`), which HTTP/1.1
servers take.

- **`timeout` isn't for the whole request,** as a body can take as long to make as it likes. It's for
  connecting; then for how long the server may take none of what's sent; and then, once it's all sent, for its answer.
- **The server can answer first.** If it's a 2xx, the response is returned, and the rest of the body goes on being
  sent while you read it. If it isn't, `write` is cancelled, as the server has said no.
- **Redirects aren't followed**, and it's never sent twice: the body can't be made again.

**Errors:** those of `open`. And when `write` returns an `Err`, or sends more or less than `length`,
`HttpError::InvalidRequest` with what was wrong: the connection is closed where the body had got to, so the server can't take
part of it for the whole.

```duckstruct
use http::{ Server, Client, Sender, Request, text }
use net::{ listen }

let listener = listen("127.0.0.1:0").await?
let serving = Server {}
  .post("/ducks", f(req: Request) = text(201, "${req.body.length()} bytes"))
  .listen_on(listener)

let client = Client { base: "http://" + listener.address() }
f ducks(out: Sender) = for i in 0..1000 |0| |sent| sent + out.send("duck ${i}\n").await?
with let res = (client.upload("POST", "/ducks", ducks, content_type = "text/plain").await?) {
  print("${res.status} ${res.read_all().await?.to_text_lossy()}")   // 201 8890 bytes
}
listener.close()
```

A file, with [`Sender.send_file`](#sendersend_file):

```duckstruct nocheck
with let file = open("ducks.tar").await? {
  let length = file.size().await?
  with let res = (client.upload("PUT", "/ducks.tar", f(out: Sender) = out.send_file(file), length = length).await?) {
    print(res.status)
  }
}
```

#### `Client.with_header`

```duckstruct nocheck
f with_header(self, name: string, value: string): Client
```

Returns a new `Client` that sends one more header.

### `Cookie`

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

A cookie to set, for `with_cookie`. A browser keeps a cookie a response sets, and sends it
back with each request to the site. [`Request.cookie`](#requestcookie) reads one;
[`Response.with_cookie`](#responsewith_cookie) sets one, and
[`Response.clear_cookie`](#responseclear_cookie) tells the browser to drop it.

- A value can be any text: it's percent-encoded in the header and decoded when read, so a
  `;`, a space or a line break in it can't end it or start another header. Quotes around a
  value sent are taken off.
- `same_site` decides whether the browser sends the cookie with requests another site
  starts: with `"Lax"` only when following a link here, with `"Strict"` never, with
  `"None"` always, which browsers allow only with `secure`. `"Lax"` keeps another site's
  forms from posting as your logged-in user.
- Turn `secure` on for a site served over HTTPS. It's off by default so that a server on
  `http://localhost` works.

A cookie comes back as the browser has it, and anyone can change what their browser has. To
know who's logged in, sign what's in it: see the guide
[Logging in with a signed cookie](../../../guide/http-login-cookie/).

**Stops the program**, with a message, when a cookie is set with a name that isn't an HTTP
token (letters, digits and ``!#$%&'*+-.^_`|~``), a `;` or a control character in its path or
domain, a `same_site` other than those three, or `"None"` without `secure`: they're written in
the code, not sent.

### `Event`

```duckstruct nocheck
pub struct Event {
  data: string,          // a line break in it is sent as another `data:` line
  event: string = "",    // the event's type
  id: string = "",
  retry: number = 0,     // how long a browser should wait before connecting again, in milliseconds
}
```

A server-sent event. [`Sender.event`](#senderevent) sends one, as the format says: `event`,
`id` and `retry` are sent only if they're set. One [read](#responsestreamnext_event) has `""`
and 0 for those that weren't sent.

### `FormError`

```duckstruct nocheck
pub struct FormError { reason: string }
```

Why a request's body couldn't be read as a form. [`Request.form`](#requestform) and
[`Request.multipart`](#requestmultipart) return it. It implements [`Error`](../prelude/#error), and its
`message()` is `reason`, which says which of these it was:

- `the body isn't application/x-www-form-urlencoded: ` (or `multipart/form-data: `), then
  `it has no content-type`, `its content-type is ...`, or why the content type doesn't parse;
- `the form: ` and why it isn't UTF-8;
- `the multipart body's content-type has no boundary`;
- ``the multipart body has no `--boundary` line``, or ``doesn't end with `--boundary--` ``;
- a part that has no `content-disposition`, isn't `form-data`, has no `name`, has headers that
  don't end or a header with no name, or a delimiter with more on its line.

### `HttpError`

```duckstruct nocheck
enum HttpError {
  Network { error: NetError },                   // couldn't connect or trust it, timed out
  InvalidUrl { url: string },
  InvalidRequest { problem: string },            // a line break in a header, say
  BadResponse { url: string, problem: string },  // what came back isn't HTTP/1.1
  TooLarge { url: string },                      // more than `max_body`
  TooManyRedirects { url: string },              // more than `follow_redirects`, the last from `url`
  File { error: FileError },                     // a download couldn't write its file
  Proxy { proxy: string, problem: string },      // the proxy wouldn't, or can't be used
}
```

Why a client's request failed. A program that uses `http` has `HttpError` without importing
it, and [`NetError`](../net/#neterror) and [`FileError`](../file/#fileerror) with it. Like
them, `HttpError` implements [`Error`](../prelude/#error). Its `message()` is:

| Variant | `message()` |
| --- | --- |
| `Network`, `File` | the error's own message |
| `InvalidUrl` | `not an http:// or https:// URL: ` and the URL |
| `InvalidRequest` | the problem |
| `BadResponse` | `bad response from `, the URL, `: ` and the problem |
| `TooLarge` | `the response is too large: ` and the URL |
| `TooManyRedirects` | `too many redirects, the last from ` and the URL |
| `Proxy` | `the proxy `, its URL without its user and password, `: ` and the problem |

A request that took longer than `timeout` is a `NetError::TimedOut`:

```duckstruct
use http::{ Client }
use net::{ listen }

// It takes connections, but never answers them.
let silent = listen("127.0.0.1:0").await?

let hasty = Client { timeout: 100 }
match hasty.get("http://" + silent.address()).await {
  Result::Ok(value) => print(value.status),
  Result::Err(HttpError::Network { error: NetError::TimedOut { address } }) => print("too slow"),
  Result::Err(error) => print(error.message()),
}   // too slow
silent.close()
```

### `OnThreads`

```duckstruct nocheck
pub struct OnThreads {
  server: Server,
  count: i32,   // how many threads answer
}
```

A server that answers on several threads. [`Server.threads`](#serverthreads) returns one, once the server has its routes. It has
[`listen`](#serverlisten), [`listen_tls`](#serverlisten_tls) and [`listen_on`](#serverlisten_on), which are as a
`Server`'s.

### `Pair`

```duckstruct nocheck
pub struct Pair { name: string, value: string }
```

A header's name and value, or a query parameter's. It's the [`url`](../url/#pair) module's
`Pair`, and comes with `http`, so a program that uses it can write `Pair` without importing
it.

### `Part`

```duckstruct nocheck
pub struct Part {
  name: string,                // the field's name
  filename: Option<string>,    // the file's name, if it's a file; `Some("")` when none was chosen
  content_type: string,        // the part's media type: `text/plain` if it says none
  headers: [Pair],             // the part's own headers, as sent
  body: bytes,                 // as sent: a file's bytes, or a field's value
}
```

A part of a `multipart/form-data` body. [`Request.multipart`](#requestmultipart) returns one
for each field of a form, a file or not.

#### `Part.text`

```duckstruct nocheck
f text(self): Result<string, TextError>
```

Returns the part's body as text.

**Errors:** a [`TextError`](../prelude/#texterror) when the body isn't UTF-8.

### `Proxy`

```duckstruct nocheck
pub enum Proxy {
  Environment,          // the one the environment says, if it says one
  Off,                  // none
  At { url: string },   // this one, whatever the environment says
}
```

The proxy a client's requests go through. It's a [`Client`](#client)'s `proxy`: see
[Proxies](#proxies).

### `Request`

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
  received: f64 = 0.0,  // when the server started reading it, as `time::monotonic()` returns
}
```

A request a server got. A handler and a middleware are given one; a test can make one by
hand, and pass it to [`Server.handler`](#serverhandler).

`received` is when the server started reading the request, as
[`time::monotonic()`](../time/#monotonic) returns, so an access log can say how long each
took: `monotonic() - req.received`. It's `0` in a `Request` made by hand.

#### `Request.cookie`

```duckstruct nocheck
f cookie(self, name: string): Option<string>
```

Returns the value of the cookie of that name the browser sent, decoded (see
[`Cookie`](#cookie)).

```duckstruct
use http::{ Request, Pair }

let req = Request {
  method: "GET", target: "/", path: "/", query: [], body: b"", params: [], remote: "",
  headers: [Pair { name: "cookie", value: "theme=dark; lang=en" }],
}
print(req.cookie("lang"))            // Option::Some("en")
print(req.cookies().length())        // 2
```

#### `Request.cookies`

```duckstruct nocheck
f cookies(self): [Pair]
```

Returns every cookie the browser sent, in order.

#### `Request.form`

```duckstruct nocheck
f form(self): Result<[Pair], FormError>
```

Returns the names and values of the fields an HTML form sent in the body, decoded, in order.

The body is `application/x-www-form-urlencoded`, as a form without a file sends it, read as
[`url::parse_query`](../url/#parse_query) reads a query (`+` is a space). A name sent without
`=` has the value `""`. See [Forms](#forms) for an example.

**Errors:** a [`FormError`](#formerror) when the `content-type` is another (or there's none),
or the body isn't UTF-8.

#### `Request.header`

```duckstruct nocheck
f header(self, name: string): Option<string>
```

Returns the header's value, the first if it's repeated. Names are matched without regard to
case.

#### `Request.header_values`

```duckstruct nocheck
f header_values(self, name: string): [string]
```

Returns the value of every header of that name, in the order sent.

#### `Request.multipart`

```duckstruct nocheck
f multipart(self): Result<[Part], FormError>
```

Returns the parts of a `multipart/form-data` body, in order: what a form with a file
(`enctype="multipart/form-data"`) sends, one [`Part`](#part) per field. See [Forms](#forms) for
an example.

**Errors:** a [`FormError`](#formerror) when the `content-type` is another (or there's none),
or the body doesn't parse: no `boundary`, no closing `--boundary--`, or a part without a
`form-data` disposition and a `name`.

#### `Request.param`

```duckstruct nocheck
f param(self, name: string): string
```

Returns a route parameter, or `""` if the route has none of that name. `:name` in a route's
path is read with `req.param("name")`, and a `*` at its end with `req.param("*")`: see
[Routes](#routes).

#### `Request.query_value`

```duckstruct nocheck
f query_value(self, name: string): Option<string>
```

Returns a query parameter's value, the first if it's repeated.

#### `Request.text`

```duckstruct nocheck
f text(self): Result<string, TextError>
```

Returns the body as text.

**Errors:** a [`TextError`](../prelude/#texterror) when the body isn't UTF-8.

### `Response`

```duckstruct nocheck
pub struct Response {
  status: number,
  headers: [Pair],
  body: bytes,
  streams: [Streamed] = [],   // for a body sent over time, by `stream`: leave it out
}
```

A response: what a handler returns, and what a client gets back. [`text`](#text),
[`html`](#html), [`json`](#json), [`send`](#send) and [`redirect`](#redirect) make one, and its
methods return a copy with a header or a cookie more.

The server adds `content-length`, and `connection: close` when the connection is closing. It
leaves out any `content-length`, `transfer-encoding` or `connection` a response already has,
so a handler can return a [`Client`](#client)'s response as its own. Only an answer to `HEAD`
with no body keeps its `content-length`.

A response with a line break in a header's value, or a name that can't be a header's, isn't
sent: the client gets `500 Internal Server Error`, and stderr says which header it was.
Otherwise text from a request, such as where to redirect to, could add headers of its own.

#### `Response.clear_cookie`

```duckstruct nocheck
f clear_cookie(self, name: string, path: string = "/", domain: string = ""): Response
```

Returns the response with a `set-cookie` header telling the browser to drop the cookie of that
name. It has to be given the path and domain the cookie was set with. See
[`with_cookie`](#responsewith_cookie) for an example.

#### `Response.header`

```duckstruct nocheck
f header(self, name: string): Option<string>
```

Returns the header's value, the first if it's repeated. Names are matched without regard to
case.

#### `Response.header_values`

```duckstruct nocheck
f header_values(self, name: string): [string]
```

Returns the value of every header of that name, in order.

#### `Response.set_header`

```duckstruct nocheck
f set_header(self, name: string, value: string): Response
```

Returns the response with this header in place of any of that name. Use it for a header there
should be only one of, such as a `content-type` other than the one `text` sets; see
[`with_header`](#responsewith_header).

#### `Response.text`

```duckstruct nocheck
f text(self): Result<string, TextError>
```

Returns the body as text.

**Errors:** a [`TextError`](../prelude/#texterror) when the body isn't UTF-8.

#### `Response.with_cookie`

```duckstruct nocheck
f with_cookie(self, c: Cookie): Response
```

Returns the response with a `set-cookie` header for `c`, beside any others.

**Stops the program** for a cookie that can't be set: see [`Cookie`](#cookie).

```duckstruct
use http::{ text, Cookie }

let res = text(200, "saved")
  .with_cookie(Cookie { name: "theme", value: "dark", max_age: 31536000 })
  .clear_cookie("old")
for v in res.header_values("set-cookie") print(v)
// theme=dark; Path=/; Max-Age=31536000; HttpOnly; SameSite=Lax
// old=; Path=/; Max-Age=0; HttpOnly; SameSite=Lax
```

#### `Response.with_header`

```duckstruct nocheck
f with_header(self, name: string, value: string): Response
```

Returns the response with one more header, even if it already has some of that name.

A header's name can be sent more than once, as `set-cookie` is for each cookie
([`with_cookie`](#responsewith_cookie) adds those). Add those with `with_header`, and use
[`set_header`](#responseset_header) for one there should be only one of:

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

### `ResponseStream`

```duckstruct nocheck
pub struct ResponseStream { status: number, headers: [Pair], url: string, conn: Connection }
```

A response whose body is read as it arrives. [`Client.open`](#clientopen) returns one. Its
`status` and `headers` are a [`Response`](#response)'s.

Each read returns a task of a `Result` with an [`HttpError`](#httperror). The reads take the
body alone, however it's sent: by its `content-length`, in chunks, which they put back
together, or up to the end of the connection.

**Errors:** `HttpError::BadResponse` for a body that ends before its length says, or chunks
that don't parse.

#### `ResponseStream.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the connection. `with let` does it when its block ends.

#### `ResponseStream.header`

```duckstruct nocheck
f header(self, name: string): Option<string>
```

Returns the header's value, as [`Response.header`](#responseheader) does.

#### `ResponseStream.header_values`

```duckstruct nocheck
f header_values(self, name: string): [string]
```

Returns the value of every header of that name, as
[`Response.header_values`](#responseheader_values) does.

#### `ResponseStream.next_event`

```duckstruct nocheck
f next_event(self): Task<Result<Option<Event>, HttpError>>
```

Returns the next server-sent [`Event`](#event), or `None` at the end of the body.

It reads the
[server-sent events](https://html.spec.whatwg.org/multipage/server-sent-events.html#parsing-an-event-stream)
format: an event's `data` lines are joined with line breaks, comments are passed over, and an
event with no `data` isn't one. Its `event` and `id` are `""`, and its `retry` 0, when they
weren't sent. See [`Client.open`](#clientopen) for an example.

#### `ResponseStream.read`

```duckstruct nocheck
f read(self): Task<Result<Option<bytes>, HttpError>>
```

Returns what has arrived of the body, or `None` at its end.

#### `ResponseStream.read_all`

```duckstruct nocheck
f read_all(self): Task<Result<bytes, HttpError>>
```

Returns the rest of the body.

#### `ResponseStream.read_line`

```duckstruct nocheck
f read_line(self): Task<Result<Option<string>, HttpError>>
```

Returns the next line without its line break (`\n` or `\r\n`), or `None` at the end.

### `Sender`

```duckstruct nocheck
pub struct Sender { conn: Connection }
```

What a streamed body is sent through, a piece at a time. [`stream`](#stream),
[`events`](#events) and [`Client.upload`](#clientupload) pass one to their `write`.

#### `Sender.event`

```duckstruct nocheck
f event(self, e: Event): Task<Result<number, NetError>>
```

Sends a server-sent [`Event`](#event) at once.

It's written as the format says: a line break in `data` is another `data:` line, and `event`,
`id` and `retry` are sent only if they're set. A comment, which a browser passes over, is
`out.send(": ping\n\n")`: one now and then keeps a connection that's otherwise quiet from being
closed by something in between.

#### `Sender.send`

```duckstruct nocheck
f send(self, text: string): Task<Result<number, NetError>>
```

Sends `text` at once, and returns how many bytes it was.

**Errors:** a [`NetError`](../net/#neterror) once the client has gone.

#### `Sender.send_bytes`

```duckstruct nocheck
f send_bytes(self, data: bytes): Task<Result<number, NetError>>
```

Sends `data` at once, as [`send`](#sendersend) does text.

#### `Sender.send_file`

```duckstruct nocheck
f send_file(self, file: File): Task<Result<number, HttpError>>
```

Sends the rest of an open [`File`](../file/#file), from its cursor, and returns how many bytes that was.

It's read a piece at a time, so the file can be any size.

**Errors:** `HttpError::File` when it can't be read, and `HttpError::Network` once the other side has gone.

### `Server`

```duckstruct nocheck
pub struct Server {
  routes: [Route] = [],          // added with `route`, `get`, `post`, ...
  stages: [f(Request): Request | Response | Task<Request | Response> | Result<Request | Response, Error> | Task<Result<Request | Response, Error>>] = [],   // added with `middleware`
  limits: Timeouts = Timeouts {},   // set with `timeouts`
  finishers: [f(Request, Response): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>] = [],   // added with `after`
  max_body: number = 1048576,    // the most bytes a request's body may have; 0 is no limit
}
```

A server: its routes, its middleware and its limits. `Server {}` is a server with nothing set:
each of its fields has a [default](../../core-types/#default-values), so it has no routes and
no middleware, and every request is a 404.

Each method returns a new `Server`, so one is built by chaining, and building one never
changes another. Of the fields, only `max_body` is given when it's built: `Server { max_body: n }`
takes request bodies of up to `n` bytes (1 MiB if it isn't given), answering a larger one,
however it's sent, with `413`.

#### `Server.after`

```duckstruct nocheck
f after(self, finish: f(Request, Response): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>): Server
```

Returns the server with `finish` run on every response on its way out, before the ones added
before it.

It's for adding headers to every answer, logging each request, or changing the server's own
pages. `finish` is given the `Request` and the `Response`, and returns the response to send,
changed or not. Like a handler, it can wait and can fail.

- **Every answer goes through it:** a route's, the router's 404 and 405, a middleware's own
  (such as one answering a CORS preflight `OPTIONS`), and the 500 for an `Err`, whose message
  is on stderr before the middleware after sees the 500.
- **The last added runs first,** as if each wrapped the ones added after it. So a logger added
  first sees the final response.
- **An `Err` from one is a 500** too, and the ones added before it still get it.
- **It gets the request as it arrived,** not as middleware before the handler changed it.
- **The server's own answers to a broken or slow request don't go through it:** a 400, 408 or
  431 for a request it couldn't read, and the 503 when `handler` [time](#timeouts) runs out.
  It counts toward that time.
- **A [streamed](#streaming-a-response) response** reaches it before any of the body is sent.

With middleware after, [`handler`](#serverhandler) is always `Ok`: an `Err` has already become
a 500. The guide [Middleware in an HTTP server](../../../guide/http-middleware/) uses it for
CORS headers and an access log.

```duckstruct
use http::{ Server, text, Request, Response }

// CORS and security headers on every answer.
f headers(req: Request, res: Response): Response =
  res.set_header("access-control-allow-origin", "*").set_header("x-content-type-options", "nosniff")

let server = Server {}
  .get("/", f(req: Request) = text(200, "quack"))
  .after(headers)

f ask(path: string) {
  let req = Request { method: "GET", target: path, path, query: [], headers: [], body: b"", params: [], remote: "test" }
  match server.handler()(req).await {
    Result::Ok(value) => print(value.header("access-control-allow-origin")),
    Result::Err(error) => print(error.message()),
  }
}
ask("/").await         // Option::Some("*")
ask("/nowhere").await  // Option::Some("*")
```

#### `Server.delete`

```duckstruct nocheck
f delete(
  self,
  path: string,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
): Server
```

Returns the server with a route for `DELETE` requests to `path`. It's
`s.route("DELETE", path, handle)`.

#### `Server.get`

```duckstruct nocheck
f get(
  self,
  path: string,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
): Server
```

Returns the server with a route for `GET` requests to `path`. It's
`s.route("GET", path, handle)`, and answers `HEAD` too: see [Routes](#routes).

#### `Server.handler`

```duckstruct nocheck
f handler(self): f(Request): Task<Result<Response, Error>>
```

Returns the server as one handler: its middleware, then its routing, then its middleware after.

Call it with a request to test a server without a socket, or pass it to [`serve`](#serve). It
has no [limits](#timeouts). See [Handlers](#handlers) for an example.

#### `Server.listen`

```duckstruct nocheck
f listen(self, address: string): Task<Result<number, NetError>>
```

Listens on `address` and serves requests until listening fails.

**Errors:** a [`NetError`](../net/#neterror) when it can't listen on `address`, or accepting
fails.

#### `Server.listen_on`

```duckstruct nocheck
f listen_on(self, listener: Listener): Task<Result<number, NetError>>
```

Serves requests on a [`Listener`](../net/#listener) already made, until accepting fails. Listen
on port `0`, then read the port it got from `address()`, as the example at the
[top of the page](#index) does.

#### `Server.listen_tls`

```duckstruct nocheck
f listen_tls(self, address: string, cert: bytes, key: bytes): Task<Result<number, NetError>>
```

Listens on `address` and serves requests over HTTPS until listening fails.

`cert` is the certificate, PEM, with any intermediate certificates after it, and `key` its
private key, PEM and not encrypted: see [`net`'s `listen_tls`](../net/#listen_tls) for the
kinds of key and how TLS is set up. Requests and responses are as over plain HTTP: keep-alive,
streamed responses and the [timeouts](#timeouts) all work the same, and the `idle` timeout also
covers a client's handshake. To listen first and serve after, pass a listener from `listen_tls`
to [`listen_on`](#serverlisten_on).

```duckstruct nocheck
use http::{ Server, Request, text }
use file::{ read_bytes }

let cert = read_bytes("cert.pem").await?
let key = read_bytes("key.pem").await?
Server {}.get("/", f(req: Request) = text(200, "hi")).listen_tls("0.0.0.0:8443", cert, key).await?
```

For a certificate of your own while trying it out, `openssl` makes one, and
[`Client`](#client) trusts it with `SSL_CERT_FILE`:

```bash
openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes -days 30 -subj /CN=localhost -addext subjectAltName=DNS:localhost -keyout key.pem -out cert.pem
```

**Errors:** a [`NetError`](../net/#neterror) when it can't listen on `address`,
`NetError::BadCertificate` when the certificate or key can't be used, or when accepting fails.

#### `Server.middleware`

```duckstruct nocheck
f middleware(self, stage: f(Request): Request | Response | Task<Request | Response> | Result<Request | Response, Error> | Task<Result<Request | Response, Error>>): Server
```

Returns the server with `stage` run on every request before the routes, after the middleware
added before it.

`stage` returns either the request to pass on, changed or not, or a `Response`, which answers
the request: the middleware after it and the routes don't run. Like a handler, it can wait and
can fail, and an `Err` from it is a 500. Its error must implement `Error`, as a handler's must.
The middleware runs in the order added, each given the request the one before passed on.

A middleware doesn't see the response. For that, use [`after`](#serverafter). The guide
[Middleware in an HTTP server](../../../guide/http-middleware/) puts several together.

```duckstruct
use http::{ Server, text, Request, Pair }

// Answers `/admin` itself unless the request says who's asking.
f signed_in(req: Request) =
  if !req.path.starts_with("/admin") { req }
  else match req.header("authorization") {
    Option::Some(value) => req,
    Option::None => text(401, "sign in"),
  }

let server = Server {}
  .middleware(signed_in)
  .get("/admin", f(req: Request) = text(200, "welcome"))

f status(headers: [Pair]) {
  let req = Request { method: "GET", target: "/admin", path: "/admin", query: [], headers, body: b"", params: [], remote: "test" }
  match server.handler()(req).await {
    Result::Ok(value) => print(value.status),
    Result::Err(error) => print(error.message()),
  }
}
status([]).await                                                // 401
status([Pair { name: "Authorization", value: "duck" }]).await   // 200
```

#### `Server.patch`

```duckstruct nocheck
f patch(
  self,
  path: string,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
): Server
```

Returns the server with a route for `PATCH` requests to `path`. It's
`s.route("PATCH", path, handle)`.

#### `Server.post`

```duckstruct nocheck
f post(
  self,
  path: string,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
): Server
```

Returns the server with a route for `POST` requests to `path`. It's
`s.route("POST", path, handle)`.

#### `Server.put`

```duckstruct nocheck
f put(
  self,
  path: string,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
): Server
```

Returns the server with a route for `PUT` requests to `path`. It's
`s.route("PUT", path, handle)`.

#### `Server.route`

```duckstruct nocheck
f route(
  self,
  method: string,
  path: string,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
): Server
```

Returns the server with a route for any method. `method` is matched in capitals, and `handle`
is a [handler](#handlers). See [Routes](#routes) for how paths are matched.

#### `Server.threads`

```duckstruct nocheck
f threads(self, count: i32 = 0): OnThreads
```

Returns the server answering on `count` threads, or on one for each [processor](../thread/#processors). It's the last
thing to add, before `listen`, `listen_tls` or `listen_on`.

- **A connection stays on one thread**, with all its requests. A new one goes to the thread that has fewest. The
  program's own thread only accepts them, and is free for the rest of what the program does.
- **What handlers capture is shared** by the threads, so it has to be something that can be: see
  [What a thread can use](../thread/#what-a-thread-can-use). For a value that changes, use a
  [`Shared`](../thread/#shared-1).
- **A database or a connection can't be shared**, and is an error when compiling. Start the threads yourself instead,
  each with its own, and one listener for all: see [A database for each thread](#a-database-for-each-thread).
- **A handler that computes** holds up only the requests on its own thread. It can still hand work to
  [`thread`](../thread/#thread).
- **When listening ends**, the connections there are go on until they're done, as with one thread.

```duckstruct
use http::{ Client, Request, Server, text }
use net::{ listen }
use thread::{ shared, Shared }

let visits: Shared<i32> = shared(0)
let server = Server {}
  .get("/", f(req: Request) = text(200, "visit ${visits.change(f(n) = (n + 1, n + 1))}"))

let listener = listen("127.0.0.1:0").await?
let serving = server.threads(4).listen_on(listener)

let client = Client { base: "http://" + listener.address() }
print(client.get("/").await?.text()?)   // visit 1
print(client.get("/").await?.text()?)   // visit 2
listener.close()
```

#### `Server.timeouts`

```duckstruct nocheck
f timeouts(self, limits: Timeouts): Server
```

Returns the server with [limits](#timeouts) of your own on how long it waits for a client, and
for its handlers. A limit left out of `Timeouts { ... }` keeps its default.

```duckstruct
use http::{ Server, text, Request, Timeouts }

let server = Server {}
  .timeouts(Timeouts { idle: 5000 })
  .get("/", f(req: Request) = text(200, "quack"))
```

### `Timeouts`

```duckstruct nocheck
pub struct Timeouts {
  idle: number = 60000,       // for a connection's next request: its first line
  request: number = 30000,    // for the rest of the request, however steadily it's arriving
  response: number = 30000,   // for the client to take more of a response
  handler: number = 0,        // for the program's own answer, middleware included
}
```

How long a server waits for a client, and for its own handlers, in milliseconds. The server
doesn't wait for a client for ever, nor for your own code if you say so. `0` is no limit.
[`Server.timeouts`](#servertimeouts) sets them; [`serve`](#serve) and [`serve_on`](#serve_on)
use the defaults.

| Limit | Default | How long the server waits | What happens then |
|---|---|---|---|
| `idle` | `60000` | for a connection's next request: its whole first line | the connection is closed |
| `request` | `30000` | for the rest of the request, in all: sending it slowly doesn't extend it | `408 Request Timeout`, and the connection is closed |
| `response` | `30000` | for the client to take more of the response: a long download is fine while it keeps moving | the connection is closed |
| `handler` | `0`: no limit | for your own answer: the middleware, the handler and the middleware after together, and a [streamed body](#streaming-a-response) | they're cancelled, and it's `503 Service Unavailable`, and the connection is closed (a streamed body is cut short) |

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
[`Server.handler`](#serverhandler), the server as a function, has no limits.

## Notes

### Handlers

A handler is a function of a `Request` that returns any of:

- `Response`
- `Task<Response>`, when it awaits something
- `Result<Response, E>`, when it uses `?`
- `Task<Result<Response, E>>`, both

`E` is whatever the handler's `?`s return, and it must implement
[`Error`](../prelude/#error), as `FileError`, `JsonError` and `NetError` do: the server
writes its message. A handler that fails with a plain string is an error where it's
added to the server.

So a handler can read a file, or fail, like any other function. An `Err` that comes out
of a handler is answered with `500 Internal Server Error`, and its message is written to
stderr with the request's method and path; the client gets no detail. `Err` is for what
the handler didn't plan for: one that means to answer 404 returns `text(404, ...)`.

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
  Result::Ok(value) => print(value.status),
  Result::Err(error) => print("error: " + error.message()),   // error: file not found: notes/today.txt
}
```

### Routes

How [`Server.route`](#serverroute), [`get`](#serverget), [`post`](#serverpost),
[`put`](#serverput), [`patch`](#serverpatch) and [`delete`](#serverdelete) match a request:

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
    Result::Ok(value) => print(method + " " + path + ": " + value.status + " " + value.body.to_text_lossy()),
    Result::Err(error) => print(error.message()),
  }
}
status("GET", "/users/7").await        // GET /users/7: 200 user 7
status("GET", "/files/a/b.txt").await  // GET /files/a/b.txt: 200 file a/b.txt
status("DELETE", "/users").await       // DELETE /users: 405 Method Not Allowed
status("GET", "/nowhere").await        // GET /nowhere: 404 Not Found
```

### Forms

An HTML form sends its fields in the body. Without a file, they're
`application/x-www-form-urlencoded`, which [`Request.form`](#requestform) reads. A form with a
file (`enctype="multipart/form-data"`) sends each field as a part, which
[`Request.multipart`](#requestmultipart) reads. Each returns a [`FormError`](#formerror) if the
body isn't what it reads.

A form's whole body is read before the handler runs, so the server's `max_body` must allow
for the files it takes.

```duckstruct
use http::{ Server, Client, text, Request, Response }
use net::{ listen }

let upload = f (req: Request): Response = match req.multipart() {
  Result::Ok(value) => {
    let files = value.length()
    text(200, "got ${files} parts, the first named ${value[0].name}")
  },
  Result::Err(error) => text(400, error.message()),
}
let login = f (req: Request): Response = match req.form() {
  Result::Ok(value) => text(200, "fields: " + (for p in value { p.name }).join(", ")),
  Result::Err(error) => text(400, error.message()),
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

### A database for each thread

A database, like a connection, belongs to the thread that opened it, so a [server on threads](#serverthreads) can't have handlers that
use one. Give each thread a server and a database of its own, and all of them the same
[`Listener`](../net/#listener):

```duckstruct nocheck
use http::{ json, Request, Server }
use net::{ listen, Listener }
use sqlite::{ open, Db }
use thread::{ processors, thread }

f api(db: Db): Server = Server {}
  .get("/count", f(req: Request) = json(200, db.query("select id from notes", [])?.length()))

f serve(listener: Listener): Task<Result<number, Error>> = with let db = open("notes.db")? {
  api(db).listen_on(listener).await?
}

let listener = listen("127.0.0.1:8080").await?
let servers = for i in 0..processors() { thread(f(stop) = serve(listener).await) }
for s in servers { s.await? }
```

Whichever thread is first takes each connection, so they aren't spread as evenly as `threads` does.

### Streaming a response

A body made by [`stream`](#stream) or [`events`](#events):

- **It's sent chunked** (`transfer-encoding: chunked`), with no `content-length`, and the
  connection is closed after it.
- **`write` starts at once**, when `stream` is called, and what it sends waits to go until the
  status and headers have. So it can't change them. An `Err` it returns is written to stderr,
  and the body ends there.
- **When the client goes**, such as a browser leaving the page, `write` is cancelled, as
  [`time::within`](../time/#what-cancelling-does) cancels a task: it stops at its next `await`,
  what it opened with `with let` is closed, and the tasks it started stop too. So work done only
  for that client stops with it. A `send` after the client has gone fails.
- **The `handler` timeout** (see [`Timeouts`](#timeouts)) is for all of it, the handler and the
  body together, counted from when the request was read. A stream that should stay open
  for long needs a server whose `handler` is 0, as it is unless you set it. Once the time is
  up, `write` is cancelled and the connection closed, so the client sees a body that ends in
  the middle. The `response` timeout is for each piece, as for any response.
- **A `HEAD`** gets the status and headers, and `write` is cancelled.
- **Middleware after the handler** gets the response before any of the body is sent, and can
  add headers with `with_header` and `set_header`. If it returns another response in its
  place, or the response can't be sent (a 500 for a header with a line break), `write` is
  cancelled.
- **A stream a handler makes and doesn't return**, as when a `?` after `stream` fails, isn't
  the server's to know of: its `write` waits once it has sent as much as can wait to go (64 KiB
  on Linux), so call `stream` last.

The guide [Streaming over HTTP](../../../guide/http-streaming/) sends progress and events from
a server and reads them in a client.

### The protocol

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

### Sending requests

How a [`Client`](#client) sends each request:

**URLs** start with `https://` or `http://`, or with `/` when the client has a `base`. A URL is
sent as written, and a space or a character outside ASCII in it is an error, so pass any text
you put in one through the [`url`](../url/) module's [`url::encode`](../url/#encode), or build
the query with [`url::encode_query`](../url/#encode_query):

```duckstruct
use url

print("/search?q=" + url::encode("bread & butter"))   // /search?q=bread%20%26%20butter
print("/search?" + url::encode_query([Pair { name: "q", value: "bread & butter" }]))   // /search?q=bread+%26+butter
```

**Headers.** The client sends `host` and `content-length` itself. A `host` or `content-type`
header of your own is sent instead of the client's, but ones that say how the message is sent
(`content-length`, `transfer-encoding`, `connection`) are left out.

**Over `https://`,** the connection uses TLS 1.2 or 1.3, and the server must prove it's the
host in the URL with a certificate from an authority the system trusts. If it can't, the
request isn't sent, and the error says why, such as
`can't trust example.com: its certificate has expired`. This can't be turned off.

```duckstruct
use http::{ Client }

let github = Client { base: "https://api.github.com" }.with_header("user-agent", "ducks")
match github.get("/zen").await {
  Result::Ok(value) => print(value.status),
  Result::Err(error) => print(error.message()),
}
```

The trusted certificates are the system's own. A small container image may have none: install
its `ca-certificates` package. To trust others instead, such as your own test server's, set
the environment variable `SSL_CERT_FILE` to a file of them in PEM form. On macOS,
certificates you added to the keychain aren't used.

The first program you build that uses `Client` takes a few seconds longer, while `ds`
compiles the TLS library it carries ([Mbed TLS](https://github.com/Mbed-TLS/mbedtls)).

**Through a proxy,** if the environment or the client's `proxy` says one: see
[Proxies](#proxies).

**Connections are used again.** Once a response is read, its connection is kept for the
program's next request to the same host and port, from any `Client`, which saves connecting
and, over `https://`, agreeing on keys. It's closed instead if the server asks for that, and
after 30 seconds without a request. Connections being kept don't keep a program running.

A server can close a kept connection just as a request is sent on it. The client then sends
the request again on a new one, but only if its method is safe to repeat (`GET`, `HEAD`,
`PUT`, `DELETE`, `OPTIONS`, `TRACE`). For a `POST` or `PATCH` you get the error, since the
server may already have acted on it.

**Requests can run at the same time**, each on a connection of its own:
`[client.get("/a"), client.get("/b")].await`.

**Bodies** are read whole, whether the server sends their length, sends them in chunks, or
closes the connection at the end. Over `https://`, a server that says neither and then
closes without ending TLS properly is `HttpError::BadResponse`, since part could be missing.

### Proxies

A [`Client`](#client) sends its requests through the proxy the environment says, as most programs do,
so that one works where a network only lets requests out through a proxy. A `proxy` of its own is used
instead:

```duckstruct nocheck
let direct = Client { proxy: Proxy::Off }
let office = Client { proxy: Proxy::At { url: "http://dot:quack@proxy.example.com:3128" } }
```

**What the environment says.** For an `https://` URL it's `https_proxy` or `HTTPS_PROXY`, and for an
`http://` one `http_proxy` or `HTTP_PROXY`; or if there's none, `all_proxy` or `ALL_PROXY`. The lowercase one
comes first, and one that's empty is as if it weren't set.

`no_proxy` or `NO_PROXY` lists the hosts to go straight to, with commas or spaces between them. Each is:

- a name, `example.com`, which is for the names under it too (`.example.com` and `*.example.com` mean
  the same);
- an IP address, `192.0.2.7`, or a range of them, `10.0.0.0/8`, for URLs that have an address;
- either of the first two with a port after it, for that port alone;
- `*`, for all.

This machine, as `localhost`, `127.0.0.1` or `[::1]`, is never sent to the environment's proxy.

`HTTP_PROXY` isn't used when `REQUEST_METHOD` is set, as in a program that a web server starts for a
request (CGI). There it's what the request's `Proxy` header said, so anyone could have the program's
requests sent to them.

**The proxy's URL** is `http://host:port`, or `host:port` alone, and may have a user and a password,
[encoded](../url/#encode) if they have characters such as `@`. An `https://` request goes through a tunnel
(`CONNECT`), so the proxy sees only the host's name, and the server's certificate is checked as it always
is. An `http://` one is sent to the proxy, which can read all of it. A proxy that isn't an `http://` one, such as
`socks5://`, is an `HttpError::Proxy`, rather than passed over.

[`websocket`](../websocket/) connects straight to its server.

### Redirects

With a [`Client`](#client)'s `follow_redirects` above `0`, a 301, 302, 303, 307 or 308
response with a `location` header is followed: the client sends the next request there, and
returns the response it ends at. One redirect more than `follow_redirects` allows is
`HttpError::TooManyRedirects`. One without a `location` is returned as it is.
[`Client.open`](#clientopen) never follows them.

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
  request's ended (`next`, `../up`), resolved as [`url::join`](../url/#join) does. Any
  other scheme is `HttpError::InvalidUrl`.
- **What's sent:** a 303 is followed with a `GET` (a `HEAD` stays one), and so is a 301 or
  302 to a `POST`. Those leave out the body and its `content-` headers. A 307 or 308 is the
  same request again, body and all.
- **To another place**, a different scheme, host or port, the client leaves out the headers
  that say who's asking: `authorization`, `cookie`, `proxy-authorization` and `host`.
- **One `timeout`** covers all the requests together.

## See also

- [Building a JSON API](../../../guide/json-api/): a small service built with `http`, step by
  step.
- [Middleware in an HTTP server](../../../guide/http-middleware/): logging, signing in, CORS
  headers and an access log, before and after the handler.
- [Logging in with a signed cookie](../../../guide/http-login-cookie/): keeping who's logged in
  in a cookie a browser can't change.
- [Streaming over HTTP](../../../guide/http-streaming/): sending a body over time, and reading
  one as it comes.
- [`net`](../net/): the TCP connections and listeners `http` is built on.
- [`url`](../url/): taking URLs apart, and reading and writing query strings.
- [`mime`](../mime/): content-type and accept headers.
- [`crypto`](../crypto/#signed-tokens): signed tokens, for cookies.
