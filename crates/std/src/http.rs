//! Standard library `http` module: HTTP/1.1 servers (see docs/design/http.md).
//!
//! Native only, as `net` is (docs/design/targets.md). Written in duckstruct over `net`,
//! with no built-ins of its own: a request is read from
//! a `Connection` line by line (`read_line`) and its body with `read_exact`, and a response
//! is written as one `bytes`. A handler is a function of a `Request` that gives a
//! `Response`, or a task of one, or a `Result` of one (or a task of that): `?` works in
//! it, and an `Err` is a 500.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = r#"
use net::{ listen, Listener, Connection, __limit_reads, __limit_writes, __read_line_within, __accept_patiently }
use json::{ stringify, Json }

// A header, or a query parameter: as sent, decoded.
pub struct Pair { name: string, value: string }

pub struct Request {
  method: string,
  // The path and query as sent, not decoded: what routes are matched against, a segment
  // at a time.
  target: string,
  path: string,
  query: [Pair],
  headers: [Pair],
  body: bytes,
  // The route's parameters (`:id`), which the router fills in.
  params: [Pair],
  remote: string,
}

pub struct Response { status: number, headers: [Pair], body: bytes }

trait RequestParts {
  f header(self, name: string);
  f query_value(self, name: string);
  f text(self);
  f param(self, name: string);
}

impl RequestParts for Request {
  // Header names are matched without regard to case, as HTTP says.
  f header(self, name: string): Option<string> = __lookup(self.headers, name.to_lowercase(), true)
  f query_value(self, name: string): Option<string> = __lookup(self.query, name, false)
  // The body as text: `Err` if it isn't UTF-8.
  f text(self) = self.body.to_text()
  // The route's parameter `name` (`:name`, or `*` for the rest of the path); "" if the
  // route has none of that name.
  f param(self, name: string): string = match __lookup(self.params, name, false) {
    Option::Some { value } => value,
    Option::None => "",
  }
}

trait ResponseParts {
  f with_header(self, name: string, value: string);
}

impl ResponseParts for Response {
  f with_header(self, name: string, value: string): Response =
    Response { status: self.status, headers: self.headers.push(Pair { name, value }), body: self.body }
}

pub f send(status: number, body: bytes, content_type: string): Response =
  Response { status, headers: [Pair { name: "content-type", value: content_type }], body }

pub f text(status: number, body: string): Response =
  send(status, body.to_bytes(), "text/plain; charset=utf-8")

pub f html(status: number, body: string): Response =
  send(status, body.to_bytes(), "text/html; charset=utf-8")

// `value` written with `json::stringify`.
pub f json(status: number, value: Json): Response =
  send(status, stringify(value).to_bytes(), "application/json")

// An empty response sending the client to `location` (301, 302, 303, 307 or 308).
pub f redirect(status: number, location: string): Response =
  Response { status, headers: [Pair { name: "location", value: location }], body: b"" }

// How long a server waits for a client, in milliseconds: 0 is no limit.
pub struct Timeouts {
  // For a connection's next request: its first line.
  idle: number,
  // For the rest of the request, however steadily it's arriving.
  request: number,
  // For the client to take more of a response.
  response: number,
}

f __default_timeouts(): Timeouts = Timeouts { idle: 60000, request: 30000, response: 30000 }

// Listens on `address` and serves each connection with `handle`, until listening fails.
pub f serve(
  address: string,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
) = {
  let listener = listen(address).await?
  serve_on(listener, handle).await?
}

// Serves each connection `listener` accepts with `handle`, each in a task of its own,
// until accepting fails (the listener is closed, say).
pub f serve_on(
  listener: Listener,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
) = {
  __serve_within(listener, handle, __default_timeouts()).await?
}

f __serve_within(
  listener: Listener,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  timeouts: Timeouts,
) = {
  let _ = __accept_patiently(listener)
  while true |0| |served| {
    let conn = listener.accept().await?
    let _ = __serve_connection(conn, handle, timeouts)
    served + 1
  }
}

f __lookup(pairs: [Pair], name: string, fold_case: boolean): Option<string> =
  for p in pairs |Option::None| |found| {
    let here = if fold_case { p.name.to_lowercase() } else { p.name }
    if here == name { break Option::Some { value: p.value } } else { found }
  }

// What reading a request gave: one, with whether to close the connection after answering
// it; the end of what the client sends; or a status to answer with before closing.
enum Read {
  Got { request: Request, close: boolean },
  End,
  Bad { status: number },
}

struct Head { headers: [Pair], size: number, status: number }

// The most a request's line and headers may take, and its body.
let HEAD_LIMIT = 16384
let BODY_LIMIT = 1048576

// A route: the method it answers, its path's segments (`:name` and a last `*` match
// any), and its handler.
struct Route {
  method: string,
  segments: [string],
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
}

// An app: its routes, tried in the order they were added, and its middleware, run on
// each request in the order added before routing.
pub struct App {
  routes: [Route],
  stages: [f(Request): Request | Response | Task<Request | Response> | Result<Request | Response, Error> | Task<Result<Request | Response, Error>>],
  limits: Timeouts,
}

// An app with no routes and no middleware: every request is a 404.
pub f app(): App = App { routes: [], stages: [], limits: __default_timeouts() }

trait Routing {
  f route(self, method: string, path: string, handle);
  f middleware(self, stage);
  f timeouts(self, limits: Timeouts);
  f get(self, path: string, handle);
  f post(self, path: string, handle);
  f put(self, path: string, handle);
  f patch(self, path: string, handle);
  f delete(self, path: string, handle);
  f handler(self);
  f listen(self, address: string);
  f listen_on(self, listener: Listener);
}

impl Routing for App {
  f route(
    self,
    method: string,
    path: string,
    handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  ): App = App {
    routes: self.routes.push(Route { method: method.to_uppercase(), segments: __segments(path), handle }),
    stages: self.stages,
    limits: self.limits,
  }
  // The app with `stage` run on each request after the middleware added before it. A
  // stage gives the request to pass on (changed or not), or a response to answer with,
  // which skips the rest; an `Err` is answered with a 500.
  f middleware(self, stage: f(Request): Request | Response | Task<Request | Response> | Result<Request | Response, Error> | Task<Result<Request | Response, Error>>): App =
    App { routes: self.routes, stages: self.stages.push(stage), limits: self.limits }
  // The app waiting for clients no longer than `limits`.
  f timeouts(self, limits: Timeouts): App = App { routes: self.routes, stages: self.stages, limits }
  f get(
    self,
    path: string,
    handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  ): App = self.route("GET", path, handle)
  f post(
    self,
    path: string,
    handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  ): App = self.route("POST", path, handle)
  f put(
    self,
    path: string,
    handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  ): App = self.route("PUT", path, handle)
  f patch(
    self,
    path: string,
    handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  ): App = self.route("PATCH", path, handle)
  f delete(
    self,
    path: string,
    handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  ): App = self.route("DELETE", path, handle)
  // The app as one handler: its middleware, then its routing, giving a task of a
  // `Result`. For tests, and for `serve`.
  f handler(self) = f (req: Request) = __run(self.routes, self.stages, req)
  // Listens on `address` and serves the app until listening fails.
  f listen(self, address: string) = {
    let listener = listen(address).await?
    __serve_within(listener, self.handler(), self.limits).await?
  }
  // Serves the app on a listener already made, until accepting fails.
  f listen_on(self, listener: Listener) = __serve_within(listener, self.handler(), self.limits)
}

// The middleware in order, each given the request the one before passed on, until one
// answers or fails; then, if none did, the routing.
f __run(routes: [Route], stages: [f(Request): Request | Response | Task<Request | Response> | Result<Request | Response, Error> | Task<Result<Request | Response, Error>>], req: Request): Task<Result<Response, Error>> = {
  let start = __as_step(req)?
  let last = for stage in stages |start| |state| match state {
    Request { method } => __as_step(stage(state).await)?,
    Response { status } => break state,
  }
  match last {
    Request { method } => __dispatch(routes, last).await?,
    Response { status } => last,
  }
}

// What a middleware gave, as a `Result` of the request it passes on or its response.
f __as_step(r): Result<Request | Response, Error> = match r {
  Request { method } => Result::Ok { value: r },
  Response { status } => Result::Ok { value: r },
  Result::Ok { value } => r,
  Result::Err { error } => r,
}

// A path's segments, without empty ones: `/a//b/` is `["a", "b"]`.
f __segments(path: string): [string] =
  for s in path.split("/") |[]| |acc| if s == "" { acc } else { acc.push(s) }

// What matching a route's segments against a path's gave.
struct Match { ok: boolean, params: [Pair] }

f __match(pattern: [string], path: [string]): Match = {
  let count = pattern.length()
  let star = count > 0 && pattern[count - 1] == "*"
  let fits = if star { path.length() >= count - 1 } else { path.length() == count }
  if !fits { Match { ok: false, params: [] } }
  else {
    for i in 0..count |Match { ok: true, params: [] }| |m, n| {
      let p = pattern[i]
      if p == "*" { break Match { ok: true, params: m.params.push(Pair { name: "*", value: __rest(path, i) }) } }
      else if p.starts_with(":") { Match { ok: true, params: m.params.push(Pair { name: p.slice(1), value: path[i] }) } }
      else if p == path[i] { m }
      else { break Match { ok: false, params: [] } }
    }
  }
}

// The path's segments from `from` on, joined with `/`.
f __rest(path: [string], from: number): string =
  for i in from..path.length() |""| |acc, n| if n == 0 { path[i] } else { acc + "/" + path[i] }

// Which route answers: its index, with its parameters, or -1 with the methods of the
// routes whose path matched.
struct Found { index: number, params: [Pair], allowed: [string] }

f __dispatch(routes: [Route], req: Request) = {
  // Matched a segment at a time, each decoded, so an encoded `/` (`%2F`) stays in its
  // segment.
  let at = req.target.index_of("?")
  let raw = if at < 0 { req.target } else { req.target.slice(0, at) }
  let path = for s in __segments(raw) |[]| |acc| acc.push(__decode(s, false))
  // A `GET` route answers `HEAD` too; the server leaves out the body.
  let method = if req.method == "HEAD" { "GET" } else { req.method }
  let found = for r in routes |Found { index: 0 - 1, params: [], allowed: [] }| |acc, i| {
    let m = __match(r.segments, path)
    if !m.ok { acc }
    else if r.method == method { break Found { index: i, params: m.params, allowed: acc.allowed } }
    else { Found { index: acc.index, params: acc.params, allowed: acc.allowed.push(r.method) } }
  }
  if found.index >= 0 {
    let routed = Request {
      method: req.method,
      target: req.target,
      path: req.path,
      query: req.query,
      headers: req.headers,
      body: req.body,
      params: found.params,
      remote: req.remote,
    }
    __as_result(routes[found.index].handle(routed).await)
  } else if found.allowed.length() == 0 {
    Result::Ok { value: text(404, "Not Found") }
  } else {
    Result::Ok { value: text(405, "Method Not Allowed").with_header("allow", __allowed(found.allowed)) }
  }
}

// A handler's value as a `Result`.
f __as_result(r) = match r {
  Response { status, headers, body } => Result::Ok { value: r },
  Result::Ok { value } => r,
  Result::Err { error } => r,
}

// The methods for an `Allow` header: each once, with `HEAD` after `GET`.
f __allowed(methods: [string]): string = {
  let unique = for m in methods |[]| |acc| {
    let seen = for s in acc |false| |found, k| if s == m { break true } else { found }
    if seen { acc } else if m == "GET" { acc.push("GET").push("HEAD") } else { acc.push(m) }
  }
  unique.join(", ")
}

f __serve_connection(
  conn: Connection,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  timeouts: Timeouts,
) = {
  let remote = conn.peer()
  let _ = __limit_writes(conn, timeouts.response)
  let answered = while true |0| |n| {
    match __read_request(conn, remote, timeouts).await {
      Read::Got { request, close } => {
        let res = __settle(handle(request).await, request)
        let wrote = conn.write(__response_bytes(res, close, request.method == "HEAD")).await
        let ok = match wrote { Result::Ok { value } => true, Result::Err { error } => false }
        if close || !ok { break n + 1 } else { n + 1 }
      },
      Read::Bad { status } => {
        let wrote = conn.write(__response_bytes(text(status, __reason(status)), true, false)).await
        break n
      },
      Read::End => break n,
    }
  }
  conn.close()
  answered
}

// A handler's value, as a response: an `Err` is a 500, its message on stderr with the
// request's method and path.
f __settle(r, req: Request) = match r {
  Response { status, headers, body } => r,
  Result::Ok { value } => value,
  Result::Err { error } => {
    let _ = __net_log("http: " + req.method + " " + req.path + ": " + error.message())
    text(500, "Internal Server Error")
  },
}

// A connection that sends no request in time is closed without an answer, as an idle one
// is; one that starts a request and doesn't finish it in time gets a 408.
f __read_request(conn: Connection, remote: string, timeouts: Timeouts): Task<Read> = {
  let _ = __limit_reads(conn, timeouts.idle)
  match __read_line_within(conn, HEAD_LIMIT).await {
    Result::Ok { value: Option::Some { value: line } } => {
      let _ = __limit_reads(conn, timeouts.request)
      let parts = line.split(" ")
      if parts.length() != 3 || !parts[2].starts_with("HTTP/1.") { Read::Bad { status: 400 } }
      else {
        let head = __read_headers(conn, line.length() + 2).await
        if head.status != 200 { Read::Bad { status: head.status } }
        else { __read_body(conn, parts[0], parts[1], parts[2], head.headers, remote).await }
      }
    },
    Result::Err { error: NetError::Failed { address, code } } => if code == "EMSGSIZE" { Read::Bad { status: 431 } } else { Read::End },
    _ => Read::End,
  }
}

f __read_headers(conn: Connection, size: number): Task<Head> = {
  let head = for i in 0..101 |Head { headers: [], size, status: 0 }| |acc, n| {
    // What's left for the line, and at least one byte: 0 would be no limit.
    let left = if acc.size < HEAD_LIMIT { HEAD_LIMIT - acc.size } else { 1 }
    match __read_line_within(conn, left).await {
      Result::Ok { value: Option::Some { value: h } } => {
        if h == "" { break Head { headers: acc.headers, size: acc.size, status: 200 } }
        else {
          let size = acc.size + h.length() + 2
          let colon = h.index_of(":")
          if size > HEAD_LIMIT { break Head { headers: acc.headers, size, status: 431 } }
          else if colon <= 0 { break Head { headers: acc.headers, size, status: 400 } }
          else {
            let header = Pair { name: h.slice(0, colon).trim(), value: h.slice(colon + 1).trim() }
            Head { headers: acc.headers.push(header), size, status: 0 }
          }
        }
      },
      Result::Err { error: NetError::TimedOut { address } } => break Head { headers: acc.headers, size: acc.size, status: 408 },
      Result::Err { error: NetError::Failed { address, code } } => {
        let status = if code == "EMSGSIZE" { 431 } else { 400 }
        break Head { headers: acc.headers, size: acc.size, status }
      },
      _ => break Head { headers: acc.headers, size: acc.size, status: 400 },
    }
  }
  // A hundred headers and no blank line: too many.
  if head.status == 0 { Head { headers: head.headers, size: head.size, status: 431 } } else { head }
}

f __read_body(
  conn: Connection,
  method: string,
  target: string,
  version: string,
  headers: [Pair],
  remote: string,
): Task<Read> = {
  let length_text = __lookup(headers, "content-length", true)
  let chunked = __lookup(headers, "transfer-encoding", true)
  let length = match length_text {
    Option::Some { value } => __digits(value),
    Option::None => 0,
  }
  let connection = match __lookup(headers, "connection", true) {
    Option::Some { value } => value.to_lowercase(),
    Option::None => "",
  }
  let close = connection == "close" || (version == "HTTP/1.0" && connection != "keep-alive")
  match chunked {
    Option::Some { value } => Read::Bad { status: 411 },
    Option::None => {
      if length < 0 { Read::Bad { status: 400 } }
      else if length > BODY_LIMIT { Read::Bad { status: 413 } }
      else {
        let expect = match __lookup(headers, "expect", true) {
          Option::Some { value } => value.to_lowercase(),
          Option::None => "",
        }
        let continued = if expect == "100-continue" && length > 0 {
          match conn.write("HTTP/1.1 100 Continue\r\n\r\n".to_bytes()).await {
            Result::Ok { value } => true,
            Result::Err { error } => false,
          }
        } else { true }
        let body = if length == 0 || !continued { Result::Ok { value: b"" } } else { conn.read_exact(length).await }
        match body {
          Result::Ok { value } => {
            let at = target.index_of("?")
            let path = if at < 0 { target } else { target.slice(0, at) }
            let query = if at < 0 { "" } else { target.slice(at + 1) }
            Read::Got {
              request: Request {
                method,
                target,
                path: __decode(path, false),
                query: __query(query),
                headers,
                body: value,
                params: [],
                remote,
              },
              close,
            }
          },
          Result::Err { error: NetError::TimedOut { address } } => Read::Bad { status: 408 },
          Result::Err { error } => Read::End,
        }
      }
    },
  }
}

// A whole number written in decimal digits, or -1.
f __digits(s: string): number = {
  let cs = s.trim().chars()
  if cs.length() == 0 { 0 - 1 }
  else {
    for c in cs |0| |n| {
      let d = "0123456789".index_of(c)
      if d < 0 { break 0 - 1 } else { n * 10 + d }
    }
  }
}

f __query(q: string): [Pair] =
  if q == "" { [] }
  else {
    for part in q.split("&") |[]| |pairs| {
      if part == "" { pairs }
      else {
        let eq = part.index_of("=")
        let pair = if eq < 0 { Pair { name: __decode(part, true), value: "" } }
          else { Pair { name: __decode(part.slice(0, eq), true), value: __decode(part.slice(eq + 1), true) } }
        pairs.push(pair)
      }
    }
  }

struct Decoding { data: bytes, skip: number }

// `%41` as `A`, and in a query `+` as a space. A `%` without two hex digits stays.
f __decode(s: string, plus: boolean): string = {
  let cs = s.chars()
  let count = cs.length()
  let decoded = for i in 0..count |Decoding { data: b"", skip: 0 }| |acc, n| {
    if acc.skip > 0 { Decoding { data: acc.data, skip: acc.skip - 1 } }
    else {
      let c = cs[i]
      let hi = if c == "%" && i + 2 < count { __hex(cs[i + 1]) } else { 0 - 1 }
      let lo = if hi >= 0 { __hex(cs[i + 2]) } else { 0 - 1 }
      if hi >= 0 && lo >= 0 { Decoding { data: acc.data + [hi * 16 + lo].to_bytes(), skip: 2 } }
      else if plus && c == "+" { Decoding { data: acc.data + " ".to_bytes(), skip: 0 } }
      else { Decoding { data: acc.data + c.to_bytes(), skip: 0 } }
    }
  }
  decoded.data.to_text_lossy()
}

f __hex(c: string): number = "0123456789abcdef".index_of(c.to_lowercase())

// The response as written: its status line, headers and `Content-Length`, then its body,
// unless it answers a `HEAD` (`head_only`).
f __response_bytes(res: Response, close: boolean, head_only: boolean): bytes = {
  let status_line = "HTTP/1.1 " + res.status + " " + __reason(res.status) + "\r\n"
  let head = for h in res.headers |status_line| |acc| acc + h.name + ": " + h.value + "\r\n"
  let sized = head + "content-length: " + res.body.length() + "\r\n"
  let ended = if close { sized + "connection: close\r\n\r\n" } else { sized + "\r\n" }
  if head_only { ended.to_bytes() } else { ended.to_bytes() + res.body }
}

f __reason(status: number): string = match status {
  100 => "Continue",
  200 => "OK",
  201 => "Created",
  204 => "No Content",
  301 => "Moved Permanently",
  302 => "Found",
  304 => "Not Modified",
  400 => "Bad Request",
  401 => "Unauthorized",
  403 => "Forbidden",
  404 => "Not Found",
  405 => "Method Not Allowed",
  408 => "Request Timeout",
  411 => "Length Required",
  413 => "Content Too Large",
  431 => "Request Header Fields Too Large",
  500 => "Internal Server Error",
  501 => "Not Implemented",
  503 => "Service Unavailable",
  _ => "",
}
"#;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "http",
  backends: BackendSet::LLVM,
  source: SOURCE,
  globals: &[],
  externals: &[],
};
