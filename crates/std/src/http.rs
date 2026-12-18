//! Standard library `http` module: HTTP/1.1 servers and clients (see docs/design/http.md).
//!
//! Native only, as `net` is (docs/design/targets.md). Written in duckstruct over `net`,
//! with no built-ins of its own: a request is read from
//! a `Connection` line by line (`read_line`) and its body with `read_exact`, and a response
//! is written as one `bytes`. A handler is a function of a `Request` that gives a
//! `Response`, or a task of one, or a `Result` of one (or a task of that): `?` works in
//! it, and an `Err` is a 500. A `Client` gives the same `Response`, or an `HttpError`, which
//! programs using the module get in their prelude.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = r##"
use net::{ listen, Listener, Connection, __limit_reads, __limit_writes, __frame_body, __pipe, __read_line_within, __read_up_to, __accept_patiently, __connect_within, __connect_tls_within, __keep, __kept, __time_left, __answered }
use json::{ stringify, Json }
use time::{ within, now, monotonic, sleep }
use task::{ race }
use file::{ open, OpenMode, File, write_bytes, rename, remove, exists }
use url::{ parse as parse_url, join as join_url, decode as url_decode, encode as url_encode, parse_query, Url }
use mime::{ parse as parse_media, __token_params, MediaType }

// A header, or a query parameter: as sent, decoded. (The `url` module's, which the
// prelude has: this is declared the same.)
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
  // When the server started reading it, as `time::monotonic()` gives (0 for one made by
  // hand): `monotonic() - req.received` is how long it has taken so far.
  received: f64 = 0.0,
}

// `streams` is for a body sent over time (`stream`): there's one, or none.
pub struct Response { status: number, headers: [Pair], body: bytes, streams: [Streamed] = [] }

// A body being sent over time: what's written is read from `from`, and `writer` is writing it.
// `id` tells it from any other.
pub struct Streamed { from: Connection, writer: Task<number>, id: number }

// What a streamed body (`stream`) is sent through, a piece at a time.
pub struct Sender { conn: Connection }

// A server-sent event (`text/event-stream`): its `data`, a line break in it sent as another
// `data` line, and optionally its type (`event`), its `id`, and how long a browser should wait
// before connecting again (`retry`, in milliseconds). One read has `""` and 0 for those that
// weren't sent.
pub struct Event { data: string, event: string = "", id: string = "", retry: number = 0 }

// Why a request's body couldn't be read as a form.
pub struct FormError { reason: string }

impl Error for FormError {
  f message(self) = self.reason
}

// A part of a `multipart/form-data` body: the form field it's for; the name of the file it
// holds, if it's a file; its media type (`text/plain` if it says none); its headers, as sent;
// and its body.
pub struct Part { name: string, filename: Option<string>, content_type: string, headers: [Pair], body: bytes }

trait PartParts {
  f text(self);
}

impl PartParts for Part {
  // The body as text: `Err` if it isn't UTF-8.
  f text(self) = self.body.to_text()
}

trait RequestParts {
  f header(self, name: string);
  f header_values(self, name: string);
  f query_value(self, name: string);
  f text(self);
  f param(self, name: string);
  f form(self);
  f multipart(self);
  f cookie(self, name: string);
  f cookies(self);
}

impl RequestParts for Request {
  // The first header of that name. Header names are matched without regard to case, as HTTP
  // says.
  f header(self, name: string): Option<string> = __lookup(self.headers, name.to_lowercase(), true)
  // The value of each header of that name, in order: a name can be sent more than once.
  f header_values(self, name: string): [string] = __values_of(self.headers, name)
  f query_value(self, name: string): Option<string> = __lookup(self.query, name, false)
  // The body as text: `Err` if it isn't UTF-8.
  f text(self) = self.body.to_text()
  // The route's parameter `name` (`:name`, or `*` for the rest of the path); "" if the
  // route has none of that name.
  f param(self, name: string): string = match __lookup(self.params, name, false) {
    Option::Some { value } => value,
    Option::None => "",
  }
  // The body as an HTML form sends it (`application/x-www-form-urlencoded`): its names and
  // values, decoded, in order, as `url::parse_query` reads a query.
  f form(self): Result<[Pair], FormError> = __form(self)
  // The parts of a `multipart/form-data` body, as a form with a file sends it, in order.
  f multipart(self): Result<[Part], FormError> = __multipart(self)
  // The value of the first cookie of that name the request sent, decoded.
  f cookie(self, name: string): Option<string> = __lookup(__cookies(self.headers), name, false)
  // Every cookie the request sent, in order, their values decoded: a name can come more than
  // once, when cookies for different paths or domains match.
  f cookies(self): [Pair] = __cookies(self.headers)
}

// A cookie to set, for `with_cookie`. It lasts `max_age` seconds, or with one below 0 until the
// browser closes. `http_only` keeps it from scripts in the page; `secure` sends it only over
// HTTPS; `same_site` is "Lax" (sent when following a link here from another site, not with
// another site's forms or requests), "Strict" (not even then) or "None" (always, which needs
// `secure`).
pub struct Cookie {
  name: string,
  value: string,
  path: string = "/",
  domain: string = "",
  max_age: number = -1,
  http_only: boolean = true,
  secure: boolean = false,
  same_site: string = "Lax",
}

// The cookies in each `cookie` header, `a=1; b=2`: names as sent, values without the quotes
// around them and percent-decoded. A part without `=` isn't one.
f __cookies(headers: [Pair]): [Pair] =
  for value in __values_of(headers, "cookie") |[]| |all|
    for part in value.split(";") |all| |acc| {
      let eq = part.index_of("=")
      if eq < 0 { acc }
      else {
        let name = part.slice(0, eq).trim()
        let raw = part.slice(eq + 1).trim()
        let unquoted = if raw.length() >= 2 && raw.starts_with("\"") && raw.ends_with("\"") { raw.slice(1, raw.length() - 1) } else { raw }
        if name == "" { acc } else { acc.push(Pair { name, value: url_decode(unquoted) }) }
      }
    }

// Whether `name` can be a cookie's: an HTTP token, letters, digits and `!#$%&'*+-.^_`|~`.
f __cookie_name(name: string): boolean =
  name != "" && name.to_bytes().to_array().all(f (b) = b < 127 && "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789!#$%&'*+-.^_`|~".contains([b].to_bytes().to_text_lossy()))

// Whether `text` has a `;` or a control character, which would end or break a `set-cookie`.
f __breaks_cookie(text: string): boolean =
  for b in text.to_bytes() |false| |bad| if b < 32 || b == 127 || b == 59 { break true } else { bad }

// The `set-cookie` header for `c`; a name, path, domain or `same_site` that can't be stops the
// program, as they're written in the code. The value is percent-encoded, so any text can be one.
f __set_cookie(c: Cookie): string = {
  if !__cookie_name(c.name) { __stop("http: a cookie's name has to be letters, digits and `!#$%&'*+-.^_`|~`, not \"" + c.name + "\"") }
  if __breaks_cookie(c.path) || __breaks_cookie(c.domain) { __stop("http: the cookie `" + c.name + "` has a `;` or a control character in its path or domain") }
  if c.same_site != "Lax" && c.same_site != "Strict" && c.same_site != "None" {
    __stop("http: the cookie `" + c.name + "` needs a same_site of \"Lax\", \"Strict\" or \"None\", not \"" + c.same_site + "\"")
  }
  if c.same_site == "None" && !c.secure { __stop("http: the cookie `" + c.name + "` has same_site \"None\", which browsers take only with `secure: true`") }
  let path = if c.path == "" { "" } else { "; Path=" + c.path }
  let domain = if c.domain == "" { path } else { path + "; Domain=" + c.domain }
  let age = if c.max_age < 0 { domain } else { domain + "; Max-Age=" + ((c.max_age as f64) as i64) }
  let http_only = if c.http_only { age + "; HttpOnly" } else { age }
  let secure = if c.secure { http_only + "; Secure" } else { http_only }
  c.name + "=" + url_encode(c.value) + secure + "; SameSite=" + c.same_site
}

// The request's media type, or why it isn't `kind`.
f __media_of(req: Request, kind: string): Result<MediaType, FormError> = {
  let said = match req.header("content-type") { Option::Some { value } => value, Option::None => "" }
  let not = "the body isn't " + kind + ": "
  if said == "" { Result::Err { error: FormError { reason: not + "it has no content-type" } } }
  else {
    match parse_media(said) {
      Result::Ok { value } =>
        if value.kind == kind { Result::Ok { value } }
        else { Result::Err { error: FormError { reason: not + "its content-type is " + said } } },
      Result::Err { error } => Result::Err { error: FormError { reason: not + error.message() } },
    }
  }
}

f __form(req: Request): Result<[Pair], FormError> = {
  let _ = __media_of(req, "application/x-www-form-urlencoded")?
  match req.body.to_text() {
    Result::Ok { value } => parse_query(value),
    Result::Err { error } => Result::Err { error: FormError { reason: "the form: " + error.message() } }?,
  }
}

f __multipart(req: Request): Result<[Part], FormError> = {
  let media = __media_of(req, "multipart/form-data")?
  match media.param("boundary") {
    Option::Some { value } => __parts(req.body, value)?,
    Option::None => Result::Err { error: FormError { reason: "the multipart body's content-type has no boundary" } }?,
  }
}

// The parts so far, and whether the last delimiter (`--boundary--`) has come.
struct Collected { parts: [Part], ended: boolean }

// A multipart body's parts, between lines of `--` and `boundary` (RFC 2046): what's before
// the first and after the last, `--boundary--`, is left out.
f __parts(body: bytes, boundary: string): Result<[Part], FormError> = {
  let crlf = "\r\n".to_bytes()
  let delimiter = ("--" + boundary).to_bytes()
  // The first delimiter starts the body, or a line after some preamble.
  let after = body.index_of(crlf + delimiter)
  let first = if body.starts_with(delimiter) { 0 } else if after < 0 { 0 - 1 } else { after + 2 }
  if first < 0 { Result::Err { error: FormError { reason: "the multipart body has no `--" + boundary + "` line" } }? }
  else {
    // Each piece after the first starts after a delimiter: a part, or `--` for the last.
    let pieces = (crlf + body.slice(first)).split(crlf + delimiter)
    let got = for i in 1..pieces.length() |Collected { parts: [], ended: false }| |c| {
      if pieces[i].starts_with("--".to_bytes()) { break Collected { parts: c.parts, ended: true } }
      else { Collected { parts: c.parts.push(__part(pieces[i])?), ended: false } }
    }
    if !got.ended { Result::Err { error: FormError { reason: "the multipart body doesn't end with `--" + boundary + "--`" } }? }
    else { got.parts }
  }
}

// A part's `content-disposition`, taken apart.
f __disposition(said: string): Result<MediaType, FormError> =
  if said == "" { Result::Err { error: FormError { reason: "a multipart part has no content-disposition" } } }
  else {
    match __token_params(said) {
      Result::Ok { value } => Result::Ok { value },
      Result::Err { error } => Result::Err { error: FormError { reason: "a multipart part's content-disposition: " + error.message() } },
    }
  }

// What's after a delimiter: the rest of its line (spaces, if anything), the part's headers,
// an empty line, and its body.
f __part(piece: bytes): Result<Part, FormError> = {
  let crlf = "\r\n".to_bytes()
  let line_end = piece.index_of(crlf)
  let rest = if line_end < 0 { b"" } else { piece.slice(line_end + 2) }
  // With no headers, the empty line is the first.
  let head_end = if rest.starts_with(crlf) { 0 } else { rest.index_of("\r\n\r\n".to_bytes()) }
  if line_end < 0 || piece.slice(0, line_end).to_text_lossy().trim() != "" {
    Result::Err { error: FormError { reason: "a multipart delimiter has more on its line" } }?
  }
  else if head_end < 0 { Result::Err { error: FormError { reason: "a multipart part's headers don't end" } }? }
  else {
    let head = rest.slice(0, head_end).to_text_lossy()
    let body = rest.slice(if head_end == 0 { 2 } else { head_end + 4 })
    let lines = head.split("\r\n")
    let nameless = if head == "" { Option::None } else { lines.find(f (line: string) = line.index_of(":") <= 0) }
    let headers = match nameless {
      Option::Some { value } => Result::Err { error: FormError { reason: "a multipart part's header has no name: " + value } }?,
      Option::None => if head == "" { [] } else {
        for line in lines { Pair { name: line.slice(0, line.index_of(":")).trim(), value: line.slice(line.index_of(":") + 1).trim() } }
      },
    }
    let said = match __lookup(headers, "content-disposition", true) { Option::Some { value } => value, Option::None => "" }
    let disposition = __disposition(said)?
    let name = disposition.param("name")
    if disposition.kind != "form-data" {
      Result::Err { error: FormError { reason: "a multipart part isn't form-data: " + said } }?
    }
    else {
      match name {
        Option::None => Result::Err { error: FormError { reason: "a multipart part has no name: " + said } }?,
        Option::Some { value } => Part {
          name: value,
          filename: disposition.param("filename"),
          content_type: match __lookup(headers, "content-type", true) { Option::Some { value: t } => t, Option::None => "text/plain" },
          headers,
          body,
        },
      }
    }
  }
}

trait ResponseParts {
  f header(self, name: string);
  f header_values(self, name: string);
  f text(self);
  f with_header(self, name: string, value: string);
  f set_header(self, name: string, value: string);
  f with_cookie(self, c: Cookie);
  f clear_cookie(self, name: string, path: string = "/", domain: string = "");
}

impl ResponseParts for Response {
  // The first header of that name, matched without regard to case.
  f header(self, name: string): Option<string> = __lookup(self.headers, name.to_lowercase(), true)
  // The value of each header of that name, in order, as `set-cookie` is sent once a cookie.
  f header_values(self, name: string): [string] = __values_of(self.headers, name)
  // The body as text: `Err` if it isn't UTF-8.
  f text(self) = self.body.to_text()
  // One more header, whether or not it has some of that name.
  f with_header(self, name: string, value: string): Response =
    Response { status: self.status, headers: self.headers.push(Pair { name, value }), body: self.body, streams: self.streams }
  // This header in place of any of that name.
  f set_header(self, name: string, value: string): Response =
    Response { status: self.status, headers: __replaced(self.headers, name, value), body: self.body, streams: self.streams }
  // A `set-cookie` header for `c`, beside any others.
  f with_cookie(self, c: Cookie): Response = self.with_header("set-cookie", __set_cookie(c))
  // A `set-cookie` header telling the browser to drop the cookie of that name, path and
  // domain (they have to be what it was set with).
  f clear_cookie(self, name: string, path: string, domain: string): Response =
    self.with_cookie(Cookie { name, value: "", path, domain, max_age: 0 })
}

trait Sending {
  f send(self, text: string);
  f send_bytes(self, data: bytes);
  f event(self, e: Event);
}

impl Sending for Sender {
  // Sends `text` at once: how many bytes it is. It fails once the client has gone.
  f send(self, text: string): Task<Result<number, NetError>> = self.conn.write(text.to_bytes())
  f send_bytes(self, data: bytes): Task<Result<number, NetError>> = self.conn.write(data)
  // Sends a server-sent event at once.
  f event(self, e: Event): Task<Result<number, NetError>> = self.conn.write(__event_text(e).to_bytes())
}

// A response whose body is sent over time: `write` is given a `Sender`, and each piece it
// sends goes to the client at once, chunked. It starts now, and what it sends waits for the
// server to send the status and headers. The connection is closed when it's done, or the
// client goes. If the client goes first, `write` is cancelled, as `within` cancels a task. It
// has to give a value; an `Err` it gives is written to stderr.
pub f stream<T>(status: number, content_type: string, write: f(Sender): Task<T>): Response = {
  let ends = __pipe()
  Response {
    status,
    headers: [Pair { name: "content-type", value: content_type }],
    body: b"",
    streams: [Streamed { from: ends.from, writer: __write_into(write, ends.to), id: ends.id }],
  }
}

// A stream of server-sent events (`text/event-stream`), which `write` sends with `event`.
pub f events<T>(write: f(Sender): Task<T>): Response =
  stream(200, "text/event-stream", write).with_header("cache-control", "no-cache")

// `write`'s body, into the pipe `to`, which is closed when it's done or cancelled: 1 once
// it's done, with an `Err` or not.
f __write_into<T>(write: f(Sender): Task<T>, to: Connection): Task<number> = with let pipe = to {
  __streamed(write(Sender { conn: pipe }).await)
}

f __streamed(r): number = match r {
  Result::Err { error } => {
    let _ = __net_log("http: a streamed body: " + error.message())
    1
  },
  _ => 1,
}

f __send_chunk(conn: Connection, data: bytes): Task<Result<number, NetError>> =
  if data.length() == 0 { 0 }
  else {
    let _ = conn.write((__to_hex(data.length()) + "\r\n").to_bytes() + data + "\r\n".to_bytes()).await?
    data.length()
  }

f __to_hex(n: number): string =
  if n < 16 { "0123456789abcdef".slice(n, n + 1) }
  else { __to_hex((n - n % 16) / 16) + "0123456789abcdef".slice(n % 16, n % 16 + 1) }

// An event as it's sent: a line for each field, then an empty one.
f __event_text(e: Event): string = {
  let named = if e.event == "" { "" } else { "event: " + __one_line(e.event) + "\n" }
  let id = if e.id == "" { named } else { named + "id: " + __one_line(e.id) + "\n" }
  let retry = if e.retry > 0 { id + "retry: " + e.retry + "\n" } else { id }
  let lines = e.data.replace("\r\n", "\n").replace("\r", "\n").split("\n")
  let data = for line in lines |retry| |acc| acc + "data: " + line + "\n"
  data + "\n"
}

// What's before a line break, which would end the field there.
f __one_line(text: string): string = text.replace("\r", "\n").split("\n")[0]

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

// The most a request's line and headers may take, and by default its body.
let HEAD_LIMIT = 16384
let BODY_LIMIT = 1048576

// How long a server waits for a client, and for its own handlers, in milliseconds: 0 is no
// limit.
pub struct Timeouts {
  // For a connection's next request: its first line.
  idle: number = 60000,
  // For the rest of the request, however steadily it's arriving.
  request: number = 30000,
  // For the client to take more of a response.
  response: number = 30000,
  // For the program's own answer, middleware included. It's cancelled after that, and the
  // client gets a 503.
  handler: number = 0,
}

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
  __serve_within(listener, handle, Timeouts {}, BODY_LIMIT).await?
}

f __serve_within(
  listener: Listener,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  timeouts: Timeouts,
  max_body: number,
) = {
  let _ = __accept_patiently(listener)
  while true |0| |served| {
    let conn = listener.accept().await?
    let _ = __serve_connection(conn, handle, timeouts, max_body)
    served + 1
  }
}

pub f __lookup(pairs: [Pair], name: string, fold_case: boolean): Option<string> =
  for p in pairs |Option::None| |found| {
    let here = if fold_case { p.name.to_lowercase() } else { p.name }
    if here == name { break Option::Some { value: p.value } } else { found }
  }

f __values_of(headers: [Pair], name: string): [string] = {
  let wanted = name.to_lowercase()
  for h in headers |[]| |values| if h.name.to_lowercase() == wanted { values.push(h.value) } else { values }
}

// `headers` without those of that name, then this one.
f __replaced(headers: [Pair], name: string, value: string): [Pair] = {
  let replaced = name.to_lowercase()
  let others = for h in headers |[]| |kept| if h.name.to_lowercase() == replaced { kept } else { kept.push(h) }
  others.push(Pair { name, value })
}

// What reading a request gave: one, with whether to close the connection after answering
// it; the end of what the client sends; or a status to answer with before closing.
enum Read {
  Got { request: Request, close: boolean },
  End,
  Bad { status: number },
}

struct Head { headers: [Pair], size: number, status: number }

// A route: the method it answers, its path's segments (`:name` and a last `*` match
// any), and its handler.
struct Route {
  method: string,
  segments: [string],
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
}

// A server: its routes, tried in the order they were added, and its middleware, run on
// each request in the order added before routing, and on each response, the last added
// first, after it. `Server {}` has neither, and answers
// every request with a 404.
pub struct Server {
  routes: [Route] = [],
  stages: [f(Request): Request | Response | Task<Request | Response> | Result<Request | Response, Error> | Task<Result<Request | Response, Error>>] = [],
  limits: Timeouts = Timeouts {},
  // The middleware run on each response on its way out, in the order added.
  finishers: [f(Request, Response): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>] = [],
  // The most bytes a request's body may have, however it's sent: a larger one is answered
  // with a 413. 0 is no limit.
  max_body: number = 1048576,
}

trait Routing {
  f route(self, method: string, path: string, handle);
  f middleware(self, stage);
  f after(self, finish);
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

impl Routing for Server {
  f route(
    self,
    method: string,
    path: string,
    handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  ): Server = Server {
    routes: self.routes.push(Route { method: method.to_uppercase(), segments: __segments(path), handle }),
    stages: self.stages,
    limits: self.limits,
    finishers: self.finishers,
    max_body: self.max_body,
  }
  // The server with `stage` run on each request after the middleware added before it. A
  // stage gives the request to pass on (changed or not), or a response to answer with,
  // which skips the rest; an `Err` is answered with a 500.
  f middleware(self, stage: f(Request): Request | Response | Task<Request | Response> | Result<Request | Response, Error> | Task<Result<Request | Response, Error>>): Server =
    Server { routes: self.routes, stages: self.stages.push(stage), limits: self.limits, finishers: self.finishers, max_body: self.max_body }
  // The server with `finish` run on each response on its way out, before the ones added
  // before it, as if each wrapped those added after it. It gets the request as it arrived and
  // the response, and gives the response to send, changed or not. Every answer goes through
  // it: a route's, a 404 or 405, a middleware's, and a 500 for an `Err`. An `Err` from it is
  // a 500 too, which the rest still get.
  f after(self, finish: f(Request, Response): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>): Server =
    Server { routes: self.routes, stages: self.stages, limits: self.limits, finishers: self.finishers.push(finish), max_body: self.max_body }
  // The server waiting for clients no longer than `limits`.
  f timeouts(self, limits: Timeouts): Server = Server { routes: self.routes, stages: self.stages, limits, finishers: self.finishers, max_body: self.max_body }
  f get(
    self,
    path: string,
    handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  ): Server = self.route("GET", path, handle)
  f post(
    self,
    path: string,
    handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  ): Server = self.route("POST", path, handle)
  f put(
    self,
    path: string,
    handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  ): Server = self.route("PUT", path, handle)
  f patch(
    self,
    path: string,
    handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  ): Server = self.route("PATCH", path, handle)
  f delete(
    self,
    path: string,
    handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  ): Server = self.route("DELETE", path, handle)
  // The server as one handler: its middleware, then its routing, then the middleware after
  // it, giving a task of a `Result`. For tests, and for `serve`. With middleware after, an
  // `Err` has been answered with a 500 before they see it, so this is always `Ok`.
  // (Without middleware after, it's `__run` itself, with no task around it.)
  f handler(self) = f (req: Request) =
    if self.finishers.length() == 0 { __run(self.routes, self.stages, req) }
    else { __run_all(self.routes, self.stages, self.finishers, req) }
  // Listens on `address` and serves requests until listening fails.
  f listen(self, address: string) = {
    let listener = listen(address).await?
    __serve_within(listener, self.handler(), self.limits, self.max_body).await?
  }
  // Serves requests on a listener already made, until accepting fails.
  f listen_on(self, listener: Listener) = __serve_within(listener, self.handler(), self.limits, self.max_body)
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

// `__run`, and then the middleware after, the last added first, each given the response the
// one before gave.
f __run_all(
  routes: [Route],
  stages: [f(Request): Request | Response | Task<Request | Response> | Result<Request | Response, Error> | Task<Result<Request | Response, Error>>],
  finishers: [f(Request, Response): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>],
  req: Request,
): Task<Result<Response, Error>> = {
  let first = __settle(__run(routes, stages, req).await, req)
  let count = finishers.length()
  Result::Ok {
    value: for i in 0..count |first| |res| {
      let next = __settle(finishers[count - 1 - i](req, res).await, req)
      let _ = __dropped(res, next).await
      next
    },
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
  let path = for s in __segments(raw) |[]| |acc| acc.push(url_decode(s))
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
      received: req.received,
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

// What to answer a request with, and whether to close the connection after it.
struct Reply { response: Response, close: boolean }

f __serve_connection(
  accepted: Connection,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  timeouts: Timeouts,
  max_body: number,
) = with let conn = accepted {
  let remote = conn.peer()
  let _ = __limit_writes(conn, timeouts.response)
  while true |0| |n| {
    match __read_request(conn, remote, timeouts, max_body).await {
      Read::Got { request, close } => {
        let answer = if timeouts.handler > 0 {
          __answer_within(timeouts.handler, handle, request).await
        } else {
          Reply { response: __settle(handle(request).await, request), close: false }
        }
        let res = __checked(answer.response, request)
        let _ = __dropped(answer.response, res).await
        let head_only = request.method == "HEAD"
        if res.streams.length() > 0 {
          let wrote = conn.write(__stream_head(res)).await
          let ok = match wrote { Result::Ok { value } => true, Result::Err { error } => false }
          let _ = if ok && !head_only { __stream_body(conn, res.streams[0], request, timeouts).await } else { __stop_stream(res.streams[0]).await }
          break n + 1
        }
        let last = close || answer.close
        let wrote = conn.write(__response_bytes(res, last, head_only)).await
        let ok = match wrote { Result::Ok { value } => true, Result::Err { error } => false }
        if last || !ok { break n + 1 } else { n + 1 }
      },
      Read::Bad { status } => {
        let wrote = conn.write(__response_bytes(text(status, __reason(status)), true, false)).await
        break n
      },
      Read::End => break n,
    }
  }
}

// A streamed response's status line and headers: chunked, and the connection closed after.
f __stream_head(res: Response): bytes = {
  let status_line = "HTTP/1.1 " + res.status + " " + __reason(res.status) + "\r\n"
  let head = for h in res.headers |status_line| |acc| if __frames(h) { acc } else { acc + h.name + ": " + h.value + "\r\n" }
  (head + "transfer-encoding: chunked\r\nconnection: close\r\n\r\n").to_bytes()
}

// A streamed body: what its writer sends, each piece a chunk as it comes, until it's done or
// the client goes, whichever is first, in what's left of the handler's time; then, if it was
// done, the chunk that ends it. The client has nothing more to send, so a read ends only when
// it goes. The writer's end of the pipe is closed when it's done or cancelled, so the pipe's
// end is then where the body is.
f __stream_body(conn: Connection, s: Streamed, req: Request, timeouts: Timeouts): Task<number> = with let from = s.from {
  let _ = __limit_reads(conn, 0)
  let pumping = __pump(from, conn)
  let both = race([s.writer, __until_gone(conn)])
  let done = if timeouts.handler > 0 {
    let spent = monotonic() - req.received
    let left = timeouts.handler - spent
    match within(if left > 1 { left } else { 1 }, both).await {
      Result::Ok { value } => value,
      Result::Err { error } => {
        let _ = __net_log("http: " + req.method + " " + req.path + ": took longer than " + timeouts.handler + " ms")
        0
      },
    }
  }
  else { both.await }
  let sent = pumping.await
  if done == 1 && sent { let _ = conn.write("0\r\n\r\n".to_bytes()).await; 1 } else { 0 }
}

// Each piece read from `from` written to `conn` as a chunk, to `from`'s end: whether it all was.
f __pump(from: Connection, conn: Connection): Task<boolean> = while true |true| |ok| {
  match from.read().await {
    Result::Ok { value: Option::Some { value } } => match __send_chunk(conn, value).await {
      Result::Ok { value: n } => true,
      Result::Err { error } => break false,
    },
    Result::Ok { value: Option::None } => break true,
    Result::Err { error } => break false,
  }
}

// If `before` has a stream that `after`, which is sent in its place, doesn't, its writer is
// cancelled: nothing would read what it writes, and it would wait for ever once the pipe was
// full.
f __dropped(before: Response, after: Response): Task<number> =
  if before.streams.length() == 0 { 0 }
  else if after.streams.length() > 0 && after.streams[0].id == before.streams[0].id { 0 }
  else { __stop_stream(before.streams[0]).await }

// A stream that won't be sent (an answer to `HEAD`, one replaced, or a client that has gone): its writer is
// cancelled, by losing a race to a task that ends on the next turn, unless it's done by then.
f __stop_stream(s: Streamed): Task<number> = with let from = s.from {
  race([__next_turn(), s.writer]).await
}

f __next_turn(): Task<number> = {
  sleep(0).await
  0
}

// Ends when the client goes, or its connection fails.
f __until_gone(conn: Connection): Task<number> = while true |0| |n| {
  match conn.read().await {
    Result::Ok { value: Option::Some { value } } => n + 1,
    _ => break 0,
  }
}

// The handler's answer, or a 503 once it has taken `ms` milliseconds: it's cancelled then,
// and stderr says which request it was.
f __answer_within(
  ms: number,
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  req: Request,
): Task<Reply> = match within(ms, __handled(handle, req)).await {
  Result::Ok { value } => Reply { response: value, close: false },
  Result::Err { error } => {
    let _ = __net_log("http: " + req.method + " " + req.path + ": " + error.message())
    Reply { response: text(503, "Service Unavailable"), close: true }
  },
}

// The handler's answer as one task, whatever it gives, so there's one to cancel.
f __handled(
  handle: f(Request): Response | Task<Response> | Result<Response, Error> | Task<Result<Response, Error>>,
  req: Request,
): Task<Response> = __settle(handle(req).await, req)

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

// `res`, or a 500 if it has a header that can't be sent, which stderr then says. A value with
// a line break would end its header there, and what's after it would be another, or the
// body: whoever wrote that part of it (a URL's query, say) would be answering for the server.
f __checked(res: Response, req: Request): Response = match __unsendable(res.headers) {
  Option::Some { value } => {
    let problem = if __is_token(value.name) { "the header `" + value.name + "` has a line break" } else { "a header's name isn't one" }
    let _ = __net_log("http: " + req.method + " " + req.path + ": can't send the response: " + problem)
    text(500, "Internal Server Error")
  },
  Option::None => res,
}

// A connection that sends no request in time is closed without an answer, as an idle one
// is; one that starts a request and doesn't finish it in time gets a 408.
f __read_request(conn: Connection, remote: string, timeouts: Timeouts, max_body: number): Task<Read> = {
  let _ = __limit_reads(conn, timeouts.idle)
  match __read_line_within(conn, HEAD_LIMIT).await {
    Result::Ok { value: Option::Some { value: line } } => {
      let received = monotonic()
      let _ = __limit_reads(conn, timeouts.request)
      let parts = line.split(" ")
      if parts.length() != 3 || !parts[2].starts_with("HTTP/1.") { Read::Bad { status: 400 } }
      else {
        let head = __read_headers(conn, line.length() + 2).await
        if head.status != 200 { Read::Bad { status: head.status } }
        else { __read_body(conn, parts[0], parts[1], parts[2], head.headers, remote, received, max_body).await }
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

// The body, by its `content-length` or its chunks, no larger than `max_body` (0: no limit).
// A request that says both (which a proxy before the server might read the other way) is a
// 400, and one with a `transfer-encoding` other than `chunked` is a 501.
f __read_body(
  conn: Connection,
  method: string,
  target: string,
  version: string,
  headers: [Pair],
  remote: string,
  received: f64,
  max_body: number,
): Task<Read> = {
  let length_text = __lookup(headers, "content-length", true)
  let coding = match __lookup(headers, "transfer-encoding", true) {
    Option::Some { value } => value.trim().to_lowercase(),
    Option::None => "",
  }
  let chunked = coding == "chunked"
  let length = match length_text {
    Option::Some { value } => __digits(value),
    Option::None => 0,
  }
  let connection = match __lookup(headers, "connection", true) {
    Option::Some { value } => value.to_lowercase(),
    Option::None => "",
  }
  let close = connection == "close" || (version == "HTTP/1.0" && connection != "keep-alive")
  let both = coding != "" && match length_text { Option::Some { value } => true, Option::None => false }
  if both { Read::Bad { status: 400 } }
  else if coding != "" && !chunked { Read::Bad { status: 501 } }
  else if length < 0 { Read::Bad { status: 400 } }
  else if max_body > 0 && length > max_body { Read::Bad { status: 413 } }
  else {
    let expect = match __lookup(headers, "expect", true) {
      Option::Some { value } => value.to_lowercase(),
      Option::None => "",
    }
    let continued = if expect == "100-continue" && (chunked || length > 0) {
      match conn.write("HTTP/1.1 100 Continue\r\n\r\n".to_bytes()).await {
        Result::Ok { value } => true,
        Result::Err { error } => false,
      }
    } else { true }
    let body =
      if !continued { Result::Ok { value: b"" } }
      else if chunked { __request_chunks(conn, max_body).await }
      else if length == 0 { Result::Ok { value: b"" } }
      else { __in_body(conn.read_exact(length).await) }
    match body {
      Result::Ok { value } => {
        let at = target.index_of("?")
        let path = if at < 0 { target } else { target.slice(0, at) }
        let query = if at < 0 { "" } else { target.slice(at + 1) }
        Read::Got {
          request: Request {
            method,
            target,
            path: url_decode(path),
            query: parse_query(query),
            headers,
            body: value,
            params: [],
            remote,
            received,
          },
          close,
        }
      },
      Result::Err { error } => if error == 0 { Read::End } else { Read::Bad { status: error } },
    }
  }
}

// `r`, of reading part of a request's body: an error is the status to answer with, a 408 if
// the client was too slow, or 0 when there's no one to answer (it closed).
f __in_body<T>(r: Result<T, NetError>): Result<T, number> = match r {
  Result::Ok { value } => Result::Ok { value },
  Result::Err { error: NetError::TimedOut { address } } => Result::Err { error: 408 },
  Result::Err { error: NetError::Failed { address, code } } => Result::Err { error: if code == "EMSGSIZE" { 400 } else { 0 } },
  Result::Err { error } => Result::Err { error: 0 },
}

// A line of a chunked request body: its chunk's length, or the empty line after a chunk.
f __request_chunk_line(conn: Connection): Task<Result<string, number>> =
  match __in_body(__read_line_within(conn, 1024).await) {
    Result::Ok { value: Option::Some { value } } => Result::Ok { value },
    Result::Ok { value: Option::None } => Result::Err { error: 0 },
    Result::Err { error } => Result::Err { error },
  }

// A chunked request body, as a client reads a chunked response, and then its trailer
// headers, which are left out: a 413 once it's more than `max_body` (0: no limit), and a 400
// if it isn't chunks.
f __request_chunks(conn: Connection, max_body: number): Task<Result<bytes, number>> =
  while true |b""| |data| {
    let size = __hex_digits(__request_chunk_line(conn).await?.split(";")[0].trim())
    if size < 0 { Result::Err { error: 400 }? }
    else if size == 0 {
      let trailers = __read_headers(conn, 0).await
      if trailers.status != 200 { Result::Err { error: trailers.status }? } else { break data }
    }
    else if max_body > 0 && data.length() + size > max_body { Result::Err { error: 413 }? }
    else {
      let chunk = __in_body(conn.read_exact(size).await)?
      let end = __request_chunk_line(conn).await?
      if end != "" { Result::Err { error: 400 }? } else { data + chunk }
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

f __hex(c: string): number = "0123456789abcdef".index_of(c.to_lowercase())

// What sends requests to servers, over TLS for an `https://` URL. A connection is kept once
// its response is read, for the program's next request to the same place. A response is
// given whatever its status, and a redirect is followed only if `follow_redirects` says so.
pub struct Client {
  // What a URL starting with `/` is added to: "http://127.0.0.1:8080".
  base: string = "",
  // Sent with every request.
  headers: [Pair] = [],
  // How long a request may take, from looking the host up to the end of the response, in
  // milliseconds: 0 is no limit.
  timeout: number = 30000,
  // The most bytes a response's body may have: 0 is no limit. A body `download` writes to a
  // file isn't held, so it can have any number.
  max_body: number = 16777216,
  // How many redirects (a 301, 302, 303, 307 or 308 with a `location`) one request follows:
  // one past that is `HttpError::TooManyRedirects`. 0 follows none, and gives the redirect.
  follow_redirects: number = 0,
}

// A response whose body is read as it arrives (`Client.open`): through its methods, which
// read the body alone, however it's sent, and end where it does.
pub struct ResponseStream { status: number, headers: [Pair], url: string, conn: Connection }

trait ResponseStreams {
  f header(self, name: string);
  f header_values(self, name: string);
  f read(self);
  f read_line(self);
  f read_all(self);
  f next_event(self);
  f close(self);
}

impl ResponseStreams for ResponseStream {
  f header(self, name: string): Option<string> = __lookup(self.headers, name.to_lowercase(), true)
  f header_values(self, name: string): [string] = __values_of(self.headers, name)
  // What has arrived of the body, or `None` at its end.
  f read(self): Task<Result<Option<bytes>, HttpError>> = __received(self.conn.read().await, self.url)
  // The next line, without its line break (`\n` or `\r\n`), or `None` at the body's end.
  f read_line(self): Task<Result<Option<string>, HttpError>> = __received(self.conn.read_line().await, self.url)
  // The rest of the body.
  f read_all(self): Task<Result<bytes, HttpError>> = __received(self.conn.read_to_end().await, self.url)
  // The next server-sent event, or `None` at the body's end. Comments, and fields with no
  // `data`, are passed over.
  f next_event(self): Task<Result<Option<Event>, HttpError>> = __next_event(self)
  f close(self): boolean = self.conn.close()
}

// An event as it's read: what has come of it so far.
struct Reading { event: Event, lines: [string], has_data: boolean, ended: boolean }

f __next_event(s: ResponseStream): Task<Result<Option<Event>, HttpError>> = {
  let none = Reading { event: Event { data: "" }, lines: [], has_data: false, ended: false }
  let got = while true |none| |r| {
    match __received(s.conn.read_line().await, s.url)? {
      Option::None => break Reading { event: r.event, lines: r.lines, has_data: r.has_data, ended: true },
      Option::Some { value } => {
        if value == "" { if r.has_data { break r } else { none } }
        else if value.starts_with(":") { r }
        else { __field(r, value) }
      },
    }
  }
  // At the end, what has come of one that wasn't ended with an empty line isn't one.
  if got.ended || !got.has_data { Option::None }
  else {
    let e = got.event
    Option::Some { value: Event { data: got.lines.join("\n"), event: e.event, id: e.id, retry: e.retry } }
  }
}

// One `name: value` line of an event, added to what has come of it.
f __field(r: Reading, line: string): Reading = {
  let colon = line.index_of(":")
  let name = if colon < 0 { line } else { line.slice(0, colon) }
  let raw = if colon < 0 { "" } else { line.slice(colon + 1) }
  let value = if raw.starts_with(" ") { raw.slice(1) } else { raw }
  let e = r.event
  if name == "data" { Reading { event: e, lines: r.lines.push(value), has_data: true, ended: false } }
  else if name == "event" { Reading { event: Event { data: "", event: value, id: e.id, retry: e.retry }, lines: r.lines, has_data: r.has_data, ended: false } }
  else if name == "id" { Reading { event: Event { data: "", event: e.event, id: value, retry: e.retry }, lines: r.lines, has_data: r.has_data, ended: false } }
  else if name == "retry" && __digits(value) >= 0 { Reading { event: Event { data: "", event: e.event, id: e.id, retry: __digits(value) }, lines: r.lines, has_data: r.has_data, ended: false } }
  else { r }
}

f __open_stream(client: Client, method: string, url: string, body: bytes, content_type: string): Task<Result<ResponseStream, HttpError>> = {
  let whole = __whole(client.base, url)
  let to = __parse_url(whole)?
  let sent = __request_bytes(client.headers, method, to, body, content_type)?
  let conn = __open(to, client.timeout).await?
  match __stream_answer(conn, method, whole, sent).await {
    Result::Ok { value } => value,
    Result::Err { error } => {
      let _ = conn.close()
      Result::Err { error }?
    },
  }
}

// Sends the request on `conn`, and reads its response's status and headers.
f __stream_answer(conn: Connection, method: string, url: string, sent: bytes): Task<Result<ResponseStream, HttpError>> = {
  // Even if it couldn't all be sent: a server may answer without reading it all.
  let wrote = conn.write(sent).await
  let answer = __read_answer(conn, url).await?
  let chunked = match __lookup(answer.headers, "transfer-encoding", true) {
    Option::Some { value } => value.to_lowercase().ends_with("chunked"),
    Option::None => false,
  }
  let length = match __lookup(answer.headers, "content-length", true) {
    Option::Some { value } => {
      let n = __digits(value)
      if n < 0 { Result::Err { error: HttpError::BadResponse { url, problem: "its content-length isn't a number" } }? } else { n }
    },
    Option::None => 0 - 1,
  }
  let bodiless = method == "HEAD" || answer.status == 204 || answer.status == 304
  // With neither, the body is all there is until the server closes.
  let _ =
    if bodiless { __frame_body(conn, 0) }
    else if chunked { __frame_body(conn, 0 - 1) }
    else if length >= 0 { __frame_body(conn, length) }
    else { 0 }
  let _ = __limit_reads(conn, 0)
  let _ = __limit_writes(conn, 0)
  ResponseStream { status: answer.status, headers: answer.headers, url, conn }
}

// What `get` and `delete` send when they aren't given a body.
pub struct NoBody {}

trait Requests {
  f with_header(self, name: string, value: string);
  f set_header(self, name: string, value: string);
  f get(self, url: string, body: Json | NoBody = NoBody {});
  f delete(self, url: string, body: Json | NoBody = NoBody {});
  f post(self, url: string, body: Json);
  f put(self, url: string, body: Json);
  f patch(self, url: string, body: Json);
  f request(self, method: string, url: string, body: bytes = b"", content_type: string = "");
  f download(self, url: string, path: string);
  f open(self, method: string, url: string, body: bytes = b"", content_type: string = "");
}

impl Requests for Client {
  // The client sending one more header.
  f with_header(self, name: string, value: string): Client =
    Client { base: self.base, headers: self.headers.push(Pair { name, value }), timeout: self.timeout, max_body: self.max_body, follow_redirects: self.follow_redirects }
  // The client sending this header in place of any of that name.
  f set_header(self, name: string, value: string): Client =
    Client { base: self.base, headers: __replaced(self.headers, name, value), timeout: self.timeout, max_body: self.max_body, follow_redirects: self.follow_redirects }
  f get(self, url: string, body: Json | NoBody): Task<Result<Response, HttpError>> = __maybe_with(self, "GET", url, body)
  f delete(self, url: string, body: Json | NoBody): Task<Result<Response, HttpError>> = __maybe_with(self, "DELETE", url, body)
  // `body` is sent as JSON.
  f post(self, url: string, body: Json): Task<Result<Response, HttpError>> =
    __request(self, "POST", url, stringify(body).to_bytes(), "application/json")
  f put(self, url: string, body: Json): Task<Result<Response, HttpError>> =
    __request(self, "PUT", url, stringify(body).to_bytes(), "application/json")
  f patch(self, url: string, body: Json): Task<Result<Response, HttpError>> =
    __request(self, "PATCH", url, stringify(body).to_bytes(), "application/json")
  // Any method and body. A `content_type` of "" sends none.
  f request(self, method: string, url: string, body: bytes, content_type: string): Task<Result<Response, HttpError>> =
    __request(self, method.to_uppercase(), url, body, content_type)
  // A `GET` whose body, if its status is a 2xx, is written to the file at `path` as it comes,
  // and not held: so it can be larger than `max_body`. It's written to `path` + ".part" first,
  // which is moved to `path` once it's all there. The response is given without its body, and
  // one with any other status is given as `get` gives it, with nothing written.
  f download(self, url: string, path: string): Task<Result<Response, HttpError>> = __download(self, url, path)
  // Sends a request, and gives its response once its status and headers have come, with
  // the body to read as it arrives. The client's `timeout` is for that much; the body's
  // reads have no limit, and `max_body` and `follow_redirects` don't apply. Close it when
  // done (`with let` does).
  f open(self, method: string, url: string, body: bytes, content_type: string): Task<Result<ResponseStream, HttpError>> =
    __open_stream(self, method, url, body, content_type)
}

f __maybe_with(client: Client, method: string, url: string, body: Json | NoBody): Task<Result<Response, HttpError>> =
  match body {
    NoBody {} => __request(client, method, url, b"", ""),
    Json json => __request(client, method, url, stringify(json).to_bytes(), "application/json"),
  }

// Where a request goes: an `http://` or `https://` URL taken apart, `host` with its port if
// it has one, `address` always with one. (A struct goes above what reads its fields, as
// `__open` does.)
struct Endpoint { secure: boolean, host: string, address: string, target: string }

// A request: the first, or one a redirect leads to. `count` is how many redirects led to it.
struct Hop { method: string, url: string, body: bytes, content_type: string, headers: [Pair], count: number }

// Where following redirects is: the request to send, and the last response.
struct Step { hop: Hop, response: Response }

f __request(client: Client, method: string, url: string, body: bytes, content_type: string): Task<Result<Response, HttpError>> =
  __follow(client, method, url, body, content_type, "")

// The request, and those its redirects lead to, all in the client's `timeout`. The body of a
// 2xx response is written to `file`, unless that's "".
f __follow(client: Client, method: string, url: string, body: bytes, content_type: string, file: string): Task<Result<Response, HttpError>> = {
  let start = now()
  let first = Hop { method, url: __whole(client.base, url), body, content_type, headers: client.headers, count: 0 }
  let last = while true |Step { hop: first, response: Response { status: 0, headers: [], body: b"" } }| |step| {
    let hop = step.hop
    let left = if client.timeout <= 0 { 0 } else { client.timeout - (now() - start) }
    let res =
      if client.timeout > 0 && left <= 0 {
        Result::Err { error: HttpError::Network { error: NetError::TimedOut { address: __parse_url(hop.url)?.address } } }?
      }
      else { __send(client, hop, left, file).await? }
    match __redirect(client, hop, res)? {
      Option::Some { value } => Step { hop: value, response: res },
      Option::None => break Step { hop, response: res },
    }
  }
  last.response
}

// `url`, after the client's `base` if it starts with `/`.
f __whole(base: string, url: string): string =
  if !url.starts_with("/") { url }
  else if base.ends_with("/") { base.slice(0, base.length() - 1) + url }
  else { base + url }

// One request, on a kept connection if there's one, in `timeout` milliseconds (0: no limit).
f __send(client: Client, hop: Hop, timeout: number, file: string): Task<Result<Response, HttpError>> = {
  let method = hop.method
  let whole = hop.url
  let to = __parse_url(whole)?
  let sent = __request_bytes(hop.headers, method, to, hop.body, hop.content_type)?
  match __kept(to.address, to.secure, timeout) {
    Option::None => __on_new(client, method, whole, to, sent, timeout, file).await?,
    Option::Some { value } => {
      let first = with let conn = value {
        let got = __exchange(conn, client, method, whole, sent, file).await
        // The server may close a connection it has heard nothing on just as a request is sent.
        // One that's safe to send twice is then sent again; the server may have acted on any
        // other, so only the program can say.
        let closed = match got {
          Result::Ok { value: answer } => false,
          Result::Err { error: HttpError::Network { error: NetError::TimedOut { address } } } => false,
          Result::Err { error } => !__answered(conn),
        }
        { got, again: closed && __repeatable(method), left: __time_left(conn) }
      }
      if first.again { __on_new(client, method, whole, to, sent, first.left, file).await? } else { first.got? }
    },
  }
}

// The request a redirect leads to, if `res` is one the client follows: to its `location`,
// taken as from `hop.url`. A 303 is answered with a `GET` (a `HEAD` stays one), and so is a 301
// or 302 to a `POST`, without the body; a 307 or 308 is the same request again. Going to
// another place (scheme, host or port) leaves out what says who's asking: `authorization`,
// `cookie`, `proxy-authorization` and `host`.
f __redirect(client: Client, hop: Hop, res: Response): Result<Option<Hop>, HttpError> = {
  let status = res.status
  let redirects = status == 301 || status == 302 || status == 303 || status == 307 || status == 308
  let location = match res.header("location") { Option::Some { value } => value.trim(), Option::None => "" }
  if !redirects || location == "" || client.follow_redirects <= 0 {
    Option::None
  }
  else if hop.count >= client.follow_redirects { Result::Err { error: HttpError::TooManyRedirects { url: hop.url } }? }
  else {
    let from = __parse_url(hop.url)?
    let url = __joined(hop.url, location)?
    let to = __parse_url(url)?
    let elsewhere = from.secure != to.secure || from.address.to_lowercase() != to.address.to_lowercase()
    let as_get = (status == 303 && hop.method != "HEAD") || ((status == 301 || status == 302) && hop.method == "POST")
    let headers = for h in hop.headers |[]| |kept| {
      let name = h.name.to_lowercase()
      let private = name == "authorization" || name == "cookie" || name == "proxy-authorization" || name == "host"
      if (as_get && name.starts_with("content-")) || (elsewhere && private) { kept } else { kept.push(h) }
    }
    Option::Some {
      value: Hop {
        method: if as_get { "GET" } else { hop.method },
        url,
        body: if as_get { b"" } else { hop.body },
        content_type: if as_get { "" } else { hop.content_type },
        headers,
        count: hop.count + 1,
      },
    }
  }
}

// A redirect's `location`, as a URL, taken as from `from` (`url::join`): whole, without
// a scheme (`//host/path`), a path, a query, or a path from where `from`'s ends.
f __joined(from: string, location: string): Result<string, HttpError> =
  match parse_url(from) {
    Result::Ok { value } => match join_url(value, location) {
      Result::Ok { value } => Result::Ok { value: value.to_string() },
      Result::Err { error } => Result::Err { error: HttpError::InvalidUrl { url: location } },
    },
    Result::Err { error } => Result::Err { error: HttpError::InvalidUrl { url: from } },
  }

// A download: `__follow` writing a 2xx's body to `path` + ".part", which is then moved to
// `path`. If it fails part of the way, what was written is removed.
f __download(client: Client, url: string, path: string): Task<Result<Response, HttpError>> = {
  let part = path + ".part"
  match __follow(client, "GET", url, b"", "", part).await {
    Result::Ok { value } => {
      if value.status >= 200 && value.status < 300 {
        // A 204 has no body, so nothing was written.
        let _ = if exists(part).await { __saved(rename(part, path).await)? } else { __saved(write_bytes(path, b"").await)? > 0 }
        value
      }
      else { value }
    },
    Result::Err { error } => {
      let _ = remove(part).await
      Result::Err { error }?
    },
  }
}

f __saved<T>(r: Result<T, FileError>): Result<T, HttpError> = match r {
  Result::Ok { value } => Result::Ok { value },
  Result::Err { error } => Result::Err { error: HttpError::File { error } },
}

// Whether a request with this method asks for the same thing sent twice as sent once.
f __repeatable(method: string): boolean =
  method == "GET" || method == "HEAD" || method == "PUT" || method == "DELETE" || method == "OPTIONS" || method == "TRACE"

// The exchange on a new connection, all of it in `timeout` milliseconds.
f __on_new(client: Client, method: string, url: string, to: Endpoint, sent: bytes, timeout: number, file: string): Task<Result<Response, HttpError>> =
  with let conn = __open(to, timeout).await? { __exchange(conn, client, method, url, sent, file).await? }

pub f __open(to: Endpoint, timeout: number): Task<Result<Connection, HttpError>> =
  if to.secure { __network(__connect_tls_within(to.address, timeout).await) }
  else { __network(__connect_within(to.address, timeout).await) }

// A response, and whether the connection it came on can take another request.
struct Exchanged { response: Response, reusable: boolean }

// Sends a request on `conn`, and reads its response. If `conn` can take another request it's
// given up for that, so closing it after does nothing.
f __exchange(conn: Connection, client: Client, method: string, url: string, sent: bytes, file: string): Task<Result<Response, HttpError>> = {
  let wrote = __network(conn.write(sent).await)
  // Even if it couldn't all be sent: a server may answer, and close, without reading it all.
  let got = __read_response(conn, url, method == "HEAD", client.max_body, file).await
  match got {
    Result::Ok { value } => {
      let sent_all = match wrote { Result::Ok { value: n } => true, Result::Err { error } => false }
      let _ = if value.reusable && sent_all { __keep(conn) } else { 0 }
      value.response
    },
    Result::Err { error } => {
      let _ = wrote?
      got?.response
    },
  }
}

f __network<T>(r: Result<T, NetError>): Result<T, HttpError> = match r {
  Result::Ok { value } => Result::Ok { value },
  Result::Err { error } => Result::Err { error: HttpError::Network { error } },
}

// `r`, of reading part of `url`'s response: one that ends too soon, or has a line too long to
// take, is the response's fault and not the network's. So is one over TLS that's cut off.
f __received<T>(r: Result<T, NetError>, url: string): Result<T, HttpError> = match r {
  Result::Ok { value } => Result::Ok { value },
  Result::Err { error: NetError::Closed } => Result::Err { error: HttpError::BadResponse { url, problem: "it ends in the middle of its body" } },
  Result::Err { error: NetError::Insecure { address, problem } } => Result::Err { error: HttpError::BadResponse { url, problem } },
  Result::Err { error: NetError::Failed { address, code } } => {
    if code == "EMSGSIZE" { Result::Err { error: HttpError::BadResponse { url, problem: "a line is too long" } } }
    else if code == "EBADMSG" { Result::Err { error: HttpError::BadResponse { url, problem: "its chunks don't parse" } } }
    else { Result::Err { error: HttpError::Network { error: NetError::Failed { address, code } } } }
  },
  Result::Err { error } => Result::Err { error: HttpError::Network { error } },
}

// `http://host:port/path?query`, or `https://...`, without its `#fragment`. Every character must be one a
// request can be written with.
pub f __parse_url(url: string): Result<Endpoint, HttpError> = {
  // Any other scheme is turned away before it's taken apart.
  let start = url.slice(0, 8).to_lowercase()
  if !(start == "https://" || start.starts_with("http://")) { Result::Err { error: HttpError::InvalidUrl { url } } }
  else {
    match parse_url(url) {
      Result::Ok { value } => __endpoint(value, url),
      Result::Err { error } => Result::Err { error: HttpError::InvalidUrl { url } },
    }
  }
}

// Where a request to `u` goes: an `http` or `https` URL with a host, no user or password, and
// only ASCII.
f __endpoint(u: Url, url: string): Result<Endpoint, HttpError> = {
  let secure = u.scheme == "https"
  let ascii = for b in url.to_bytes() |true| |ok| if b >= 127 { break false } else { ok }
  if (!secure && u.scheme != "http") || u.host == "" || u.user != "" || u.password != "" || !ascii {
    Result::Err { error: HttpError::InvalidUrl { url } }
  }
  else {
    let port = match u.port { Option::Some { value } => ":" + value, Option::None => "" }
    let host = u.host + port
    let address = if port != "" { host } else if secure { host + ":443" } else { host + ":80" }
    let path = if u.path.starts_with("/") { u.path } else { "/" + u.path }
    let target = if u.query == "" { path } else { path + "?" + u.query }
    Result::Ok { value: Endpoint { secure, host, address, target } }
  }
}

// Whether `name` can be a header's name, or a method.
pub f __is_token(name: string): boolean =
  name != "" && name.to_bytes().to_array().all(f (b) = b > 32 && b < 127 && b != 58)

// The first header that can't be sent: one with a line break, or whose name isn't one.
f __unsendable(headers: [Pair]): Option<Pair> =
  headers.find(f (h: Pair) = !__is_token(h.name) || h.value.contains("\r") || h.value.contains("\n"))

// Whether `h` says how its message is sent: where the body ends, and what becomes of the
// connection. That's for whoever writes the message.
f __frames(h: Pair): boolean = {
  let name = h.name.to_lowercase()
  name == "content-length" || name == "transfer-encoding" || name == "connection"
}

// The request as written. How the message is framed is the client's own business, so
// headers that say so are left out; the rest of `headers` win over what it would send.
f __request_bytes(headers: [Pair], method: string, to: Endpoint, body: bytes, content_type: string): Result<bytes, HttpError> = {
  match __unsendable(headers) {
    Option::Some { value } => Result::Err { error: HttpError::InvalidRequest { problem: "can't send the header `" + value.name + "`: it has a line break, or a name that isn't one" } },
    Option::None => {
      if !__is_token(method) { Result::Err { error: HttpError::InvalidRequest { problem: "not a method: " + method } } }
      else if content_type.contains("\r") || content_type.contains("\n") {
        Result::Err { error: HttpError::InvalidRequest { problem: "the content type has a line break" } }
      }
      else {
        let first = method + " " + to.target + " HTTP/1.1\r\n"
        let host = if __has(headers, "host") { first } else { first + "host: " + to.host + "\r\n" }
        let own = for h in headers |host| |acc| {
          if __frames(h) { acc } else { acc + h.name + ": " + h.value + "\r\n" }
        }
        let typed = if content_type == "" || __has(headers, "content-type") { own } else { own + "content-type: " + content_type + "\r\n" }
        let takes_body = method == "POST" || method == "PUT" || method == "PATCH"
        let sized = if takes_body || body.length() > 0 { typed + "content-length: " + body.length() + "\r\n" } else { typed }
        Result::Ok { value: (sized + "\r\n").to_bytes() + body }
      }
    },
  }
}

f __has(headers: [Pair], name: string): boolean = match __lookup(headers, name, true) {
  Option::Some { value } => true,
  Option::None => false,
}

// `keeps`: the server says nothing of closing the connection after it.
struct Answer { status: number, headers: [Pair], keeps: boolean }

// The body of a 2xx is written to `file`, unless that's "", and the response given without it.
f __read_response(conn: Connection, url: string, head_only: boolean, limit: number, file: string): Task<Result<Exchanged, HttpError>> = {
  let answer = __read_answer(conn, url).await?
  let chunked = match __lookup(answer.headers, "transfer-encoding", true) {
    Option::Some { value } => value.to_lowercase().ends_with("chunked"),
    Option::None => false,
  }
  // -1 when it doesn't say: the body is then all there is until the server closes.
  let length = match __lookup(answer.headers, "content-length", true) {
    Option::Some { value } => {
      let n = __digits(value)
      if n < 0 { Result::Err { error: HttpError::BadResponse { url, problem: "its content-length isn't a number" } }? } else { n }
    },
    Option::None => 0 - 1,
  }
  let bodiless = head_only || answer.status == 204 || answer.status == 304
  let body =
    if bodiless { b"" }
    else if file != "" && answer.status >= 200 && answer.status < 300 {
      let _ = __stream(conn, url, file, chunked, length).await?
      b""
    }
    else if chunked { __read_chunks(conn, url, limit).await? }
    else if length < 0 { __read_rest(conn, url, limit).await? }
    else if limit > 0 && length > limit { Result::Err { error: HttpError::TooLarge { url } }? }
    else if length == 0 { b"" }
    else { __received(conn.read_exact(length).await, url)? }
  // Only if it's sure where this response ended: one that says two ways could be read as
  // two by someone else.
  let ended = bodiless || chunked != (length >= 0)
  Exchanged { response: Response { status: answer.status, headers: answer.headers, body }, reusable: answer.keeps && ended }
}

// The status and headers, after any that only say one is coming (`100 Continue`).
f __read_answer(conn: Connection, url: string): Task<Result<Answer, HttpError>> = {
  let last = for i in 0..10 |Answer { status: 100, headers: [], keeps: false }| |acc, n| {
    let answer = __read_one_answer(conn, url).await?
    if answer.status < 200 { answer } else { break answer }
  }
  if last.status < 200 { Result::Err { error: HttpError::BadResponse { url, problem: "it never gave a final status" } }? }
  else { last }
}

pub f __read_one_answer(conn: Connection, url: string): Task<Result<Answer, HttpError>> = {
  let line = match __received(__read_line_within(conn, HEAD_LIMIT).await, url)? { Option::Some { value } => value, Option::None => "" }
  let parts = line.split(" ")
  let status = if parts.length() >= 2 && parts[0].starts_with("HTTP/1.") { __digits(parts[1]) } else { 0 }
  let head = if status < 100 || status > 599 { Head { headers: [], size: 0, status: 0 } } else { __read_headers(conn, line.length() + 2).await }
  let problem =
    if head.status == 200 { "" }
    else if line == "" { "the server closed without answering" }
    else if head.status == 0 { "it isn't HTTP/1.1" }
    else if head.status == 431 { "its headers are too long" }
    else { "its headers don't parse" }
  if head.status == 408 { Result::Err { error: HttpError::Network { error: NetError::TimedOut { address: conn.peer() } } }? }
  else if problem != "" { Result::Err { error: HttpError::BadResponse { url, problem } }? }
  else {
    let said = match __lookup(head.headers, "connection", true) { Option::Some { value } => value.to_lowercase(), Option::None => "" }
    Answer { status, headers: head.headers, keeps: parts[0] == "HTTP/1.1" && !said.contains("close") }
  }
}

f __read_rest(conn: Connection, url: string, limit: number): Task<Result<bytes, HttpError>> = {
  while true |b""| |data| {
    match __received(conn.read().await, url)? {
      Option::Some { value } => {
        if limit > 0 && data.length() + value.length() > limit { Result::Err { error: HttpError::TooLarge { url } }? }
        else { data + value }
      },
      Option::None => break data,
    }
  }
}

// A chunked body: chunks, each after its length in hex, to one of length 0; then perhaps
// more headers, and an empty line.
f __read_chunks(conn: Connection, url: string, limit: number): Task<Result<bytes, HttpError>> = {
  while true |b""| |data| {
    let size = __hex_digits(__chunk_line(conn, url).await?.split(";")[0].trim())
    if size < 0 { Result::Err { error: HttpError::BadResponse { url, problem: "a chunk's length isn't a number" } }? }
    else if size == 0 {
      let after = __read_headers(conn, 0).await
      break data
    }
    else if limit > 0 && data.length() + size > limit { Result::Err { error: HttpError::TooLarge { url } }? }
    else {
      let chunk = __received(conn.read_exact(size).await, url)?
      let end = __chunk_line(conn, url).await?
      if end != "" { Result::Err { error: HttpError::BadResponse { url, problem: "a chunk is longer than its length" } }? }
      else { data + chunk }
    }
  }
}

// The most of a body `__stream` reads at once.
let __PIECE = 1048576

// A body, written to `file` (made, or emptied) as it comes: by its chunks, its `length`, or
// (when that's -1) to the end of the connection.
f __stream(conn: Connection, url: string, file: string, chunked: boolean, length: number): Task<Result<number, HttpError>> =
  with let out = __saved(open(file, OpenMode::Write).await)? {
    if chunked { __stream_chunks(conn, url, out).await? }
    else if length < 0 { __stream_rest(conn, url, out).await? }
    else { __stream_exactly(conn, url, out, length).await? }
  }

// `n` bytes of a body, written to `out` a piece at a time.
f __stream_exactly(conn: Connection, url: string, out: File, n: number): Task<Result<number, HttpError>> =
  while true |0| |done| {
    if done >= n { break done }
    else {
      let piece = __received(conn.read_exact(if n - done > __PIECE { __PIECE } else { n - done }).await, url)?
      let _ = __saved(out.write(piece).await)?
      done + piece.length()
    }
  }

// The rest of what comes on the connection, written to `out` a piece at a time.
f __stream_rest(conn: Connection, url: string, out: File): Task<Result<number, HttpError>> =
  while true |0| |done| {
    match __received(__read_up_to(conn, __PIECE).await, url)? {
      Option::Some { value } => {
        let _ = __saved(out.write(value).await)?
        done + value.length()
      },
      Option::None => break done,
    }
  }

// A chunked body, written to `out`, read as `__read_chunks` reads one.
f __stream_chunks(conn: Connection, url: string, out: File): Task<Result<number, HttpError>> =
  while true |0| |done| {
    let size = __hex_digits(__chunk_line(conn, url).await?.split(";")[0].trim())
    if size < 0 { Result::Err { error: HttpError::BadResponse { url, problem: "a chunk's length isn't a number" } }? }
    else if size == 0 {
      let after = __read_headers(conn, 0).await
      break done
    }
    else {
      let _ = __stream_exactly(conn, url, out, size).await?
      let end = __chunk_line(conn, url).await?
      if end != "" { Result::Err { error: HttpError::BadResponse { url, problem: "a chunk is longer than its length" } }? }
      else { done + size }
    }
  }

f __chunk_line(conn: Connection, url: string): Task<Result<string, HttpError>> = {
  match __received(__read_line_within(conn, 1024).await, url)? {
    Option::Some { value } => value,
    Option::None => Result::Err { error: HttpError::BadResponse { url, problem: "it ends in the middle of its body" } }?,
  }
}

// A whole number written in up to 8 hex digits, or -1.
f __hex_digits(s: string): number =
  if s == "" || s.length() > 8 { 0 - 1 }
  else {
    for c in s.chars() |0| |n| {
      let d = __hex(c)
      if d < 0 { break 0 - 1 } else { n * 16 + d }
    }
  }

// The response as written: its status line, headers and `Content-Length`, then its body,
// unless it answers a `HEAD` (`head_only`). Headers of its own that say how it's sent are left
// out, as they are from a request: a `Client`'s response given as a handler's has those it
// came with. A `HEAD`'s can still say how long the body it doesn't have would be.
f __response_bytes(res: Response, close: boolean, head_only: boolean): bytes = {
  let status_line = "HTTP/1.1 " + res.status + " " + __reason(res.status) + "\r\n"
  let head = for h in res.headers |status_line| |acc| if __frames(h) { acc } else { acc + h.name + ": " + h.value + "\r\n" }
  let length = if head_only && res.body.length() == 0 {
    match __lookup(res.headers, "content-length", true) { Option::Some { value } => value, Option::None => "0" }
  } else { "" + res.body.length() }
  let sized = head + "content-length: " + length + "\r\n"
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
"##;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "http",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
