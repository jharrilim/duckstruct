//! Standard library `websocket` module: a WebSocket client (see docs/design/websocket.md).
//!
//! Natively it's over `net` and `http`: the connection starts as an HTTP request, and once
//! the server has agreed, `net.c` reads and writes whole messages on it (with `websocket.c`),
//! so a `receive` that's given up on loses nothing of one. Pings, closing and the rules about
//! text are here.
//!
//! In JavaScript it's over the browser's own `WebSocket`, which does all of that. A page can't
//! use `net` or `http`, so that's a source of its own.

use tycheck::typed_hir::Ty;

use crate::net::{external, outcome, read_ty};
use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

/// What both versions declare, so that they can't differ.
macro_rules! types {
  () => {
    r#"
// What `receive` gives. After a `Closed` there's nothing more.
pub enum Message {
  Text { text: string },
  Binary { data: bytes },
  Closed { code: number, reason: string },
}

pub opaque struct WebSocket { handle: number, url: string, protocol: string, max_message: number }

trait Messages {
  f receive(self): Task<Result<Message, WebSocketError>>;
  f send(self, text: string): Task<Result<number, WebSocketError>>;
  f send_bytes(self, data: bytes): Task<Result<number, WebSocketError>>;
  f finish(self, code: number = 1000, reason: string = ""): Task<boolean>;
  f protocol(self): string;
  f close(self): boolean;
}
"#
  };
}

macro_rules! connect {
  () => {
    r#"
pub f connect(
  url: string,
  protocols: [string] = [],
  timeout: number = 30000,
  max_message: number = 16777216,
): Task<Result<WebSocket, WebSocketError>> = {
"#
  };
}

/// The native version.
const SOURCE: &str = concat!(
  r#"
use net::{ Connection, __ws_open, __net_error }
use http::{ __parse_url, __open, __read_one_answer, __lookup, __is_token }

"#,
  types!(),
  r#"
// The limit on time ends once the server has agreed."#,
  connect!(),
  r#"  let start = url.slice(0, 6).to_lowercase()
  let known = start == "wss://" || start.starts_with("ws://")
  // It starts as a request to the same URL with `http` for `ws`.
  let to = match __parse_url(if known { "http" + url.slice(2) } else { "" }) {
    Result::Ok { value } => value,
    Result::Err { error } => Result::Err { error: WebSocketError::InvalidUrl { url } }?,
  }
  let bad = protocols.find(f (p) = !__is_token(p) || p.contains(","))
  let offered = match bad {
    Option::Some { value } => Result::Err { error: __refused(url, "`" + value + "` can't be the name of a protocol") }?,
    Option::None => if protocols.length() == 0 { "" } else { "sec-websocket-protocol: " + protocols.join(", ") + "\r\n" },
  }
  with let conn = __asked(__open(to, timeout).await, url)? {
    let key = __net_ws_key()
    let request = "GET " + to.target + " HTTP/1.1\r\nhost: " + to.host + "\r\nupgrade: websocket\r\nconnection: Upgrade\r\nsec-websocket-key: " + key + "\r\nsec-websocket-version: 13\r\n" + offered + "\r\n"
    let _ = match conn.write_text(request).await {
      Result::Ok { value } => value,
      Result::Err { error } => Result::Err { error: WebSocketError::Network { error } }?,
    }
    let answer = __asked(__read_one_answer(conn, url).await, url)?
    let says = f (name: string): string = match __lookup(answer.headers, name, true) {
      Option::Some { value } => value,
      Option::None => "",
    }
    let protocol = says("sec-websocket-protocol")
    let problem =
      if answer.status != 101 { "it answered with status ${answer.status}" }
      else if says("upgrade").to_lowercase() != "websocket" || !says("connection").to_lowercase().contains("upgrade") { "it didn't say it's a WebSocket" }
      else if says("sec-websocket-accept") != __net_ws_answer(key) { "its answer to the key is wrong" }
      else if says("sec-websocket-extensions") != "" { "it uses an extension nobody asked for" }
      else if protocol != "" && !protocols.contains(protocol) { "it picked a protocol that wasn't offered: " + protocol }
      else { "" }
    if problem != "" { Result::Err { error: __refused(url, problem) }? }
    else { WebSocket { handle: __ws_open(conn, 1), url, protocol, max_message } }
  }
}

f __refused(url: string, problem: string): WebSocketError = WebSocketError::Refused { url, problem }

// `r`, of asking for a WebSocket over HTTP.
f __asked<T>(r: Result<T, HttpError>, url: string): Result<T, WebSocketError> = match r {
  Result::Ok { value } => Result::Ok { value },
  Result::Err { error: HttpError::Network { error } } => Result::Err { error: WebSocketError::Network { error } },
  Result::Err { error: HttpError::BadResponse { url: same, problem } } => Result::Err { error: __refused(url, problem) },
  Result::Err { error } => Result::Err { error: __refused(url, error.message()) },
}

impl Messages for WebSocket {
  f receive(self) = __receive(self).await
  f send(self, text) = __sent(self, 1, text.to_bytes()).await
  f send_bytes(self, data) = __sent(self, 2, data).await
  f finish(self, code, reason) = __finish(self, code, reason).await
  f protocol(self) = self.protocol
  f close(self) = __net_ws_end(self.handle, __code_bytes(1000)) > 0
}

f __receive(ws: WebSocket): Task<Result<Message, WebSocketError>> = {
  // (The state is never the result: each way out of the loop has its own.)
  while true |Message::Closed { code: 1006, reason: "" }| |none| {
    let r = await __net_read(ws.handle, 4, ws.max_message)
    if !r.ok { Result::Err { error: __ended(ws, r.text) }? }
    // Nobody waits for the pong, so that giving up on this doesn't take it back.
    else if r.n == 9 { let _ = __net_ws_write(ws.handle, 10, r.data); none }
    else if r.n == 10 { none }
    else if r.n == 8 { break __closed(ws, r.data)? }
    else if r.n == 2 { break Message::Binary { data: r.data } }
    else if r.data.__text_error_at() >= 0 { Result::Err { error: __ended(ws, "WS 1007 a text message isn't UTF-8") }? }
    else { break Message::Text { text: r.data.to_text_lossy() } }
  }
}

f __finish(ws: WebSocket, code: number, reason: string): Task<boolean> = {
  if !__sendable(code) { __stop("a WebSocket can't be closed with the code ${code}") }
  if reason.to_bytes().length() > 123 { __stop("a WebSocket's reason to close can't be over 123 bytes") }
  let _ = __net_limit(ws.handle, 1, 5000)
  let wrote = await __net_ws_write(ws.handle, 8, __code_bytes(code) + reason.to_bytes())
  let _ = __net_limit(ws.handle, 0, 5000)
  let answered = if !wrote.ok { false } else {
    while true |false| |no| {
      let r = await __net_read(ws.handle, 4, ws.max_message)
      // Closed already: another task was receiving, and got the answer.
      if !r.ok { break r.text == "CLOSED" } else if r.n == 8 { break true } else { no }
    }
  }
  let _ = __net_ws_end(ws.handle, b"")
  answered
}

f __sent(ws: WebSocket, kind: number, data: bytes): Task<Result<number, WebSocketError>> = {
  let r = await __net_ws_write(ws.handle, kind, data)
  // It isn't closed here: why the other side went may still be there to receive.
  if r.ok { Result::Ok { value: data.length() } } else { Result::Err { error: __problem(ws, r.text) } }
}

// What's wrong, from the runtime's name for it.
f __problem(ws: WebSocket, text: string): WebSocketError =
  if text == "CLOSED" { WebSocketError::Finished { url: ws.url } }
  else if text.starts_with("WS 1") { WebSocketError::BadMessage { url: ws.url, problem: text.slice(8) } }
  else if text == "WS END" || text == "ECONNRESET" || text == "EPIPE" || text.starts_with("TLS ") { WebSocketError::Dropped { url: ws.url } }
  else { WebSocketError::Network { error: __net_error(text, ws.url, "") } }

// `__problem`, which ends the connection too, telling the other side of a rule it broke.
f __ended(ws: WebSocket, text: string): WebSocketError = {
  let code = if text.starts_with("WS 1") { match text.slice(3, 7).to_number() { Option::Some { value } => value, Option::None => 1002 } } else { 1002 }
  let _ = __net_ws_end(ws.handle, __code_bytes(code))
  __problem(ws, text)
}

// The other side's close, which is answered with the same code.
f __closed(ws: WebSocket, data: bytes): Result<Message, WebSocketError> = {
  let code = if data.length() >= 2 { data[0] * 256 + data[1] } else { 1005 }
  let reason = data.slice(2)
  if data.length() == 1 || (data.length() >= 2 && !__sendable(code)) { Result::Err { error: __ended(ws, "WS 1002 it closed with a code that isn't one") } }
  else if reason.__text_error_at() >= 0 { Result::Err { error: __ended(ws, "WS 1007 its reason to close isn't UTF-8") } }
  else {
    let _ = __net_ws_end(ws.handle, data.slice(0, 2))
    Result::Ok { value: Message::Closed { code, reason: reason.to_text_lossy() } }
  }
}

f __code_bytes(code: number): bytes = [(code - code % 256) / 256, code % 256].to_bytes()

// Whether a close can be sent with `code`. 1004, 1005 and 1006 can't: they're what a program is
// told when there was none.
f __sendable(code: number): boolean =
  code % 1 == 0 && ((code >= 1000 && code <= 1014 && !(code >= 1004 && code <= 1006)) || (code >= 3000 && code <= 4999))
"#
);

/// JavaScript's, over the browser's `WebSocket` (`js/websocket.js`).
const JS_SOURCE: &str = concat!(
  types!(),
  r#"
// A page isn't told why it couldn't connect, nor how large a message is until it's there.
"#,
  connect!(),
  r#"  let r = await __ws_connect(url, protocols, timeout, max_message)
  if r.ok { WebSocket { handle: r.n, url, protocol: r.text, max_message } }
  else {
    Result::Err { error:
      if r.n == 1 { WebSocketError::InvalidUrl { url } }
      else if r.n == 2 { WebSocketError::Network { error: NetError::TimedOut { address: r.text } } }
      else { WebSocketError::Refused { url, problem: r.text } }
    }?
  }
}

impl Messages for WebSocket {
  f receive(self) = __receive(self).await
  f send(self, text) = __sent(self, await __ws_send(self.handle, text), text.to_bytes().length())
  f send_bytes(self, data) = __sent(self, await __ws_send(self.handle, data), data.length())
  f finish(self, code, reason) = {
    if code != 1000 && !(code >= 3000 && code <= 4999 && code % 1 == 0) { __stop("a WebSocket can't be closed with the code ${code} by a web page") }
    if reason.to_bytes().length() > 123 { __stop("a WebSocket's reason to close can't be over 123 bytes") }
    let r = await __ws_finish(self.handle, code, reason, 5000)
    r.ok
  }
  f protocol(self) = self.protocol
  f close(self) = __ws_close(self.handle) > 0
}

f __receive(ws: WebSocket): Task<Result<Message, WebSocketError>> = {
  let r = await __ws_receive(ws.handle)
  if !r.ok { Result::Err { error: __problem(ws, r.text) } }
  else if r.n == 1 { Result::Ok { value: Message::Text { text: r.text } } }
  else if r.n == 2 { Result::Ok { value: Message::Binary { data: r.data } } }
  else { Result::Ok { value: Message::Closed { code: r.n, reason: r.text } } }
}

f __sent(ws: WebSocket, r: { ok: boolean, n: number, data: bytes, text: string }, length: number): Result<number, WebSocketError> =
  if r.ok { Result::Ok { value: length } } else { Result::Err { error: __problem(ws, r.text) } }

f __problem(ws: WebSocket, text: string): WebSocketError =
  if text == "CLOSED" { WebSocketError::Finished { url: ws.url } }
  else if text == "LARGE" { WebSocketError::BadMessage { url: ws.url, problem: "a message is too large" } }
  else { WebSocketError::Dropped { url: ws.url } }
"#
);

/// `__net_ws_write(handle, kind, data)`: a frame sent, in one piece.
fn write_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Number(None), Ty::Number(None), Ty::Bytes(None)],
    ret: Some(Box::new(outcome())),
  }
}

/// `__net_ws_end(handle, data)`: closes it, with a close holding `data`. 1, or 0 if it was
/// closed.
fn end_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Number(None), Ty::Bytes(None)],
    ret: Some(Box::new(Ty::Number(None))),
  }
}

fn key_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::String(None))),
  }
}

fn answer_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}

const fn in_js(name: &'static str, signature: fn() -> Ty) -> ExternalDescriptor {
  ExternalDescriptor {
    name,
    backends: BackendSet::JS,
    signature,
  }
}

fn function(params: Vec<Ty>, ret: Ty) -> Ty {
  Ty::Function {
    params,
    ret: Some(Box::new(ret)),
  }
}

/// `__ws_connect(url, protocols, timeout, max_message)`: the connection's number, and the
/// protocol as the text. Or what's wrong: 1 is the URL, 2 is that the address in the text
/// took too long, and 0 is what the text says.
fn js_connect_ty() -> Ty {
  let (text, number) = (Ty::String(None), Ty::Number(None));
  function(
    vec![text.clone(), Ty::array_of(text), number.clone(), number],
    outcome(),
  )
}

/// `__ws_receive(handle)`: a text (1), bytes (2), or the code it was closed with.
fn js_receive_ty() -> Ty {
  function(vec![Ty::Number(None)], outcome())
}

/// `__ws_send(handle, data)`: a string or bytes.
fn js_send_ty() -> Ty {
  let data = Ty::union(vec![Ty::String(None), Ty::Bytes(None)]);
  function(vec![Ty::Number(None), data], outcome())
}

/// `__ws_finish(handle, code, reason, ms)`: `ok` if the other side closed it too.
fn js_finish_ty() -> Ty {
  let number = || Ty::Number(None);
  function(vec![number(), number(), Ty::String(None), number()], outcome())
}

/// `__ws_close(handle)`: 1, or 0 if it was closed.
fn js_close_ty() -> Ty {
  function(vec![Ty::Number(None)], Ty::Number(None))
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "websocket",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: Some(JS_SOURCE),
  globals: &[],
  externals: &[
    external("__net_read", read_ty),
    external("__net_limit", crate::net::limit_ty),
    external("__net_ws_write", write_ty),
    external("__net_ws_end", end_ty),
    external("__net_ws_key", key_ty),
    external("__net_ws_answer", answer_ty),
    in_js("__ws_connect", js_connect_ty),
    in_js("__ws_receive", js_receive_ty),
    in_js("__ws_send", js_send_ty),
    in_js("__ws_finish", js_finish_ty),
    in_js("__ws_close", js_close_ty),
  ],
};
