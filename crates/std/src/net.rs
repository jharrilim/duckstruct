//! Standard library `net` module: TCP connections and servers, and UDP sockets (see
//! docs/design/net.md).
//!
//! `connect`, `connect_tls`, `lookup`, `listen` and `bind` are async and give `Result`s, with a `NetError`
//! (which programs using the module get in their prelude) when they fail. A `Connection`, a
//! `Listener` and a `Socket` are opaque: a handle into the runtime's table of open sockets,
//! which only this module's code reads. Their methods are the module's traits, which come
//! with them.
//!
//! Native only (docs/design/targets.md). Addresses (`"host:port"`) are taken apart here.
//! Everything else is a built-in leaf the LLVM backend implements by name, in `net.c`: the async ones
//! give `{ ok, n, data, text }`, where `n` is a handle, a count of bytes, or 1 for the end
//! of what the other side sends, and `data` is bytes read (or a lookup's addresses, a line
//! each). `text` is, when it failed, the system's name for what went wrong
//! (`ECONNREFUSED`, ...), or `CLOSED` for a handle that's been closed, or for TLS, `TLS ` or
//! `UNTRUSTED ` and the problem in words;
//! and for a datagram received, who sent it.

use tycheck::typed_hir::Ty;
use tycheck::FxIndexMap;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
// `label` is the address errors name: the one connected or listened to as written, or an
// accepted connection's peer.
pub opaque struct Connection { handle: number, label: string }
pub opaque struct Listener { handle: number, label: string }
pub opaque struct Socket { handle: number, label: string }

// A datagram received: its bytes, and the address of the socket that sent it.
pub struct Datagram { data: bytes, from: string }

pub f connect(address: string): Task<Result<Connection, NetError>> = {
  let a = __address(address)
  if !a.ok { Result::Err { error: NetError::InvalidAddress { address } } }
  else {
    let r = await __net_connect(a.host, a.port, 0)
    if r.ok { Result::Ok { value: Connection { handle: r.n, label: address } } }
    else { Result::Err { error: __net_error(r.text, address, a.host) } }
  }
}

// `connect`, for `http`: gives up `ms` milliseconds from now, and what's read from and
// written to the connection fails with `TimedOut` from then on too. 0 is no limit.
pub f __connect_within(address: string, ms: number): Task<Result<Connection, NetError>> = {
  let a = __address(address)
  if !a.ok { Result::Err { error: NetError::InvalidAddress { address } } }
  else {
    let r = await __net_connect(a.host, a.port, ms)
    if r.ok { Result::Ok { value: Connection { handle: r.n, label: address } } }
    else { Result::Err { error: __net_error(r.text, address, a.host) } }
  }
}

// `__connect_within`, over TLS: the server must prove it's the host in `address`. Only a
// program that can reach this is linked with TLS.
pub f __connect_tls_within(address: string, ms: number): Task<Result<Connection, NetError>> = {
  let a = __address(address)
  if !a.ok { Result::Err { error: NetError::InvalidAddress { address } } }
  else {
    let r = await __net_connect_tls(a.host, a.port, ms)
    if r.ok { Result::Ok { value: Connection { handle: r.n, label: address } } }
    else { Result::Err { error: __net_error(r.text, address, a.host) } }
  }
}

// `connect`, over TLS: the server must prove it's the host in `address`. What's sent and read
// after that is as for any connection.
pub f connect_tls(address: string): Task<Result<Connection, NetError>> =
  __connect_tls_within(address, 0).await

// Done with `conn`, whose other side would take more: keeps it for `__kept` with the same
// address, or closes it if it can't be used again. It isn't to be used after. For `http`.
pub f __keep(conn: Connection): number = __net_keep(conn.handle, conn.label)

// A connection kept for `address` (over TLS, if `secure`), if there's one that's still
// open. Reads and writes fail with `TimedOut` `ms` milliseconds from now; 0 is no limit.
pub f __kept(address: string, secure: boolean, ms: number): Option<Connection> = {
  let handle = __net_take(address, if secure { 1 } else { 0 }, ms)
  if handle > 0 { Option::Some { value: Connection { handle, label: address } } } else { Option::None }
}

// How many milliseconds `conn`'s reads have before they fail, or 0 for no limit.
pub f __time_left(conn: Connection): number = __net_limit(conn.handle, 3, 0)

// Whether anything has arrived on `conn` since it was made, or given by `__kept`.
pub f __answered(conn: Connection): boolean = __net_limit(conn.handle, 4, 0) > 0

// Makes `conn` a WebSocket, of which this is the client (`side` 1) or the server (2): a handle
// of its own, so closing `conn` after does nothing. For `websocket`.
pub f __ws_open(conn: Connection, side: number): number = __net_ws_open(conn.handle, side)

pub f lookup(host: string): Task<Result<[string], NetError>> = {
  let r = await __net_lookup(host)
  if r.ok { Result::Ok { value: r.data.to_text_lossy().split("\n") } }
  else { Result::Err { error: __net_error(r.text, host, host) } }
}

pub f listen(address: string): Task<Result<Listener, NetError>> = {
  let a = __address(address)
  if !a.ok { Result::Err { error: NetError::InvalidAddress { address } } }
  else {
    let r = await __net_listen(a.host, a.port)
    if r.ok { Result::Ok { value: Listener { handle: r.n, label: address } } }
    else { Result::Err { error: __net_error(r.text, address, a.host) } }
  }
}

trait Stream {
  f read(self);
  f read_exact(self, n: number);
  f read_line(self);
  f read_to_end(self);
  f write(self, data: bytes);
  f write_text(self, text: string);
  f close_write(self);
  f close(self);
  f peer(self);
  f local(self);
}

impl Stream for Connection {
  f read(self): Task<Result<Option<bytes>, NetError>> = {
    let r = await __net_read(self.handle, 0, 0)
    if !r.ok { Result::Err { error: __net_error(r.text, self.label, "") } }
    else if r.n == 1 { Result::Ok { value: Option::None } }
    else { Result::Ok { value: Option::Some { value: r.data } } }
  }
  f read_exact(self, n: number): Task<Result<bytes, NetError>> = {
    let r = await __net_read(self.handle, 1, n)
    if r.ok { Result::Ok { value: r.data } }
    else { Result::Err { error: __net_error(r.text, self.label, "") } }
  }
  f read_line(self): Task<Result<Option<string>, NetError>> = {
    let r = await __net_read(self.handle, 2, 0)
    if r.ok { __line(r.data, r.n == 1) } else { Result::Err { error: __net_error(r.text, self.label, "") } }
  }
  f read_to_end(self): Task<Result<bytes, NetError>> = {
    let r = await __net_read(self.handle, 3, 0)
    if r.ok { Result::Ok { value: r.data } }
    else { Result::Err { error: __net_error(r.text, self.label, "") } }
  }
  f write(self, data: bytes): Task<Result<number, NetError>> = {
    let r = await __net_write(self.handle, data)
    if r.ok { Result::Ok { value: r.n } }
    else { Result::Err { error: __net_error(r.text, self.label, "") } }
  }
  f write_text(self, text: string): Task<Result<number, NetError>> = {
    let r = await __net_write(self.handle, text.to_bytes())
    if r.ok { Result::Ok { value: r.n } }
    else { Result::Err { error: __net_error(r.text, self.label, "") } }
  }
  f close_write(self): Task<Result<boolean, NetError>> = {
    let r = await __net_close_write(self.handle)
    if r.ok { Result::Ok { value: true } }
    else { Result::Err { error: __net_error(r.text, self.label, "") } }
  }
  f close(self): boolean = __net_close(self.handle) > 0
  f peer(self): string = __net_address(self.handle, 1)
  f local(self): string = __net_address(self.handle, 0)
}

trait Server {
  f accept(self);
  f address(self);
  f close(self);
}

impl Server for Listener {
  f accept(self): Task<Result<Connection, NetError>> = {
    let r = await __net_accept(self.handle)
    if r.ok { Result::Ok { value: Connection { handle: r.n, label: __net_address(r.n, 1) } } }
    else { Result::Err { error: __net_error(r.text, self.label, "") } }
  }
  f address(self): string = __net_address(self.handle, 0)
  f close(self): boolean = __net_close(self.handle) > 0
}

pub f bind(address: string): Task<Result<Socket, NetError>> = {
  let a = __address(address)
  if !a.ok { Result::Err { error: NetError::InvalidAddress { address } } }
  else {
    let r = await __net_bind(a.host, a.port)
    if r.ok { Result::Ok { value: Socket { handle: r.n, label: address } } }
    else { Result::Err { error: __net_error(r.text, address, a.host) } }
  }
}

trait Datagrams {
  f send_to(self, data: bytes, address: string);
  f receive(self);
  f address(self);
  f close(self);
}

impl Datagrams for Socket {
  // A name is looked up first, and sent to at its first address of the socket's kind
  // (IPv6 or not).
  f send_to(self, data: bytes, address: string): Task<Result<number, NetError>> = {
    let a = __address(address)
    if !a.ok { Result::Err { error: NetError::InvalidAddress { address } } }
    else {
      let found = await __net_lookup(a.host)
      if !found.ok { Result::Err { error: __net_error(found.text, address, a.host) } }
      else {
        let v6 = __net_address(self.handle, 0).starts_with("[")
        let host = __pick(found.data.to_text_lossy().split("\n"), v6)
        let r = await __net_send_to(self.handle, data, host, a.port)
        if r.ok { Result::Ok { value: r.n } }
        else { Result::Err { error: __net_error(r.text, address, a.host) } }
      }
    }
  }
  f receive(self): Task<Result<Datagram, NetError>> = {
    let r = await __net_receive(self.handle)
    if r.ok { Result::Ok { value: Datagram { data: r.data, from: r.text } } }
    else { Result::Err { error: __net_error(r.text, self.label, "") } }
  }
  f address(self): string = __net_address(self.handle, 0)
  f close(self): boolean = __net_close(self.handle) > 0
}

// `conn.read_line()`, failing with `EMSGSIZE` for a line longer than `limit` bytes as soon as
// that many have arrived, so no more of it is kept: what `http` reads requests with. 0 is no
// limit.
pub f __read_line_within(conn: Connection, limit: number): Task<Result<Option<string>, NetError>> = {
  let r = await __net_read(conn.handle, 2, limit)
  if r.ok { __line(r.data, r.n == 1) } else { Result::Err { error: __net_error(r.text, conn.label, "") } }
}

// Up to `n` bytes (more than 0), waiting for all `n` unless the connection ends first; `None`
// once nothing is left. Unlike `conn.read()`, how many reads something takes doesn't depend on
// how it arrives: what `http` streams a body to its end with.
pub f __read_up_to(conn: Connection, n: number): Task<Result<Option<bytes>, NetError>> = {
  let r = await __net_read(conn.handle, 5, n)
  if !r.ok { Result::Err { error: __net_error(r.text, conn.label, "") } }
  else if r.n == 1 { Result::Ok { value: Option::None } }
  else { Result::Ok { value: Option::Some { value: r.data } } }
}

// A line read, or `None` at the end.
f __line(data: bytes, end: boolean): Result<Option<string>, NetError> =
  if end { Result::Ok { value: Option::None } }
  else {
    let at = data.__text_error_at()
    if at < 0 { Result::Ok { value: Option::Some { value: data.to_text_lossy() } } }
    else { Result::Err { error: NetError::NotText { at } } }
  }

// `listener.accept()` waits while the system has no file handles left for a connection,
// rather than failing: for a server whose connections will close in time.
pub f __accept_patiently(listener: Listener): number = __net_limit(listener.handle, 2, 1)

// For modules built on this one (`http`): limits how long `conn` waits. The reads waiting
// `ms` milliseconds from now fail with `TimedOut`, however much has arrived by then, as do
// later ones that what has arrived can't answer, until the next limit is set. 0 is no limit.
pub f __limit_reads(conn: Connection, ms: number): number = __net_limit(conn.handle, 0, ms)

// Writes fail with `TimedOut` once the other side has taken nothing for `ms` milliseconds.
pub f __limit_writes(conn: Connection, ms: number): number = __net_limit(conn.handle, 1, ms)

// For `http`: from where its reads have got to, `conn`'s reads take only a response's body,
// of `n` bytes, or chunked (`n` -1) with the chunks' sizes taken out, and end where it does.
// A connection that ends before the body does fails them with `Closed`, and chunks that don't
// parse with `Failed` and the code `EBADMSG`. It can't be kept after.
pub f __frame_body(conn: Connection, n: number): number =
  if n < 0 { __net_limit(conn.handle, 6, 0) } else { __net_limit(conn.handle, 5, n) }

// For `http`'s streamed bodies: a pipe's two ends, as connections, `to` written and `from` read
// to its end once `to` is closed, and a number no other open pipe has. If one can't be made,
// both are closed handles, whose reads and writes fail with `Closed`, and the number is 0.
pub struct PipeEnds { from: Connection, to: Connection, id: number }
pub f __pipe(): PipeEnds = {
  let from = __net_limit(0, 7, 0)
  PipeEnds { from: Connection { handle: from, label: "a pipe" }, to: Connection { handle: __net_limit(from, 8, 0), label: "a pipe" }, id: from }
}

// The first of `addresses` that is IPv6 if `v6`, and IPv4 if not; or the first, if none is.
f __pick(addresses: [string], v6: boolean): string = {
  let fits = addresses.find(f (a) = a.contains(":") == v6)
  match fits {
    Option::Some { value } => value,
    Option::None => addresses[0],
  }
}

// `"host:port"`, or `"[v6 host]:port"`: its parts, and whether it is one. A port is a
// whole number from 0 to 65535, written in digits.
f __address(address: string) = {
  let bracketed = address.starts_with("[")
  let close = address.index_of("]")
  let parts = address.split(":")
  let host =
    if bracketed { if close > 0 { address.slice(1, close) } else { "" } }
    else if parts.length() == 2 { parts[0] }
    else { "" }
  let port =
    if bracketed {
      if close > 0 && address.slice(close + 1).starts_with(":") { address.slice(close + 2) } else { "" }
    }
    else if parts.length() == 2 { parts[1] }
    else { "" }
  let digits = port.chars().all(f (c) = "0123456789".contains(c))
  let sized = port.length() > 0 && (port.length() < 5 || (port.length() == 5 && port <= "65535"))
  { ok: host != "" && digits && sized, host, port }
}

pub f __net_error(code: string, address: string, host: string): NetError =
  if code == "ENOTFOUND" { NetError::NotFound { host } }
  else if code == "ECONNREFUSED" { NetError::Refused { address } }
  else if code == "ENETUNREACH" || code == "EHOSTUNREACH" { NetError::Unreachable { address } }
  else if code == "ETIMEDOUT" { NetError::TimedOut { address } }
  else if code == "ECONNRESET" || code == "EPIPE" { NetError::Reset { address } }
  else if code == "EADDRINUSE" { NetError::InUse { address } }
  else if code == "EACCES" || code == "EPERM" { NetError::Denied { address } }
  else if code == "CLOSED" { NetError::Closed }
  else if code.starts_with("UNTRUSTED ") { NetError::Untrusted { host, reason: code.slice(10) } }
  else if code.starts_with("TLS ") { NetError::Insecure { address, problem: code.slice(4) } }
  else { NetError::Failed { address, code } }
"#;

/// `{ ok, n, data, text }`: what an async leaf's task gives.
pub(crate) fn outcome() -> Ty {
  let mut fields = FxIndexMap::default();
  fields.insert("ok".to_string(), Ty::Boolean(None));
  fields.insert("n".to_string(), Ty::number());
  fields.insert("data".to_string(), Ty::Bytes(None));
  fields.insert("text".to_string(), Ty::String(None));
  Ty::Task(Box::new(Ty::Object(Some(fields))))
}

fn leaf(params: Vec<Ty>, ret: Ty) -> Ty {
  Ty::Function {
    params,
    ret: Some(Box::new(ret)),
  }
}

/// `__net_connect(host, port, ms)`, and `__net_connect_tls`: `ms` is how long it may take,
/// or 0.
fn connect_ty() -> Ty {
  leaf(
    vec![Ty::String(None), Ty::String(None), Ty::number()],
    outcome(),
  )
}

fn listen_ty() -> Ty {
  leaf(vec![Ty::String(None), Ty::String(None)], outcome())
}

fn lookup_ty() -> Ty {
  leaf(vec![Ty::String(None)], outcome())
}

pub(crate) fn handle_ty() -> Ty {
  leaf(vec![Ty::number()], outcome())
}

pub(crate) fn read_ty() -> Ty {
  leaf(
    vec![Ty::number(), Ty::number(), Ty::number()],
    outcome(),
  )
}

pub(crate) fn write_ty() -> Ty {
  leaf(vec![Ty::number(), Ty::Bytes(None)], outcome())
}

fn send_to_ty() -> Ty {
  leaf(
    vec![
      Ty::number(),
      Ty::Bytes(None),
      Ty::String(None),
      Ty::String(None),
    ],
    outcome(),
  )
}

pub(crate) fn close_ty() -> Ty {
  leaf(vec![Ty::number()], Ty::number())
}

/// `__net_log(text)`: writes `text` and a newline to stderr, and gives 1. Not one of
/// `net`'s own: it's for modules built on it (`http`, a handler's error).
fn log_ty() -> Ty {
  leaf(vec![Ty::String(None)], Ty::number())
}

/// `__net_limit(handle, what, n)`: how long a connection's reads (`what` 0) or writes (1)
/// may wait, or whether a listener waits for file handles (2). Gives 1, or 0 for a closed
/// handle. Or asks about a connection: how long its reads have left (3), and whether anything
/// has arrived (4); or has its reads take only a response's body, of `n` bytes (5) or chunked
/// (6). Or makes a pipe, giving its read end (7), whose write end it then gives (8). For
/// `http`, through `__limit_reads` and the like.
pub(crate) fn limit_ty() -> Ty {
  leaf(
    vec![Ty::number(), Ty::number(), Ty::number()],
    Ty::number(),
  )
}

/// `__net_keep(handle, place)`: 1, or 0 for a connection closed instead.
fn keep_ty() -> Ty {
  leaf(vec![Ty::number(), Ty::String(None)], Ty::number())
}

/// `__net_take(place, secure, ms)`: a handle, or 0.
fn take_ty() -> Ty {
  leaf(
    vec![Ty::String(None), Ty::number(), Ty::number()],
    Ty::number(),
  )
}

/// `__net_ws_open(handle, side)`: the WebSocket's handle, or 0.
fn ws_open_ty() -> Ty {
  leaf(vec![Ty::number(), Ty::number()], Ty::number())
}

fn address_ty() -> Ty {
  leaf(vec![Ty::number(), Ty::number()], Ty::String(None))
}

/// The leaves, with what each is called and its signature.
pub(crate) const fn external(name: &'static str, signature: fn() -> Ty) -> ExternalDescriptor {
  ExternalDescriptor {
    name,
    backends: BackendSet::ALL,
    signature,
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "net",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    external("__net_connect", connect_ty),
    external("__net_connect_tls", connect_ty),
    external("__net_lookup", lookup_ty),
    external("__net_listen", listen_ty),
    external("__net_accept", handle_ty),
    external("__net_read", read_ty),
    external("__net_write", write_ty),
    external("__net_close_write", handle_ty),
    external("__net_close", close_ty),
    external("__net_address", address_ty),
    external("__net_bind", listen_ty),
    external("__net_send_to", send_to_ty),
    external("__net_receive", handle_ty),
    external("__net_log", log_ty),
    external("__net_limit", limit_ty),
    external("__net_keep", keep_ty),
    external("__net_take", take_ty),
    external("__net_ws_open", ws_open_ty),
  ],
};
