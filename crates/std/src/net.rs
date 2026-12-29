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

const SOURCE: &str = include_str!("../ds/net.ds");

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

/// `__net_start_tls(handle, host)`: TLS with the server `host` on a connection there is.
fn start_tls_ty() -> Ty {
  leaf(vec![Ty::number(), Ty::String(None)], outcome())
}

fn listen_ty() -> Ty {
  leaf(vec![Ty::String(None), Ty::String(None)], outcome())
}

/// `__net_connect_unix(path, ms)`: connects to the Unix socket at `path` (or `@` and an
/// abstract name, on Linux), its reads and writes failing `ms` milliseconds from now.
fn connect_unix_ty() -> Ty {
  leaf(vec![Ty::String(None), Ty::number()], outcome())
}

/// `__net_write_fds(handle, data, fds)`: `__net_write`, with the file descriptors `fds`
/// ("3,7") going with the bytes, over a Unix socket.
fn write_fds_ty() -> Ty {
  leaf(
    vec![Ty::number(), Ty::Bytes(None), Ty::String(None)],
    outcome(),
  )
}

/// `__net_fd(what, a)`: what's done with file descriptors, for `Fd` (see `net.c`).
fn fd_ty() -> Ty {
  leaf(vec![Ty::number(), Ty::number()], Ty::number())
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

/// `__net_secure(listener, cert, key)`: has the listener take TLS connections, with the PEM
/// certificate chain `cert` and its PEM private key `key`. "", or why not.
fn secure_ty() -> Ty {
  leaf(
    vec![Ty::number(), Ty::Bytes(None), Ty::Bytes(None)],
    Ty::String(None),
  )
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
    external("__net_start_tls", start_tls_ty),
    external("__net_lookup", lookup_ty),
    external("__net_connect_unix", connect_unix_ty),
    external("__net_listen_unix", lookup_ty),
    external("__net_write_fds", write_fds_ty),
    external("__net_fd", fd_ty),
    external("__net_listen", listen_ty),
    external("__net_accept", handle_ty),
    external("__net_read", read_ty),
    external("__net_write", write_ty),
    external("__net_close_write", handle_ty),
    external("__net_close", close_ty),
    external("__net_address", address_ty),
    external("__net_secure", secure_ty),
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
