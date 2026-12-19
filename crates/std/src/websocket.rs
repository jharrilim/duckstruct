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

// Each version is `websocket.types.ds`, the types both declare, so that they can't differ,
// then its own code. Both start that with the same `connect` header, which
// `tests::both_versions_connect_alike` keeps the same.

/// The native version.
const SOURCE: &str = concat!(
  include_str!("../ds/websocket.types.ds"),
  include_str!("../ds/websocket.native.ds")
);

/// JavaScript's, over the browser's `WebSocket` (`js/websocket.js`).
const JS_SOURCE: &str = concat!(
  include_str!("../ds/websocket.types.ds"),
  include_str!("../ds/websocket.js.ds")
);

/// `__net_ws_write(handle, kind, data)`: a frame sent, in one piece.
fn write_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number(), Ty::number(), Ty::Bytes(None)],
    ret: Some(Box::new(outcome())),
  }
}

/// `__net_ws_end(handle, data)`: closes it, with a close holding `data`. 1, or 0 if it was
/// closed.
fn end_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number(), Ty::Bytes(None)],
    ret: Some(Box::new(Ty::number())),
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
  let (text, number) = (Ty::String(None), Ty::number());
  function(
    vec![text.clone(), Ty::array_of(text), number.clone(), number],
    outcome(),
  )
}

/// `__ws_receive(handle)`: a text (1), bytes (2), or the code it was closed with.
fn js_receive_ty() -> Ty {
  function(vec![Ty::number()], outcome())
}

/// `__ws_send(handle, data)`: a string or bytes.
fn js_send_ty() -> Ty {
  let data = Ty::union(vec![Ty::String(None), Ty::Bytes(None)]);
  function(vec![Ty::number(), data], outcome())
}

/// `__ws_finish(handle, code, reason, ms)`: `ok` if the other side closed it too.
fn js_finish_ty() -> Ty {
  let number = || Ty::number();
  function(vec![number(), number(), Ty::String(None), number()], outcome())
}

/// `__ws_close(handle)`: 1, or 0 if it was closed.
fn js_close_ty() -> Ty {
  function(vec![Ty::number()], Ty::number())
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

#[cfg(test)]
mod tests {
  /// The `connect` header in `text`: from `pub f connect(` up to its body.
  fn connect_header(text: &str) -> &str {
    let start = text.find("pub f connect(").expect("declares `connect`");
    let end = start + text[start..].find("= {").expect("`connect` has a body");
    &text[start..end]
  }

  #[test]
  fn both_versions_connect_alike() {
    let native = include_str!("../ds/websocket.native.ds");
    let js = include_str!("../ds/websocket.js.ds");
    assert_eq!(connect_header(native), connect_header(js));
  }
}
