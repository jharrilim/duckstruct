//! Channels' built-in methods (docs/design/channels.md). What's in a channel changes as the
//! program runs, so nothing here is ever worked out while checking: no `_evaluate` gives a
//! value. `send`, `recv` and `close` are the prelude's, written with these.

use tycheck::typed_hir::Ty;

/// What the channel carries.
fn carries(recv: &Ty) -> Option<&Ty> {
  match recv {
    Ty::Channel(t) => Some(t),
    _ => None,
  }
}

fn function(params: Vec<Ty>, ret: Ty) -> Option<Ty> {
  Some(Ty::Function {
    params,
    ret: Some(Box::new(ret)),
  })
}

pub(super) fn unknown(_recv: &Ty, _args: &[Ty]) -> Option<Ty> {
  None
}

/// How many values are in it, waiting for a `recv`.
pub(super) fn length_signature(recv: &Ty) -> Option<Ty> {
  carries(recv)?;
  function(vec![], Ty::i32())
}

/// Puts a value at the back: `true`, or `false` if it's closed, when it's dropped.
pub(super) fn send_signature(recv: &Ty) -> Option<Ty> {
  function(vec![carries(recv)?.clone()], Ty::Boolean(None))
}

/// Takes the value at the front. There must be one.
pub(super) fn take_signature(recv: &Ty) -> Option<Ty> {
  function(vec![], carries(recv)?.clone())
}

/// Whether it's been closed.
pub(super) fn closed_signature(recv: &Ty) -> Option<Ty> {
  carries(recv)?;
  function(vec![], Ty::Boolean(None))
}

/// Claims the value at the front, for the `__take` after it: `true`, or `false` if there's
/// none left that isn't claimed already. (Between threads, a `length` and a `__take` after it
/// could find another thread took the value between them.)
pub(super) fn claim_signature(recv: &Ty) -> Option<Ty> {
  carries(recv)?;
  function(vec![], Ty::Boolean(None))
}

/// Closes it: `true`, or `false` if it was closed already.
pub(super) fn close_signature(recv: &Ty) -> Option<Ty> {
  carries(recv)?;
  function(vec![], Ty::Boolean(None))
}

/// A task that ends when a value is sent or the channel is closed, whichever comes first.
pub(super) fn wait_signature(recv: &Ty) -> Option<Ty> {
  carries(recv)?;
  function(vec![], crate::net::outcome())
}
