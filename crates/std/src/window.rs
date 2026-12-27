//! Standard library `window` module (`use window::{ Window, Event, Key }`): a window on the
//! screen, what's done with the keyboard and mouse in it, and showing images in it (see
//! docs/design/window.md). Native only (docs/design/targets.md).
//!
//! A `Window` is opaque: a handle into the runtime's table of open windows, which only this
//! module's code reads. The leaves are implemented by the LLVM backend, by name, in
//! `window.c`, over SDL 3, which a program loads when it opens its first window. None waits:
//! `gather` puts what has happened since the last time in its window's queue, `next` takes one
//! out, whose parts `field` and `text` give, and `wait` says how long it is until the next
//! frame, which the module then sleeps for.
//!
//! A hidden window has the same queue, and no SDL: `send` puts what a test says happened in it.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/window.ds");

/// A leaf's signature, written with a letter for each type: `n`umber, `s`tring, `b`ytes.
fn signature(params: &str, ret: char) -> Ty {
  let ty = |c| match c {
    's' => Ty::String(None),
    'b' => Ty::Bytes(None),
    _ => Ty::number(),
  };
  Ty::Function {
    params: params.chars().map(ty).collect(),
    ret: Some(Box::new(ty(ret))),
  }
}

const fn leaf(name: &'static str, signature: fn() -> Ty) -> ExternalDescriptor {
  ExternalDescriptor {
    name,
    backends: BackendSet::LLVM,
    signature,
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "window",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    leaf("__window_open", || signature("snnn", 'n')),
    leaf("__window_hidden", || signature("nnn", 'n')),
    leaf("__window_why", || signature("", 'n')),
    leaf("__window_message", || signature("", 's')),
    leaf("__window_close", || signature("n", 'n')),
    leaf("__window_is_open", || signature("n", 'n')),
    leaf("__window_gather", || signature("n", 'n')),
    leaf("__window_next", || signature("n", 'n')),
    leaf("__window_field", || signature("nn", 'n')),
    leaf("__window_text", || signature("n", 's')),
    leaf("__window_send", || signature("nnnnnnns", 'n')),
    leaf("__window_down", || signature("nn", 'n')),
    leaf("__window_show", || signature("nnnbn", 'n')),
    leaf("__window_shown", || signature("n", 'b')),
    leaf("__window_shown_size", || signature("nn", 'n')),
    leaf("__window_size", || signature("nn", 'n')),
    leaf("__window_title", || signature("ns", 'n')),
    leaf("__window_typing", || signature("nn", 'n')),
    leaf("__window_clipboard", || signature("n", 'b')),
    leaf("__window_copy", || signature("ns", 'n')),
    leaf("__window_wait", || signature("n", 'n')),
    leaf("__window_frame", || signature("n", 'n')),
  ],
};
