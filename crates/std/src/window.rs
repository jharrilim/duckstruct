//! Standard library `window` module (`use window::{ Window, Event, Key }`): a window on the
//! screen, what's done with the keyboard, mouse and gamepads in it, and showing images in it (see
//! docs/design/window.md): natively SDL's, and in JavaScript a canvas in the page.
//!
//! A `Window` is opaque: a handle into the runtime's table of open windows, which only this
//! module's code reads. Natively the leaves are the LLVM backend's, by name, in
//! `window.c`, over SDL 3, which a program loads when it opens its first window. None waits:
//! `gather` puts what has happened since the last time in its window's queue, `next` takes one
//! out, whose parts `field` and `text` give, and `wait` says how long it is until the next
//! frame, which the module then sleeps for.
//!
//! In JavaScript they're `js/window.js`'s, which has the same numbers for everything. There the
//! browser says when the next frame is, so that's a leaf to wait for, `turn`, and not `wait`
//! (`window.js.ds` and `window.native.ds`).
//!
//! A hidden window has the same queue, and no SDL nor canvas: `send` puts what a test says happened in it.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = concat!(
  include_str!("../ds/window.native.ds"),
  include_str!("../ds/window.ds")
);
const JS_SOURCE: &str = concat!(
  include_str!("../ds/window.js.ds"),
  include_str!("../ds/window.ds")
);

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
    backends: BackendSet::ALL,
    signature,
  }
}

/// `__window_turn(window)`: a task, as `__time_sleep` is.
fn turn_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "window",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: Some(JS_SOURCE),
  globals: &[],
  externals: &[
    leaf("__window_open", || signature("snnnn", 'n')),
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
    leaf("__window_preference", || signature("nn", 'n')),
    leaf("__window_title", || signature("ns", 'n')),
    leaf("__window_typing", || signature("nn", 'n')),
    leaf("__window_typing_at", || signature("nnnn", 'n')),
    leaf("__window_set_cursor", || signature("nn", 'n')),
    leaf("__window_cursor", || signature("n", 'n')),
    leaf("__window_set_visible", || signature("nn", 'n')),
    leaf("__window_visible", || signature("n", 'n')),
    leaf("__window_clipboard", || signature("n", 'b')),
    leaf("__window_copy", || signature("ns", 'n')),
    leaf("__window_describes", || signature("n", 'n')),
    leaf("__window_describe", || signature("ns", 'n')),
    leaf("__window_described", || signature("n", 's')),
    leaf("__window_keep_described", || signature("n", 'n')),
    leaf("__window_descriptions", || signature("n", 'n')),
    leaf("__window_system", || signature("nn", 'n')),
    leaf("__window_pad", || signature("nnn", 'n')),
    leaf("__window_pad_name", || signature("nn", 's')),
    leaf("__window_rumble", || signature("nnnnn", 'n')),
    ExternalDescriptor {
      name: "__window_wait",
      backends: BackendSet::LLVM,
      signature: || signature("n", 'n'),
    },
    ExternalDescriptor {
      name: "__window_turn",
      backends: BackendSet::JS,
      signature: turn_ty,
    },
    leaf("__window_frame", || signature("n", 'n')),
  ],
};
