//! Standard library `usb` module (`use usb::{ devices, Device }`): transfers to and from a USB device, for one that
//! no driver nor `hid` is for (see docs/design/usb.md). Native only: a page has the browser's own, through `browser`.
//!
//! Two leaves, `net`'s (`NetOp::Usb` and `NetOp::UsbNow`), for `usb.c`, as `hid`'s are. What they do goes by a number,
//! the same in `usb.c`. The rest is `usb.ds`: what a device's descriptors say of it, and what asks it something.

use tycheck::typed_hir::Ty;

use crate::net::external;
use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/usb.ds");

/// `__usb(what, device, a, b, n, data)`.
fn usb_ty() -> Ty {
  Ty::Function {
    params: vec![
      Ty::number(),
      Ty::number(),
      Ty::number(),
      Ty::number(),
      Ty::number(),
      Ty::Bytes(None),
    ],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

/// `__usb_now(what, device, a, data)`: a hidden device's number, or whether it's done.
fn usb_now_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number(), Ty::number(), Ty::number(), Ty::Bytes(None)],
    ret: Some(Box::new(Ty::number())),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "usb",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[external("__usb", usb_ty), external("__usb_now", usb_now_ty)],
};
