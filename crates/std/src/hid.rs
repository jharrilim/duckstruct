//! Standard library `hid` module (`use hid::{ devices, Device }`): input devices and gadgets that speak HID,
//! as most that aren't disks, sound cards or network cards do, by the reports they send and take (see
//! docs/design/hid.md). Native only: a page has the browser's own, through `browser`.
//!
//! Two leaves, `net`'s (`NetOp::Hid` and `NetOp::HidNow`), for `hid.c`: `__hid` is all that's waited for, and gives
//! `net`'s outcome. What they do goes by a number, the same in `hid.c`. The rest is `hid.ds`: what a device's
//! descriptor says of it, and where a report's number is.

use tycheck::typed_hir::Ty;

use crate::net::external;
use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/hid.ds");

/// `__hid(what, device, path, data)`.
fn hid_ty() -> Ty {
  Ty::Function {
    params: vec![
      Ty::number(),
      Ty::number(),
      Ty::String(None),
      Ty::Bytes(None),
    ],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

/// `__hid_now(what, device, data)`: a hidden device's number, or whether it's done.
fn hid_now_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number(), Ty::number(), Ty::Bytes(None)],
    ret: Some(Box::new(Ty::number())),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "hid",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[external("__hid", hid_ty), external("__hid_now", hid_now_ty)],
};
