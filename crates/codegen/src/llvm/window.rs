//! The screen for the `window` module (see docs/design/window.md). A C runtime, `window.c`,
//! keeps the table of open windows, what has happened in each, and calls SDL, which it loads
//! when the program opens its first one. It's linked into a program that uses the module, and
//! only then.
//!
//! Each leaf is a call of the C function `ds_window_<op>`, which returns when it's done.
//! Numbers are passed as doubles, strings and bytes as their counted blocks, which the
//! runtime only reads. One that gives a string or bytes makes it with
//! `ds_window_block(text, length)`, defined here, and it belongs to the caller.

use inkwell::builder::Builder;
use inkwell::types::BasicMetadataTypeEnum;
use inkwell::values::{BasicMetadataValueEnum, BasicValueEnum};

use super::mir::WindowOp;
use super::net::Net;
use super::Kind;

/// The C runtime, which a program using `window` is linked with.
pub const RUNTIME_C: &str = concat!(
  "#define RUNTIME \"window\"\n#define NEEDS \"windows\"\n",
  include_str!("sdl.c"),
  include_str!("preferences.c"),
  include_str!("window.c")
);

pub(super) const BLOCK: &str = "ds_window_block";

/// A leaf's call, with its arguments' values. `c` is the program's side of C calls.
pub(crate) fn emit<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  op: WindowOp,
  args: &[BasicValueEnum<'ctx>],
) -> Result<BasicValueEnum<'ctx>, String> {
  c.block(BLOCK)?;
  let (f64_t, ptr_t) = (c.context.f64_type(), c.ptr_t());
  let params: Vec<BasicMetadataTypeEnum<'ctx>> = op
    .params()
    .iter()
    .map(|k| match k {
      Kind::Number => f64_t.into(),
      _ => ptr_t.into(),
    })
    .collect();
  let ty = match op.gives() {
    Kind::Number => f64_t.fn_type(&params, false),
    _ => ptr_t.fn_type(&params, false),
  };
  let name = format!("ds_window_{}", op.name());
  let args: Vec<BasicMetadataValueEnum<'ctx>> = args.iter().map(|&a| a.into()).collect();
  c.call(b, c.external(&name, ty), &args)?
    .ok_or_else(|| format!("{} gave no value", name))
}
