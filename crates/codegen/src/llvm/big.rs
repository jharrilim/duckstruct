//! Big integers, for the `big` module (see docs/design/big.md). A C runtime, `big.c`, does the
//! arithmetic. It's linked into a program that uses one of the module's leaves, and only then.
//!
//! Each leaf is a call of the C function `ds_big_<op>`. A number is passed as the bytes that `big.c`
//! says it is, which are only read. One that gives such bytes or a string makes them with
//! `ds_big_block(data, length)`, defined here, and they belong to the caller. A count is a double,
//! and what's from or to an `i64` or a `u64` is one.

use inkwell::builder::Builder;
use inkwell::types::{BasicMetadataTypeEnum, BasicType, BasicTypeEnum};
use inkwell::values::{BasicMetadataValueEnum, BasicValueEnum};

use super::mir::BigOp;
use super::net::Net;
use super::Kind;

/// The C runtime, which a program using `big` is linked with.
pub const RUNTIME_C: &str = include_str!("big.c");

pub(super) const BLOCK: &str = "ds_big_block";

/// The C functions of the leaves: a program that calls one needs the runtime.
pub fn functions() -> impl Iterator<Item = String> {
  BigOp::ALL
    .into_iter()
    .map(|op| format!("ds_big_{}", op.name()))
}

/// A leaf's call, with its arguments' values. `c` is the program's side of C calls.
pub(crate) fn emit<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  op: BigOp,
  args: &[BasicValueEnum<'ctx>],
) -> Result<BasicValueEnum<'ctx>, String> {
  c.block(BLOCK)?;
  let of = |kind: Kind| -> BasicTypeEnum<'ctx> {
    match kind {
      Kind::Number => c.context.f64_type().into(),
      Kind::Num(_) => c.context.i64_type().into(),
      _ => c.ptr_t().into(),
    }
  };
  let params: Vec<BasicMetadataTypeEnum<'ctx>> =
    op.params().iter().map(|k| of(*k).into()).collect();
  let ty = of(op.gives()).fn_type(&params, false);
  let name = format!("ds_big_{}", op.name());
  let args: Vec<BasicMetadataValueEnum<'ctx>> = args.iter().map(|&a| a.into()).collect();
  c.call(b, c.external(&name, ty), &args)?
    .ok_or_else(|| format!("{} gave no value", name))
}
