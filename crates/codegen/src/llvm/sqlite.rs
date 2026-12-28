//! SQLite for the `sqlite` module (see docs/design/sqlite.md). A C runtime, `sqlite.c`,
//! keeps the table of open databases and calls SQLite, which is bundled: its source is
//! in `vendor/sqlite`. Both are linked into a program that calls any of it, and only then.
//!
//! Each leaf is a call of the C function `ds_sqlite_<op>`, which returns when it's done.
//! Numbers are passed as doubles, strings and bytes as their counted blocks, which the
//! runtime only reads. One that gives a string or bytes makes it with
//! `ds_sqlite_block(text, length)`, defined here, and it belongs to the caller.

use inkwell::builder::Builder;
use inkwell::module::Module;
use inkwell::types::BasicMetadataTypeEnum;
use inkwell::values::{BasicMetadataValueEnum, BasicValueEnum};

use super::mir::SqliteOp;
use super::net::Net;
use super::Kind;

/// The C runtime, which a program that calls it is linked with.
pub const RUNTIME_C: &str = include_str!("sqlite.c");
/// SQLite itself, and its header, which the runtime includes.
pub const SQLITE_C: &str = include_str!("../../vendor/sqlite/sqlite3.c");
pub const SQLITE_H: &str = include_str!("../../vendor/sqlite/sqlite3.h");

pub(super) const BLOCK: &str = "ds_sqlite_block";

/// Whether `module` calls any of the runtime.
pub(super) fn is_used(module: &Module) -> bool {
  module.get_functions().any(|f| {
    let name = f.get_name().to_string_lossy();
    name.starts_with("ds_sqlite_") && name != BLOCK && super::module::uses(module, &name)
  })
}

/// A leaf's call, with its arguments' values. `c` is the program's side of C calls.
pub(crate) fn emit<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  op: SqliteOp,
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
  let name = format!("ds_sqlite_{}", op.name());
  let args: Vec<BasicMetadataValueEnum<'ctx>> = args.iter().map(|&a| a.into()).collect();
  c.call(b, c.external(&name, ty), &args)?
    .ok_or_else(|| format!("{} gave no value", name))
}
