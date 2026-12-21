//! zlib for the `compress` module (see docs/design/compress.md). A C runtime, `compress.c`,
//! calls zlib, which is bundled: its source is in `vendor/zlib`. Both are linked into a
//! program that uses the module, and only then.
//!
//! Each leaf is a call of the C function `ds_compress_<op>`, which returns when it's done.
//! Numbers are passed as doubles, and bytes as their counted blocks, which the runtime only
//! reads. One that gives bytes or a string makes it with `ds_compress_block(data, length)`,
//! defined here, and it belongs to the caller.

use inkwell::builder::Builder;
use inkwell::types::BasicMetadataTypeEnum;
use inkwell::values::{BasicMetadataValueEnum, BasicValueEnum};

use super::mir::CompressOp;
use super::net::Net;
use super::Kind;

/// The C runtime, which a program using `compress` is linked with.
pub const RUNTIME_C: &str = include_str!("compress.c");

/// zlib's C files and headers, unchanged, by their names in its source.
pub const ZLIB: [(&str, &str); 19] = [
  ("adler32.c", include_str!("../../vendor/zlib/adler32.c")),
  ("crc32.c", include_str!("../../vendor/zlib/crc32.c")),
  ("crc32.h", include_str!("../../vendor/zlib/crc32.h")),
  ("deflate.c", include_str!("../../vendor/zlib/deflate.c")),
  ("deflate.h", include_str!("../../vendor/zlib/deflate.h")),
  ("gzguts.h", include_str!("../../vendor/zlib/gzguts.h")),
  ("inffast.c", include_str!("../../vendor/zlib/inffast.c")),
  ("inffast.h", include_str!("../../vendor/zlib/inffast.h")),
  ("inffixed.h", include_str!("../../vendor/zlib/inffixed.h")),
  ("inflate.c", include_str!("../../vendor/zlib/inflate.c")),
  ("inflate.h", include_str!("../../vendor/zlib/inflate.h")),
  ("inftrees.c", include_str!("../../vendor/zlib/inftrees.c")),
  ("inftrees.h", include_str!("../../vendor/zlib/inftrees.h")),
  ("trees.c", include_str!("../../vendor/zlib/trees.c")),
  ("trees.h", include_str!("../../vendor/zlib/trees.h")),
  ("zconf.h", include_str!("../../vendor/zlib/zconf.h")),
  ("zlib.h", include_str!("../../vendor/zlib/zlib.h")),
  ("zutil.c", include_str!("../../vendor/zlib/zutil.c")),
  ("zutil.h", include_str!("../../vendor/zlib/zutil.h")),
];

pub(super) const BLOCK: &str = "ds_compress_block";

/// The C functions of the leaves: a program that calls one needs the runtime and zlib.
pub fn functions() -> impl Iterator<Item = String> {
  CompressOp::ALL
    .into_iter()
    .map(|op| format!("ds_compress_{}", op.name()))
}

/// A leaf's call, with its arguments' values. `c` is the program's side of C calls.
pub(crate) fn emit<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  op: CompressOp,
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
  let name = format!("ds_compress_{}", op.name());
  let args: Vec<BasicMetadataValueEnum<'ctx>> = args.iter().map(|&a| a.into()).collect();
  c.call(b, c.external(&name, ty), &args)?
    .ok_or_else(|| format!("{} gave no value", name))
}
