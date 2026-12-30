//! Hashes for the `crypto` module (see docs/design/crypto.md). A C runtime, `crypto.c`, calls
//! the bundled Mbed TLS (`llvm::mbedtls`). Both are linked into a program that uses one of
//! the module's leaves, and only then.
//!
//! Each leaf is a call of the C function `ds_crypto_<op>`, which returns when it's done.
//! Bytes are passed as their counted blocks, which the runtime only reads. One that gives
//! bytes makes them with `ds_crypto_block(data, length)`, defined here, and they belong to
//! the caller; `equal` gives 1 or 0, as a double.
//!
//! SHA-1 that looks for collision attacks is Marc Stevens' and Dan Shumow's
//! `sha1collisiondetection`, which is bundled: its source is in `vendor/sha1dc`. It's linked
//! into a program that makes such a hash (`CHECKED`), whose `crypto.c` is compiled with
//! `DS_SHA1DC`.

use inkwell::builder::Builder;
use inkwell::types::BasicMetadataTypeEnum;
use inkwell::values::{BasicMetadataValueEnum, BasicValueEnum};

use super::mir::CryptoOp;
use super::net::Net;
use super::Kind;

/// The C runtime, which a program using `crypto` is linked with.
pub const RUNTIME_C: &str = include_str!("crypto.c");
/// SHA-1 and SHA-256 with the processor's own instructions, linked with it.
pub const SHA_C: &str = include_str!("sha.c");

/// `sha1collisiondetection`'s files, unchanged, by their names in its source.
pub const SHA1DC: [(&str, &str); 4] = [
  ("sha1.c", include_str!("../../vendor/sha1dc/sha1.c")),
  ("sha1.h", include_str!("../../vendor/sha1dc/sha1.h")),
  (
    "ubc_check.c",
    include_str!("../../vendor/sha1dc/ubc_check.c"),
  ),
  (
    "ubc_check.h",
    include_str!("../../vendor/sha1dc/ubc_check.h"),
  ),
];

/// The C function that starts a SHA-1 that looks for collision attacks.
pub const CHECKED: &str = "ds_crypto_start_checked";

pub(super) const BLOCK: &str = "ds_crypto_block";

/// The C functions of the leaves: a program that calls one needs the runtime.
pub fn functions() -> impl Iterator<Item = String> {
  CryptoOp::ALL
    .into_iter()
    .map(|op| format!("ds_crypto_{}", op.name()))
    .chain([JOBS.to_string()])
}

/// The password hashing leaf's C function, a `net` leaf (`NetOp::Kdf`): a program that
/// calls it is compiled with `DS_CRYPTO`, with `net.c`, for the helper thread it runs on.
pub const JOBS: &str = "ds_net_kdf";

/// A leaf's call, with its arguments' values. `c` is the program's side of C calls.
pub(crate) fn emit<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  op: CryptoOp,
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
  let name = format!("ds_crypto_{}", op.name());
  let args: Vec<BasicMetadataValueEnum<'ctx>> = args.iter().map(|&a| a.into()).collect();
  c.call(b, c.external(&name, ty), &args)?
    .ok_or_else(|| format!("{} gave no value", name))
}
