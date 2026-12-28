//! Sounds for the `audio` module (see docs/design/audio.md). A C runtime, `audio.c`, keeps the tables of
//! open speakers and of what's playing on them, and calls SDL, which mixes it. It's linked into a program that
//! uses the module, and only then.
//!
//! Its leaves are called as `window`'s are (`llvm::window`).

use inkwell::builder::Builder;
use inkwell::types::BasicMetadataTypeEnum;
use inkwell::values::{BasicMetadataValueEnum, BasicValueEnum};

use super::mir::AudioOp;
use super::net::Net;
use super::Kind;

/// The C runtime, which a program using `audio` is linked with.
pub const RUNTIME_C: &str = concat!(
  "#define RUNTIME \"audio\"\n#define NEEDS \"sounds\"\n",
  include_str!("sdl.c"),
  include_str!("audio.c")
);

pub(super) const BLOCK: &str = "ds_audio_block";

/// A leaf's call, with its arguments' values. `c` is the program's side of C calls.
pub(crate) fn emit<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  op: AudioOp,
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
  let name = format!("ds_audio_{}", op.name());
  let args: Vec<BasicMetadataValueEnum<'ctx>> = args.iter().map(|&a| a.into()).collect();
  c.call(b, c.external(&name, ty), &args)?
    .ok_or_else(|| format!("{} gave no value", name))
}
