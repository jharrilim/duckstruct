//! Which processor a program is running on, for the loops that are made for several (`mir/wide.rs`):
//! asked once, by C (`cpu.c`), which a program with such a loop is linked with.

use inkwell::attributes::AttributeLoc;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::{Linkage, Module};
use inkwell::values::{FunctionValue, IntValue, ValueKind};
use inkwell::{AtomicOrdering, IntPredicate};

use super::mir::Wide;
use super::string_methods::e;

/// The C source, compiled and linked into each program that asks.
pub const RUNTIME_C: &str = include_str!("cpu.c");

/// Its function: 4 if there's AVX-512, 3 if there's AVX2 and AVX-VNNI, 2 if there's only AVX2, and 1 if none. On ARM, 3 if
/// there's `i8mm`, 2 if there's only `dotprod`, and 1 if neither.
pub(crate) const ASK: &str = "ds_ask_wide";
/// What it said, or 0 before it's asked.
const WIDE: &str = "ds_wide";
const HAS_WIDE: &str = "ds_has_wide";

/// Whether the architecture has processors with wider registers, that this knows to ask for. (Programs are
/// only built for the one `ds` runs on.)
pub(crate) const MAY_HAVE_WIDE: bool = cfg!(target_arch = "x86_64");

/// Whether it has some that only do products of bytes faster, in the registers that all have.
pub(crate) const MAY_HAVE_PRODUCTS: bool = cfg!(target_arch = "aarch64");

/// Has LLVM use all that a processor with `wide` has in `f`.
pub(crate) fn widen(context: &Context, f: FunctionValue, wide: Wide) {
  let features = match wide {
    Wide::W256 => "+avx2,+fma,+popcnt",
    Wide::W256Vnni => "+avx2,+fma,+popcnt,+avxvnni",
    Wide::W512 => {
      "+avx2,+fma,+popcnt,+avx512f,+avx512dq,+avx512bw,+avx512vl,+avx512vbmi,+avx512vnni"
    }
    Wide::Dot => "+dotprod",
    Wide::I8mm => "+dotprod,+i8mm",
  };
  let attributes = [
    context.create_string_attribute("target-features", features),
    // (With AVX-512, it would do 256 at a time if it weren't told.)
    context.create_string_attribute("prefer-vector-width", &wide.bits().to_string()),
  ];
  for a in attributes {
    f.add_attribute(AttributeLoc::Function, a);
  }
}

/// `widen`, for one that isn't to be made part of what calls it.
pub(crate) fn widen_apart(context: &Context, f: FunctionValue, wide: Wide) {
  widen(context, f, wide);
  let noinline = inkwell::attributes::Attribute::get_named_enum_kind_id("noinline");
  let noinline = context.create_enum_attribute(noinline, 0);
  f.add_attribute(AttributeLoc::Function, noinline);
}

/// What the names of the functions that the backend writes for itself (`ds_set_...`) have in them where they're for
/// processors with `wide` (see `LlvmGenerator::code`): nothing, where the registers are those that all have.
pub(crate) fn mark(wide: Wide) -> &'static str {
  match wide {
    Wide::W256 | Wide::W256Vnni => "_avx2",
    Wide::W512 => "_avx512",
    Wide::Dot | Wide::I8mm => "",
  }
}

/// `widen` for each of those.
pub(crate) fn widen_helpers<'ctx>(context: &'ctx Context, module: &Module<'ctx>) {
  for f in module
    .get_functions()
    .filter(|f| f.count_basic_blocks() > 0)
  {
    let name = f.get_name().to_string_lossy();
    if !name.starts_with("ds_") {
      continue;
    }
    for wide in [Wide::W256, Wide::W512] {
      if name.contains(mark(wide)) {
        widen(context, f, wide);
      }
    }
  }
}

/// Ends what's `widen`ed: until it's told that the upper halves of the registers are done with, a
/// processor does the narrower instructions that follow a lot slower. LLVM says so by itself, but
/// not of a function that only reads 256 bits of memory at a time and keeps 128 of them (from
/// `f64`s to `f32`s). It doesn't say so twice.
pub(crate) fn end_wide<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
) -> Result<(), String> {
  const DONE: &str = "llvm.x86.avx.vzeroupper";
  let f = module.get_function(DONE).unwrap_or_else(|| {
    let ty = context.void_type().fn_type(&[], false);
    module.add_function(DONE, ty, None)
  });
  e(builder.build_call(f, &[], ""))?;
  Ok(())
}

/// Has a program not ask, but take it that the processor is one that `ds_ask_wide` gives `processor` for.
pub(crate) fn take_as(context: &Context, module: &Module, processor: u32) {
  if let Some(known) = module.get_global(WIDE) {
    known.set_initializer(&context.i32_type().const_int(processor.into(), false));
  }
}

/// Whether the processor has what `widen` uses for `wide`. (One with AVX-512 isn't to be asked about AVX-VNNI, which
/// some of those don't have.)
pub(crate) fn has_wide<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  wide: Wide,
) -> Result<IntValue<'ctx>, String> {
  let f = match module.get_function(HAS_WIDE) {
    Some(f) => f,
    None => define(context, module)?,
  };
  let least = match wide {
    Wide::W256 | Wide::Dot => 2,
    Wide::W256Vnni | Wide::I8mm => 3,
    Wide::W512 => 4,
  };
  let least = context.i32_type().const_int(least, false);
  let call = e(builder.build_call(f, &[least.into()], "wide"))?;
  match call.try_as_basic_value() {
    ValueKind::Basic(v) => Ok(v.into_int_value()),
    _ => Err("ds_has_wide gives a value".to_string()),
  }
}

/// `ds_has_wide(least)`: whether `ds_ask_wide` gives that or more. It asks the first time. Threads that ask at once are told the same.
fn define<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
) -> Result<FunctionValue<'ctx>, String> {
  let i32_t = context.i32_type();
  let known = module.add_global(i32_t, None, WIDE);
  known.set_initializer(&i32_t.const_zero());
  known.set_linkage(Linkage::Internal);
  let known = known.as_pointer_value();
  let ask = module.add_function(ASK, i32_t.fn_type(&[], false), Some(Linkage::External));
  let cold = inkwell::attributes::Attribute::get_named_enum_kind_id("cold");
  ask.add_attribute(
    AttributeLoc::Function,
    context.create_enum_attribute(cold, 0),
  );

  let f = module.add_function(
    HAS_WIDE,
    context.bool_type().fn_type(&[i32_t.into()], false),
    None,
  );
  let builder = context.create_builder();
  let entry = context.append_basic_block(f, "entry");
  let asks = context.append_basic_block(f, "ask");
  let end = context.append_basic_block(f, "end");
  let relaxed = |i: Option<inkwell::values::InstructionValue<'ctx>>| -> Result<(), String> {
    let i = i.ok_or("a load or store is an instruction")?;
    i.set_atomic_ordering(AtomicOrdering::Monotonic)
      .map_err(|e| e.to_string())
  };

  builder.position_at_end(entry);
  let was = e(builder.build_load(i32_t, known, "known"))?.into_int_value();
  relaxed(was.as_instruction())?;
  let unknown = e(builder.build_int_compare(IntPredicate::EQ, was, i32_t.const_zero(), ""))?;
  e(builder.build_conditional_branch(unknown, asks, end))?;

  builder.position_at_end(asks);
  let ValueKind::Basic(told) = e(builder.build_call(ask, &[], "told"))?.try_as_basic_value() else {
    return Err("ds_ask_wide gives a value".to_string());
  };
  relaxed(Some(e(builder.build_store(known, told))?))?;
  e(builder.build_unconditional_branch(end))?;

  builder.position_at_end(end);
  let now = e(builder.build_phi(i32_t, "wide"))?;
  now.add_incoming(&[(&was, entry), (&told, asks)]);
  let least = f
    .get_first_param()
    .expect("it's given one")
    .into_int_value();
  let now = now.as_basic_value().into_int_value();
  let is = e(builder.build_int_compare(IntPredicate::UGE, now, least, ""))?;
  e(builder.build_return(Some(&is)))?;
  Ok(f)
}
