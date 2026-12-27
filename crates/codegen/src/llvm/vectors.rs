//! `simd`'s vectors (`Kind::Vector`): each is one of LLVM's own (`<8 x float>`), whose instructions are the
//! processor's for several numbers at once, or as many of those as it takes. See docs/design/simd.md.
//!
//! In memory LLVM would have one start at a multiple of its size, which nothing here does: an array's elements start
//! 8 past a multiple of 16 (`runtime::HEADER_BYTES`), and other blocks at one. Reading one there as LLVM would by
//! itself ends the program, where it isn't at such a place by chance. So:
//!
//! - every load and store of something with a vector in it is told that it's only where a word can be (`unalign`);
//! - what a coroutine keeps while it waits is LLVM's to read and write, so its frame is put where LLVM
//!   wants it (`aligned_frame`).

use inkwell::{
  builder::Builder,
  context::Context,
  module::Module,
  types::{BasicTypeEnum, VectorType},
  values::{BasicValue, BasicValueEnum, InstructionOpcode, IntValue, VectorValue},
  FloatPredicate, IntPredicate,
};
use tycheck::typed_hir::NumTy;

use super::{kinds::int_type, mir::VectorOp, Kind, LlvmGenerator};

/// The bits of the registers that every processor has.
const IN_ANY_REGISTER: u32 = 128;

/// What a vector in memory is sure to be at a multiple of, in bytes: what everything the program makes is.
const IN_MEMORY: u32 = 8;

fn e<T, E: std::fmt::Display>(r: Result<T, E>) -> Result<T, String> {
  r.map_err(|e| format!("LLVM backend: {}", e))
}

/// LLVM's vector of `count` `num`s.
pub(crate) fn vector_type(context: &Context, num: NumTy, count: u32) -> VectorType<'_> {
  match num {
    NumTy::F64 => context.f64_type().vec_type(count),
    NumTy::F32 => context.f32_type().vec_type(count),
    NumTy::F16 => context.f16_type().vec_type(count),
    NumTy::BF16 => context.bf16_type().vec_type(count),
    int => int_type(context, int.bits()).vec_type(count),
  }
}

impl LlvmGenerator<'_> {
  /// Whether a value of this kind is a vector, or has one in it that's part of the value itself (and not in an
  /// array or a box, which are pointers to theirs).
  pub(crate) fn holds_vector(&self, kind: Kind) -> bool {
    self.widest_vector(kind) > 0
  }

  /// The bits of the longest of those, or 0.
  fn widest_vector(&self, kind: Kind) -> u32 {
    let within = match kind {
      Kind::Vector(num, count) => return num.bits() * count,
      Kind::Object(id) => self.shape(id).fields,
      Kind::Func(id) => self.func_shape(id).captures,
      Kind::Union(_) => {
        let members = self.members(kind).into_iter();
        return members.map(|k| self.widest_vector(k)).max().unwrap_or(0);
      }
      _ => return 0,
    };
    let within = within.iter().map(|(_, k)| self.widest_vector(*k));
    within.max().unwrap_or(0)
  }

  /// Whether a function for wider processors would look for a value of this kind elsewhere than one for any
  /// processor gives it. LLVM has each take a vector in the longest registers that its processors have, and says nothing
  /// where one kind calls the other. A large value is in memory for both.
  pub(crate) fn is_given_otherwise_to_wide(&self, kind: Kind) -> bool {
    self.widest_vector(kind) > IN_ANY_REGISTER && !self.is_large(kind)
  }
}

/// `op` of `args`, giving a value of type `gives`.
pub(crate) fn emit<'ctx>(
  b: &Builder<'ctx>,
  op: VectorOp,
  args: &[BasicValueEnum<'ctx>],
  gives: BasicTypeEnum<'ctx>,
) -> Result<BasicValueEnum<'ctx>, String> {
  let vector = |i: usize| args[i].into_vector_value();
  Ok(match op {
    VectorOp::Splat => {
      let ty = gives.into_vector_type();
      let zero = ty.get_context().i64_type().const_zero();
      let first = e(b.build_insert_element(ty.get_poison(), args[0], zero, "first"))?;
      let everywhere = ty
        .get_context()
        .i32_type()
        .vec_type(ty.get_size())
        .const_zero();
      e(b.build_shuffle_vector(first, ty.get_poison(), everywhere, "splat"))?.into()
    }
    VectorOp::Load => {
      let (data, _) = super::array::array_parts(b, args[0].into_struct_value())?;
      let number = gives.into_vector_type().get_element_type();
      let from = super::array::element_ptr(b, number, data, args[1].into_int_value())?;
      let load = e(b.build_load(gives, from, "vector"))?;
      // (An array's numbers are only where one of them can be.)
      let bytes = size_of(number);
      if let Some(load) = load.as_instruction_value() {
        e(load.set_alignment(bytes))?;
      }
      load
    }
    VectorOp::At => e(b.build_extract_element(vector(0), args[1].into_int_value(), "at"))?,
    VectorOp::Add => e(b.build_float_add(vector(0), vector(1), ""))?.into(),
    VectorOp::Sub => e(b.build_float_sub(vector(0), vector(1), ""))?.into(),
    VectorOp::Mul => e(b.build_float_mul(vector(0), vector(1), ""))?.into(),
    VectorOp::Div => e(b.build_float_div(vector(0), vector(1), ""))?.into(),
    VectorOp::Neg => e(b.build_float_neg(vector(0), ""))?.into(),
    VectorOp::Sum => sum(b, vector(0))?,
  })
}

/// All its numbers added up: its second half to its first, then the second half of that to its first, until there's
/// one. That's the order on every processor, so the sum is the same on each.
fn sum<'ctx>(b: &Builder<'ctx>, v: VectorValue<'ctx>) -> Result<BasicValueEnum<'ctx>, String> {
  let i32_t = v.get_type().get_context().i32_type();
  let mut left = v;
  let mut count = v.get_type().get_size();
  while count > 1 {
    count /= 2;
    let half = |from: u32| {
      let places: Vec<_> = (from..from + count)
        .map(|i| i32_t.const_int(i.into(), false))
        .collect();
      let places = VectorType::const_vector(&places);
      e(b.build_shuffle_vector(left, left.get_type().get_poison(), places, "half"))
    };
    left = e(b.build_float_add(half(0)?, half(count)?, "sum"))?;
  }
  e(b.build_extract_element(left, i32_t.const_zero(), "sum"))
}

/// Whether each number of `x` is equal to that of `y`.
pub(crate) fn equal<'ctx>(
  b: &Builder<'ctx>,
  x: VectorValue<'ctx>,
  y: VectorValue<'ctx>,
) -> Result<IntValue<'ctx>, String> {
  let each = e(b.build_float_compare(FloatPredicate::OEQ, x, y, "each"))?;
  let count = x.get_type().get_size();
  let bits = x
    .get_type()
    .get_context()
    .custom_width_int_type(count.try_into().expect("a few numbers"));
  let bits = e(bits)?;
  let each = e(b.build_bit_cast(each, bits, "each"))?.into_int_value();
  e(b.build_int_compare(IntPredicate::EQ, each, bits.const_all_ones(), "all"))
}

/// The bytes that a number of type `ty` is.
fn size_of(ty: BasicTypeEnum<'_>) -> u32 {
  match ty {
    BasicTypeEnum::IntType(t) => t.get_bit_width() / 8,
    BasicTypeEnum::FloatType(t) => t.get_bit_width() / 8,
    _ => 1,
  }
}

fn has_vector(ty: BasicTypeEnum<'_>) -> bool {
  match ty {
    BasicTypeEnum::VectorType(_) => true,
    BasicTypeEnum::StructType(t) => t.get_field_types_iter().any(has_vector),
    BasicTypeEnum::ArrayType(t) => has_vector(t.get_element_type()),
    _ => false,
  }
}

/// Tells every load and store in `module` of a vector, or of something with one in it, that it's where a word can be,
/// and not where LLVM would have one. (Those of the stack too: LLVM works out for itself where that is.)
pub(crate) fn unalign(module: &Module<'_>) -> Result<(), String> {
  for f in module.get_functions() {
    for i in f.get_basic_block_iter().flat_map(|b| b.get_instructions()) {
      let ty = match i.get_opcode() {
        InstructionOpcode::Load => BasicTypeEnum::try_from(i.get_type()).ok(),
        InstructionOpcode::Store => i
          .get_operand(0)
          .and_then(|o| o.value())
          .map(|v| v.get_type()),
        _ => None,
      };
      if ty.is_some_and(has_vector) && e(i.get_alignment())? > IN_MEMORY {
        e(i.set_alignment(IN_MEMORY))?;
      }
    }
  }
  Ok(())
}
