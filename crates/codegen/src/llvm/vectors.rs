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

use std::collections::{HashMap, HashSet};

use inkwell::{
  attributes::AttributeLoc,
  builder::Builder,
  context::Context,
  intrinsics::Intrinsic,
  module::Module,
  types::{BasicTypeEnum, VectorType},
  values::{
    AggregateValueEnum, BasicMetadataValueEnum, BasicValue, BasicValueEnum, CallSiteValue,
    FunctionValue, InstructionOpcode, IntValue, PointerValue, VectorValue,
  },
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

  /// Whether one of those is longer than the registers that every processor has.
  pub(crate) fn holds_wide_vector(&self, kind: Kind) -> bool {
    self.widest_vector(kind) > IN_ANY_REGISTER
  }

  /// Whether there's such a vector anywhere in a value of this kind, in what it points to as well.
  pub(crate) fn reaches_wide_vector(&self, kind: Kind) -> bool {
    let mut seen = HashSet::new();
    let mut left = vec![kind];
    while let Some(kind) = left.pop() {
      // (A struct can hold others of itself.)
      if !seen.insert(kind) {
        continue;
      }
      match kind {
        Kind::Vector(..) if self.holds_wide_vector(kind) => return true,
        Kind::Object(id) => left.extend(self.shape(id).fields.iter().map(|(_, k)| *k)),
        Kind::Func(id) => left.extend(self.func_shape(id).captures.iter().map(|(_, k)| *k)),
        Kind::Union(_) => left.extend(self.members(kind)),
        Kind::Array(id) => left.extend(self.array_elem(id)),
        Kind::Map(_) => left.extend(self.map_parts(kind).into_iter().flat_map(|(k, v)| [k, v])),
        Kind::Task(id) => left.push(self.task_result(id)),
        Kind::Boxed(id) => left.push(self.box_inner(id)),
        Kind::Channel(_) => left.extend(self.channel_carries(kind)),
        Kind::Number
        | Kind::Num(_)
        | Kind::Bool
        | Kind::Str
        | Kind::Bytes
        | Kind::Int
        | Kind::Vector(..) => {}
      }
    }
    false
  }

  /// Whether a function for wider processors would look for a value of this kind elsewhere than one for any
  /// processor gives it. LLVM has each take a vector in the longest registers that its processors have, and says nothing
  /// where one kind calls the other. A large value is in memory for both.
  pub(crate) fn is_given_otherwise_to_wide(&self, kind: Kind) -> bool {
    self.holds_wide_vector(kind) && !self.is_large(kind)
  }
}

/// A call from a function for some processors to one for others that a vector goes in or comes out of, in registers that
/// the two don't agree on: there's to be none (see `mir/versions.rs`).
pub(crate) fn mixes_kinds(module: &Module) -> Option<String> {
  let is_for = |f: FunctionValue| {
    let features = f.get_string_attribute(AttributeLoc::Function, "target-features");
    features.map(|a| a.get_string_value().to_bytes().to_vec())
  };
  let mut functions = module
    .get_functions()
    .filter(|f| f.count_basic_blocks() > 0);
  // (Most programs have no such function.)
  let has_wide = module.get_functions().any(|f| is_for(f).is_some());
  let differing: HashMap<String, Option<Vec<u8>>> = module
    .get_functions()
    .filter(|f| has_wide && f.count_basic_blocks() > 0)
    .filter(|f| {
      let ty = f.get_type();
      let given = ty.get_param_types().into_iter();
      let mut given = given.filter_map(|t| BasicTypeEnum::try_from(t).ok());
      given.any(is_wide) || ty.get_return_type().is_some_and(is_wide)
    })
    .map(|f| (f.get_name().to_string_lossy().into_owned(), is_for(f)))
    .collect();
  if differing.is_empty() {
    return None;
  }
  functions.find_map(|f| {
    let own = is_for(f);
    let insts = f.get_basic_block_iter().flat_map(|b| b.get_instructions());
    let mut calls = insts.filter_map(|i| CallSiteValue::try_from(i).ok());
    calls.find_map(|c| {
      let callee = c
        .get_called_fn_value()?
        .get_name()
        .to_string_lossy()
        .into_owned();
      let other = differing.get(&callee)?;
      let from = f.get_name().to_string_lossy();
      (*other != own).then(|| format!("{from} and {callee} are for different processors"))
    })
  })
}

/// Whether a value of this type has a vector that's longer than the registers that every processor has.
fn is_wide(ty: BasicTypeEnum) -> bool {
  match ty {
    BasicTypeEnum::VectorType(v) => {
      let bits = match v.get_element_type() {
        BasicTypeEnum::FloatType(t) => t.get_bit_width(),
        BasicTypeEnum::IntType(t) => t.get_bit_width(),
        _ => 64,
      };
      bits * v.get_size() > IN_ANY_REGISTER
    }
    BasicTypeEnum::StructType(s) => s.get_field_types().into_iter().any(is_wide),
    BasicTypeEnum::ArrayType(a) => is_wide(a.get_element_type()),
    _ => false,
  }
}

/// `op` of `args`, giving a value of type `gives`.
///
/// `fuses` is whether the function they're in is for processors that round `a * b + c` once.
pub(crate) fn emit<'ctx>(
  module: &Module<'ctx>,
  b: &Builder<'ctx>,
  op: VectorOp,
  args: &[BasicValueEnum<'ctx>],
  gives: BasicTypeEnum<'ctx>,
  fuses: bool,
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
    VectorOp::MulAdd if fuses || cfg!(target_arch = "aarch64") => {
      let fused = Intrinsic::find("llvm.fma")
        .and_then(|f| f.get_declaration(module, &[gives]))
        .ok_or("LLVM backend: no `llvm.fma`")?;
      let args: Vec<BasicMetadataValueEnum> = args.iter().map(|a| (*a).into()).collect();
      super::string_methods::returned(e(b.build_call(fused, &args, "fused"))?)?
    }
    // (Told to round once, it'd call C's `fma` for each number.)
    VectorOp::MulAdd => {
      let product = e(b.build_float_mul(vector(0), vector(1), ""))?;
      e(b.build_float_add(product, vector(2), ""))?.into()
    }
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
///
/// A struct with one is loaded a field at a time: of one that's loaded whole and then has the vector taken out, LLVM
/// makes a load of the vector alone, and takes that to be where it would have it, whatever the first was told.
pub(crate) fn unalign(module: &Module<'_>) -> Result<(), String> {
  let mut structs = Vec::new();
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
      let Some(ty) = ty.filter(|t| has_vector(*t)) else {
        continue;
      };
      if i.get_opcode() == InstructionOpcode::Load && !ty.is_vector_type() {
        structs.push((i, ty));
      } else if e(i.get_alignment())? > IN_MEMORY {
        e(i.set_alignment(IN_MEMORY))?;
      }
    }
  }
  let builder = module.get_context().create_builder();
  for (load, ty) in structs {
    builder.position_before(&load);
    let from = load.get_operand(0).and_then(|o| o.value());
    let from = from
      .ok_or("LLVM backend: a load from nowhere")?
      .into_pointer_value();
    let whole = load_in_parts(&builder, ty, from)?;
    let whole = whole.as_instruction_value();
    load.replace_all_uses_with(&whole.ok_or("LLVM backend: a struct of nothing")?);
    load.erase_from_basic_block();
  }
  Ok(())
}

/// What's at `from`, of type `ty`: each of what it's made of loaded by itself, but for what has no vector.
fn load_in_parts<'ctx>(
  b: &Builder<'ctx>,
  ty: BasicTypeEnum<'ctx>,
  from: PointerValue<'ctx>,
) -> Result<BasicValueEnum<'ctx>, String> {
  let (mut whole, parts): (AggregateValueEnum, Vec<BasicTypeEnum>) = match ty {
    BasicTypeEnum::StructType(t) if has_vector(ty) => (t.get_undef().into(), t.get_field_types()),
    BasicTypeEnum::ArrayType(t) if has_vector(ty) => {
      let each = vec![t.get_element_type(); t.len() as usize];
      (t.get_undef().into(), each)
    }
    _ => {
      let part = e(b.build_load(ty, from, "part"))?;
      let load = part.as_instruction_value();
      let load = load.ok_or("LLVM backend: a load is an instruction")?;
      if has_vector(ty) && e(load.get_alignment())? > IN_MEMORY {
        e(load.set_alignment(IN_MEMORY))?;
      }
      return Ok(part);
    }
  };
  let i32_t = from.get_type().get_context().i32_type();
  for (i, part) in parts.into_iter().enumerate() {
    let i = i as u32;
    let place = [i32_t.const_zero(), i32_t.const_int(i.into(), false)];
    // SAFETY: it's one of the parts that `ty` has.
    let at = unsafe { e(b.build_in_bounds_gep(ty, from, &place, "part_at"))? };
    let part = load_in_parts(b, part, at)?;
    whole = e(b.build_insert_value(whole, part, i, "whole"))?;
  }
  Ok(whole.as_basic_value_enum())
}

#[cfg(test)]
mod tests {
  use inkwell::{context::Context, memory_buffer::MemoryBuffer};

  use super::mixes_kinds;

  /// What `mixes_kinds` says of a program where `call` is in a function for processors with AVX2.
  fn mixed(call: &str) -> Option<String> {
    let text = format!(
      "define <8 x float> @wide(<8 x float> %v) #0 {{\n  {call}\n  ret <8 x float> %v\n}}\n\
       define <8 x float> @same(<8 x float> %v) #0 {{\n  ret <8 x float> %v\n}}\n\
       define <8 x float> @gives() {{\n  ret <8 x float> zeroinitializer\n}}\n\
       define void @given({{ i32, <8 x float> }} %v) {{\n  ret void\n}}\n\
       define <4 x float> @short(<4 x float> %v, ptr %p) {{\n  ret <4 x float> %v\n}}\n\
       attributes #0 = {{ \"target-features\"=\"+avx2,+fma\" }}\n"
    );
    let context = Context::create();
    let text = MemoryBuffer::create_from_memory_range_copy(format!("{text}\0").as_bytes(), "ir");
    let module = context.create_module_from_ir(text).expect("reads as IR");
    mixes_kinds(&module)
  }

  #[test]
  fn a_long_vector_goes_between_functions_of_one_kind() {
    assert_eq!(mixed("call <8 x float> @same(<8 x float> %v)"), None);
    // One that every processor has in the same register, and one that's in memory.
    assert_eq!(
      mixed("call <4 x float> @short(<4 x float> zeroinitializer, ptr null)"),
      None
    );
    let gives = mixed("call <8 x float> @gives()").expect("two kinds");
    assert_eq!(gives, "wide and gives are for different processors");
    assert!(mixed("call void @given({ i32, <8 x float> } zeroinitializer)").is_some());
  }
}
