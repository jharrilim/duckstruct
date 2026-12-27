//! `simd`'s vectors (`Kind::Vector`): each is one of LLVM's own (`<8 x float>`), whose instructions are the
//! processor's for several numbers at once, or as many of those as it takes. See docs/design/simd.md.
//!
//! In memory LLVM would have one start at a multiple of its size, which not everything here does: a small array's elements
//! start 8 past a multiple of 16 (`runtime::HEADER_BYTES`), a large one's at one of 64, and other blocks at one of 16. Reading one there as LLVM would by
//! itself ends the program, where it isn't at such a place by chance. So:
//!
//! - every load and store of something with a vector in it is told that it's only where a word can be (`unalign`);
//! - what a coroutine keeps while it waits is LLVM's to read and write, so its frame is put where LLVM
//!   wants it (`aligned_frame`).

use std::collections::{HashMap, HashSet};
use std::num::NonZeroU32;

use inkwell::{
  attributes::AttributeLoc,
  builder::Builder,
  context::Context,
  intrinsics::Intrinsic,
  module::Module,
  types::{BasicTypeEnum, VectorType},
  values::{
    AggregateValueEnum, AsValueRef, BasicMetadataValueEnum, BasicValue, BasicValueEnum,
    CallSiteValue, FunctionValue, InstructionOpcode, IntMathValue, IntValue, PointerValue,
    VectorValue,
  },
  FloatPredicate, IntPredicate,
};
use tycheck::typed_hir::NumTy;

use super::{
  kinds::int_type,
  mir::{ArithOp, VectorOp, Wide},
  Kind, LlvmGenerator,
};

/// The bits of the registers that every processor has.
pub(crate) const IN_ANY_REGISTER: u32 = 128;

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
        | Kind::Mask(_)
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
    // (Those with AVX-VNNI have the registers that others with AVX2 do.)
    let features = features?.get_string_value().to_string_lossy().into_owned();
    Some(features.replace(",+avxvnni", ""))
  };
  let mut functions = module
    .get_functions()
    .filter(|f| f.count_basic_blocks() > 0);
  // (Most programs have no such function.)
  let has_wide = module.get_functions().any(|f| is_for(f).is_some());
  let differing: HashMap<String, Option<String>> = module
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

/// The bits of the integer that a mask of `count` answers is.
pub(crate) fn mask_bits(count: u32) -> u32 {
  count.max(8)
}

/// What [`emit`] works with: where it writes, and what the operation is of and gives.
pub(crate) struct Vectors<'a, 'ctx> {
  pub module: &'a Module<'ctx>,
  pub b: &'a Builder<'ctx>,
  /// The kind of its first argument.
  pub of: Kind,
  pub gives: Kind,
  /// The type of a value of that kind.
  pub ty: BasicTypeEnum<'ctx>,
  /// What the processors have that the function they're in is for, if it's not for any.
  pub wide: Option<Wide>,
}

impl<'ctx> Vectors<'_, 'ctx> {
  /// `op` of `args`.
  pub(crate) fn emit(
    &self,
    op: &VectorOp,
    args: &[BasicValueEnum<'ctx>],
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let b = self.b;
    let vector = |i: usize| args[i].into_vector_value();
    let mask = |i: usize| args[i].into_int_value();
    let is_float = matches!(self.of, Kind::Vector(num, _) if num.is_float());
    Ok(match op {
      VectorOp::Splat => {
        let ty = self.ty.into_vector_type();
        let zero = ty.get_context().i64_type().const_zero();
        let first = e(b.build_insert_element(ty.get_poison(), args[0], zero, "first"))?;
        let everywhere = ty
          .get_context()
          .i32_type()
          .vec_type(ty.get_size())
          .const_zero();
        e(b.build_shuffle_vector(first, ty.get_poison(), everywhere, "splat"))?.into()
      }
      VectorOp::Of => {
        let ty = self.ty.into_vector_type();
        let i32_t = ty.get_context().i32_type();
        let mut made = ty.get_poison();
        for (i, x) in args.iter().enumerate() {
          let at = i32_t.const_int(i as u64, false);
          made = e(b.build_insert_element(made, *x, at, "of"))?;
        }
        made.into()
      }
      VectorOp::Load => {
        let data = match args[0] {
          // Bytes are where they point.
          BasicValueEnum::PointerValue(data) => data,
          array => super::array::array_parts(b, array.into_struct_value())?.0,
        };
        let number = self.ty.into_vector_type().get_element_type();
        let from = super::array::element_ptr(b, number, data, args[1].into_int_value())?;
        let load = e(b.build_load(self.ty, from, "vector"))?;
        // (An array's numbers are only where one of them can be.)
        let bytes = size_of(number);
        if let Some(load) = load.as_instruction_value() {
          e(load.set_alignment(bytes))?;
        }
        load
      }
      VectorOp::At => match self.of {
        Kind::Mask(_) => {
          let bits = mask(0);
          let at = e(b.build_int_cast(args[1].into_int_value(), bits.get_type(), "at"))?;
          let first = e(b.build_right_shift(bits, at, false, "from"))?;
          let bool_t = bits.get_type().get_context().bool_type();
          e(b.build_int_truncate(first, bool_t, "answer"))?.into()
        }
        _ => e(b.build_extract_element(vector(0), args[1].into_int_value(), "at"))?,
      },
      VectorOp::Arith(op) => match self.of {
        Kind::Mask(_) => self.bitwise(*op, mask(0), mask(1))?.into(),
        _ if is_float => {
          let (x, y) = (vector(0), vector(1));
          match op {
            ArithOp::Add => e(b.build_float_add(x, y, ""))?.into(),
            ArithOp::Sub => e(b.build_float_sub(x, y, ""))?.into(),
            ArithOp::Mul => e(b.build_float_mul(x, y, ""))?.into(),
            ArithOp::Div => e(b.build_float_div(x, y, ""))?.into(),
            _ => return Err(format!("LLVM backend: no vectors of floats have `{op}`")),
          }
        }
        _ => {
          let (x, y) = (vector(0), vector(1));
          match op {
            ArithOp::Add => e(b.build_int_add(x, y, ""))?.into(),
            ArithOp::Sub => e(b.build_int_sub(x, y, ""))?.into(),
            ArithOp::Mul => e(b.build_int_mul(x, y, ""))?.into(),
            ArithOp::Shl => e(b.build_left_shift(x, y, ""))?.into(),
            ArithOp::Shr => e(b.build_right_shift(x, y, self.is_signed(), ""))?.into(),
            op => self.bitwise(*op, x, y)?.into(),
          }
        }
      },
      // The result has another sign than both numbers, or for `-` than the first, where that's another than the second's.
      // (A sign is quicker to ask for than what LLVM makes of the intrinsic below.)
      VectorOp::Fits(op @ (ArithOp::Add | ArithOp::Sub)) if self.is_signed() => {
        let (x, y) = (vector(0), vector(1));
        let (result, second) = match op {
          ArithOp::Add => {
            let sum = e(b.build_int_add(x, y, ""))?;
            (sum, e(b.build_xor(y, sum, "second"))?)
          }
          _ => (
            e(b.build_int_sub(x, y, ""))?,
            e(b.build_xor(x, y, "second"))?,
          ),
        };
        let first = e(b.build_xor(x, result, "first"))?;
        let changed = e(b.build_and(first, second, "changed"))?;
        let below = changed.get_type().const_zero();
        let over = e(b.build_int_compare(IntPredicate::SLT, changed, below, "overflowed"))?;
        let over = bits_of(b, over)?;
        let none = over.get_type().const_zero();
        e(b.build_int_compare(IntPredicate::EQ, over, none, "fits"))?.into()
      }
      VectorOp::Fits(op) => {
        let name = match op {
          ArithOp::Add => "add",
          ArithOp::Sub => "sub",
          _ => "mul",
        };
        let sign = if self.is_signed() { "s" } else { "u" };
        let name = format!("llvm.{sign}{name}.with.overflow");
        let pair = self.call(&name, &[args[0].get_type()], args)?;
        let over = e(b.build_extract_value(pair.into_struct_value(), 1, "overflowed"))?;
        let over = bits_of(b, over.into_vector_value())?;
        let none = over.get_type().const_zero();
        e(b.build_int_compare(IntPredicate::EQ, over, none, "fits"))?.into()
      }
      VectorOp::Saturating(op) => {
        let sign = if self.is_signed() { "s" } else { "u" };
        let name = match op {
          ArithOp::Add => "add",
          _ => "sub",
        };
        self.call(&format!("llvm.{sign}{name}.sat"), &[self.ty], args)?
      }
      VectorOp::Neg => e(b.build_float_neg(vector(0), ""))?.into(),
      VectorOp::MulAdd if self.wide.is_some() || cfg!(target_arch = "aarch64") => {
        self.call("llvm.fma", &[self.ty], args)?
      }
      // (Told to round once, it'd call C's `fma` for each number.)
      VectorOp::MulAdd => {
        let product = e(b.build_float_mul(vector(0), vector(1), ""))?;
        e(b.build_float_add(product, vector(2), ""))?.into()
      }
      VectorOp::Sum if is_float => halved(b, vector(0), |x, y| e(b.build_float_add(x, y, "sum")))?,
      VectorOp::Sum => {
        let sum = self.whole_sum(vector(0))?;
        e(b.build_int_truncate(sum, self.ty.into_int_type(), "sum"))?.into()
      }
      VectorOp::SumFits => {
        let sum = self.whole_sum(vector(0))?;
        let own = vector(0).get_type().get_element_type().into_int_type();
        let short = e(b.build_int_truncate(sum, own, "sum"))?;
        let same = match self.is_signed() {
          true => e(b.build_int_s_extend(short, sum.get_type(), "same"))?,
          false => e(b.build_int_z_extend(short, sum.get_type(), "same"))?,
        };
        e(b.build_int_compare(IntPredicate::EQ, sum, same, "fits"))?.into()
      }
      VectorOp::Min | VectorOp::Max => {
        let least = *op == VectorOp::Min;
        self.extreme(least, is_float, vector(0), vector(1))?.into()
      }
      VectorOp::MinLane | VectorOp::MaxLane if is_float => {
        let least = *op == VectorOp::MinLane;
        halved(b, vector(0), |x, y| self.extreme(least, true, x, y))?
      }
      VectorOp::MinLane | VectorOp::MaxLane => {
        let which = if *op == VectorOp::MinLane {
          "min"
        } else {
          "max"
        };
        let sign = if self.is_signed() { "s" } else { "u" };
        let name = format!("llvm.vector.reduce.{sign}{which}");
        self.call(&name, &[args[0].get_type()], args)?
      }
      VectorOp::Abs if is_float => self.call("llvm.fabs", &[self.ty], args)?,
      VectorOp::Abs if self.is_signed() => {
        let wraps = self
          .b
          .get_insert_block()
          .ok_or("LLVM backend: nowhere to write to")?;
        let wraps = wraps.get_context().bool_type().const_zero();
        self.call("llvm.abs", &[self.ty], &[args[0], wraps.into()])?
      }
      VectorOp::Abs => args[0],
      VectorOp::Sqrt => self.call("llvm.sqrt", &[self.ty], args)?,
      VectorOp::Less | VectorOp::AtMost | VectorOp::Same => {
        let (x, y) = (vector(0), vector(1));
        let each = if is_float {
          let is = match op {
            VectorOp::Less => FloatPredicate::OLT,
            VectorOp::AtMost => FloatPredicate::OLE,
            _ => FloatPredicate::OEQ,
          };
          e(b.build_float_compare(is, x, y, "each"))?
        } else {
          let is = match (op, self.is_signed()) {
            (VectorOp::Less, true) => IntPredicate::SLT,
            (VectorOp::Less, false) => IntPredicate::ULT,
            (VectorOp::AtMost, true) => IntPredicate::SLE,
            (VectorOp::AtMost, false) => IntPredicate::ULE,
            _ => IntPredicate::EQ,
          };
          e(b.build_int_compare(is, x, y, "each"))?
        };
        let bits = bits_of(b, each)?;
        // (`mask2` and `mask4` have bits that are for no answer, which are always 0.)
        e(b.build_int_z_extend_or_bit_cast(bits, self.ty.into_int_type(), "mask"))?.into()
      }
      VectorOp::Not => e(b.build_xor(mask(0), self.all_of(mask(0)), "not"))?.into(),
      VectorOp::Any => {
        let none = mask(0).get_type().const_zero();
        e(b.build_int_compare(IntPredicate::NE, mask(0), none, "any"))?.into()
      }
      VectorOp::All => {
        let all = self.all_of(mask(0));
        e(b.build_int_compare(IntPredicate::EQ, mask(0), all, "all"))?.into()
      }
      VectorOp::Count => {
        let count = self.call("llvm.ctpop", &[args[0].get_type()], args)?;
        e(b.build_int_cast(count.into_int_value(), self.ty.into_int_type(), "count"))?.into()
      }
      VectorOp::Choose => {
        let count = vector(1).get_type().get_size();
        let context = mask(0).get_type().get_context();
        let bits = e(context.custom_width_int_type(count.try_into().expect("a few numbers")))?;
        let own = e(b.build_int_truncate_or_bit_cast(mask(0), bits, "answers"))?;
        let each = e(b.build_bit_cast(own, context.bool_type().vec_type(count), "each"))?;
        e(b.build_select(each.into_vector_value(), args[1], args[2], "chosen"))?
      }
      VectorOp::Convert => self.convert(vector(0))?,
      VectorOp::Low => part(b, vector(0), None, 0)?.into(),
      VectorOp::High => part(b, vector(0), None, vector(0).get_type().get_size() / 2)?.into(),
      VectorOp::Join => part(b, vector(0), Some(vector(1)), 0)?.into(),
      VectorOp::Interleave => {
        let (x, y) = (vector(0), vector(1));
        if let (Some(_), Some((x, low)), Some((y, high))) = (self.wide, some_bits(x), some_bits(y))
        {
          if x == y {
            return Ok(self.interleaved_bits(x, low, high)?.into());
          }
        }
        let count = vector(0).get_type().get_size();
        let places = (0..count).flat_map(|i| [i, count + i]);
        moved(b, vector(0), Some(vector(1)), places)?.into()
      }
      VectorOp::Swizzle(places) => {
        let places = places.iter().map(|p| u32::from(*p));
        moved(b, vector(0), None, places)?.into()
      }
      VectorOp::Dot4 => self.in_registers(vector(0), vector(1), |x, y| self.dot4(x, y))?,
      VectorOp::Dot2 => self.in_registers(vector(0), vector(1), |x, y| self.dot2(x, y))?,
      VectorOp::Lookup => {
        let table = vector(0);
        self.in_registers(vector(1), vector(1), |places, _| self.lookup(table, places))?
      }
    })
  }

  /// `low` and `high` of each number of `v`, interleaved: as one integer of twice the size, whose lower half is `low`.
  /// `v` is made larger once, and shifted, where what AVX has to move bytes from two vectors is 3 steps to that one's 1.
  fn interleaved_bits(
    &self,
    v: VectorValue<'ctx>,
    low: Bits,
    high: Bits,
  ) -> Result<VectorValue<'ctx>, String> {
    let (b, own) = (self.b, v.get_type());
    let (number, count) = (own.get_element_type().into_int_type(), own.get_size());
    let size = number.get_bit_width();
    let twice = NonZeroU32::new(size * 2).ok_or("an integer of no bits")?;
    let twice = own.get_context().custom_width_int_type(twice)?;
    let every = |n: u64| VectorType::const_vector(&vec![twice.const_int(n, false); count as usize]);
    let v = e(b.build_int_z_extend(v, twice.vec_type(count), "larger"))?;
    let up = |by: u32| e(b.build_left_shift(v, every(by.into()), "up"));
    let all = (1u64 << size) - 1;
    let both = match (low, high) {
      // (Neither has any where the other's are kept.)
      (Bits::And(low), Bits::From(from)) if low >> (size - from) == 0 => {
        let both = e(b.build_or(v, up(size - from)?, "both"))?;
        e(b.build_and(both, every(low | (all >> from) << size), "both"))?
      }
      _ => {
        let low = match low {
          Bits::And(bits) => e(b.build_and(v, every(bits), "low"))?,
          Bits::From(from) => e(b.build_right_shift(v, every(from.into()), false, "low"))?,
        };
        let high = match high {
          Bits::And(bits) => e(b.build_and(up(size)?, every(bits << size), "high"))?,
          Bits::From(from) => {
            e(b.build_and(up(size - from)?, every((all >> from) << size), "high"))?
          }
        };
        e(b.build_or(low, high, "both"))?
      }
    };
    let made = number.vec_type(count * 2);
    Ok(e(b.build_bit_cast(both, made, "interleaved"))?.into_vector_value())
  }

  /// Whether what the operation is of is numbers that can be below 0.
  fn is_signed(&self) -> bool {
    matches!(self.of, Kind::Vector(num, _) if num.is_signed())
  }

  /// LLVM's function `name`, for these types, of `args`.
  fn call(
    &self,
    name: &str,
    types: &[BasicTypeEnum<'ctx>],
    args: &[BasicValueEnum<'ctx>],
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let f = Intrinsic::find(name)
      .and_then(|f| f.get_declaration(self.module, types))
      .ok_or_else(|| format!("LLVM backend: no `{name}`"))?;
    let args: Vec<BasicMetadataValueEnum> = args.iter().map(|a| (*a).into()).collect();
    super::string_methods::returned(e(self.b.build_call(f, &args, ""))?)
  }

  /// `&`, `|` or `^`.
  fn bitwise<T: IntMathValue<'ctx>>(&self, op: ArithOp, x: T, y: T) -> Result<T, String> {
    match op {
      ArithOp::And => e(self.b.build_and(x, y, "")),
      ArithOp::Or => e(self.b.build_or(x, y, "")),
      ArithOp::Xor => e(self.b.build_xor(x, y, "")),
      _ => Err(format!("LLVM backend: no vectors have `{op}`")),
    }
  }

  /// The mask that `mask` would be if all its answers were `true`.
  fn all_of(&self, mask: IntValue<'ctx>) -> IntValue<'ctx> {
    let count = match self.of {
      Kind::Mask(count) => count,
      _ => 64,
    };
    let bits = u64::MAX >> (64 - count);
    mask.get_type().const_int(bits, false)
  }

  /// The smaller of each two if `least`, or the larger. Of floats, that's `NaN` where one is, and `x` where they're equal
  /// (`0` and `-0`): what `math`'s `min` does with two.
  fn extreme(
    &self,
    least: bool,
    is_float: bool,
    x: VectorValue<'ctx>,
    y: VectorValue<'ctx>,
  ) -> Result<VectorValue<'ctx>, String> {
    let b = self.b;
    if !is_float {
      let sign = if self.is_signed() { "s" } else { "u" };
      let name = format!("llvm.{sign}{}", if least { "min" } else { "max" });
      let of = x.get_type().into();
      let each = self.call(&name, &[of], &[x.into(), y.into()])?;
      return Ok(each.into_vector_value());
    }
    let is = match least {
      true => FloatPredicate::OLT,
      false => FloatPredicate::OGT,
    };
    let further = e(b.build_float_compare(is, y, x, "further"))?;
    let either = e(b.build_select(further, y, x, "either"))?.into_vector_value();
    // `x` unless `y` is further, so that it's `x` where that's `NaN`. Which leaves `y`'s.
    let is_nan = e(b.build_float_compare(FloatPredicate::UNO, y, y, "is_nan"))?;
    Ok(e(b.build_select(is_nan, y, either, "extreme"))?.into_vector_value())
  }

  /// All these integers added up, in a type that the sum is sure to fit.
  fn whole_sum(&self, v: VectorValue<'ctx>) -> Result<IntValue<'ctx>, String> {
    let ty = v.get_type();
    let context = ty.get_context();
    let wide = match ty.get_element_type().into_int_type().get_bit_width() {
      8 | 16 => context.i32_type(),
      32 => context.i64_type(),
      _ => context.i128_type(),
    };
    let wide = wide.vec_type(ty.get_size());
    let each = match self.is_signed() {
      true => e(self.b.build_int_s_extend(v, wide, "wide"))?,
      false => e(self.b.build_int_z_extend(v, wide, "wide"))?,
    };
    let sum = self.call("llvm.vector.reduce.add", &[wide.into()], &[each.into()])?;
    Ok(sum.into_int_value())
  }

  /// What `work` makes of `x` and `y`, which are as long as each other: of as much of them at a time as goes in a register of
  /// the processors that this is for, as LLVM's names for their instructions are of no more.
  fn in_registers(
    &self,
    x: VectorValue<'ctx>,
    y: VectorValue<'ctx>,
    work: impl Fn(VectorValue<'ctx>, VectorValue<'ctx>) -> Result<VectorValue<'ctx>, String> + Copy,
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let most = self.wide.map_or(IN_ANY_REGISTER, Wide::bits);
    if bits(x) <= most {
      return Ok(work(x, y)?.into());
    }
    let half = |from: u32| {
      let [x, y] = [x, y].map(|v| part(self.b, v, None, from));
      Ok::<_, String>(self.in_registers(x?, y?, work)?.into_vector_value())
    };
    let (low, high) = (half(0)?, half(x.get_type().get_size() / 2)?);
    Ok(part(self.b, low, Some(high), 0)?.into())
  }

  /// The products of each four `u8`s of `x` and `i8`s of `y`, added up. What AVX2 has for it (`vpmaddubsw`) holds a sum of two
  /// to 16 bits, so it's two sums of two there, of the even ones and the odd ones, each as `i16`s.
  fn dot4(&self, x: VectorValue<'ctx>, y: VectorValue<'ctx>) -> Result<VectorValue<'ctx>, String> {
    let b = self.b;
    let context = x.get_type().get_context();
    if cfg!(target_arch = "aarch64") {
      return self.dot4_on_arm(x, y);
    }
    if !cfg!(target_arch = "x86_64") {
      let wide = context.i32_type().vec_type(x.get_type().get_size());
      let x = e(b.build_int_z_extend(x, wide, "x"))?;
      let y = e(b.build_int_s_extend(y, wide, "y"))?;
      return self.adjacent(self.adjacent(e(b.build_int_mul(x, y, "products"))?)?);
    }
    if matches!(self.wide, Some(Wide::W512 | Wide::W256Vnni)) {
      let none = context.i32_type().vec_type(bits(x) / 32).const_zero();
      let name = format!("llvm.x86.avx512.vpdpbusd.{}", bits(x));
      let sums = self.call(&name, &[], &[none.into(), x.into(), y.into()])?;
      return Ok(sums.into_vector_value());
    }
    let pairs = context.i16_type().vec_type(bits(x) / 16);
    let x = e(b.build_bit_cast(x, pairs, "x"))?.into_vector_value();
    let y = e(b.build_bit_cast(y, pairs, "y"))?.into_vector_value();
    let all = |n: u64| {
      VectorType::const_vector(&vec![
        context.i16_type().const_int(n, false);
        pairs.get_size() as usize
      ])
    };
    let even = self.dot2(
      e(b.build_and(x, all(255), "even"))?,
      e(b.build_right_shift(e(b.build_left_shift(y, all(8), ""))?, all(8), true, "even"))?,
    )?;
    let odd = self.dot2(
      e(b.build_right_shift(x, all(8), false, "odd"))?,
      e(b.build_right_shift(y, all(8), true, "odd"))?,
    )?;
    e(b.build_int_add(even, odd, "sums"))
  }

  /// `dot4` on ARM, of 128 bits.
  fn dot4_on_arm(
    &self,
    x: VectorValue<'ctx>,
    y: VectorValue<'ctx>,
  ) -> Result<VectorValue<'ctx>, String> {
    let b = self.b;
    let bytes = x.get_type();
    let context = bytes.get_context();
    let sums = context.i32_type().vec_type(4);
    let dot = |name: &str, to: VectorValue<'ctx>, x: VectorValue<'ctx>, y: VectorValue<'ctx>| {
      let name = format!("llvm.aarch64.neon.{name}");
      let types = [sums.into(), bytes.into()];
      let args = [to.into(), x.into(), y.into()];
      Ok::<_, String>(self.call(&name, &types, &args)?.into_vector_value())
    };
    let none = sums.const_zero();
    let all = |n| VectorType::const_vector(&[context.i8_type().const_int(n, false); 16]);
    match self.wide {
      Some(Wide::I8mm) => dot("usdot", none, x, y),
      // Both are to be signed. So it's of 128 less than each of `x`, and then 128 times each of `y` is added: 64 times,
      // twice, as a byte can't be 128.
      Some(Wide::Dot) => {
        let less = e(b.build_xor(x, all(128), "less"))?;
        let sums = dot("sdot", none, less, y)?;
        let sums = dot("sdot", sums, y, all(64))?;
        dot("sdot", sums, y, all(64))
      }
      // A product fits in 16 bits, and a sum of two of them mayn't.
      _ => {
        let half = |from| {
          let wide = context.i16_type().vec_type(8);
          let x = e(b.build_int_z_extend(part(b, x, None, from)?, wide, "x"))?;
          let y = e(b.build_int_s_extend(part(b, y, None, from)?, wide, "y"))?;
          let products = e(b.build_int_mul(x, y, "products"))?;
          let types = [sums.into(), wide.into()];
          let pairs = self.call("llvm.aarch64.neon.saddlp", &types, &[products.into()])?;
          Ok::<_, String>(pairs)
        };
        let pairs = [half(0)?, half(8)?].map(Into::into);
        let sums = self.call("llvm.aarch64.neon.addp", &[sums.into()], &pairs)?;
        Ok(sums.into_vector_value())
      }
    }
  }

  /// The products of each two `i16`s of `x` and `y`, added up.
  fn dot2(&self, x: VectorValue<'ctx>, y: VectorValue<'ctx>) -> Result<VectorValue<'ctx>, String> {
    let b = self.b;
    if !cfg!(target_arch = "x86_64") {
      let ty = x.get_type();
      let wide = ty.get_context().i32_type().vec_type(ty.get_size());
      let x = e(b.build_int_s_extend(x, wide, "x"))?;
      let y = e(b.build_int_s_extend(y, wide, "y"))?;
      return self.adjacent(e(b.build_int_mul(x, y, "products"))?);
    }
    let name = match bits(x) {
      128 => "llvm.x86.sse2.pmadd.wd",
      256 => "llvm.x86.avx2.pmadd.wd",
      _ => "llvm.x86.avx512.pmaddw.d.512",
    };
    Ok(
      self
        .call(name, &[], &[x.into(), y.into()])?
        .into_vector_value(),
    )
  }

  /// Each two numbers beside each other added up.
  fn adjacent(&self, v: VectorValue<'ctx>) -> Result<VectorValue<'ctx>, String> {
    let count = v.get_type().get_size();
    let even = moved(self.b, v, None, (0..count).step_by(2))?;
    let odd = moved(self.b, v, None, (1..count).step_by(2))?;
    e(self.b.build_int_add(even, odd, "sums"))
  }

  /// The numbers of `table` at `places`, all under 16.
  fn lookup(
    &self,
    table: VectorValue<'ctx>,
    places: VectorValue<'ctx>,
  ) -> Result<VectorValue<'ctx>, String> {
    let b = self.b;
    let count = places.get_type().get_size();
    if cfg!(target_arch = "aarch64") {
      let bytes = places.get_type().into();
      let found = self.call(
        "llvm.aarch64.neon.tbl1",
        &[bytes],
        &[table.into(), places.into()],
      )?;
      return Ok(found.into_vector_value());
    }
    if self.wide.is_some() {
      let name = match count {
        16 => "llvm.x86.ssse3.pshuf.b.128",
        32 => "llvm.x86.avx2.pshuf.b",
        _ => "llvm.x86.avx512.pshuf.b.512",
      };
      // (It looks in the 16 of its own part of the register.)
      let table = moved(b, table, None, (0..count).map(|i| i % 16))?;
      let found = self.call(name, &[], &[table.into(), places.into()])?;
      return Ok(found.into_vector_value());
    }
    // What every x86-64 has can't, so it's one at a time, from memory.
    let here = b
      .get_insert_block()
      .ok_or("LLVM backend: nowhere to write to")?;
    let entry = here.get_parent().and_then(|f| f.get_first_basic_block());
    let entry = entry.ok_or("LLVM backend: nowhere to write to")?;
    let context = places.get_type().get_context();
    let first = context.create_builder();
    match entry.get_first_instruction() {
      Some(i) => first.position_before(&i),
      None => first.position_at_end(entry),
    }
    let kept = e(first.build_alloca(table.get_type(), "table"))?;
    e(b.build_store(kept, table))?;
    let (i8_t, i32_t) = (context.i8_type(), context.i32_type());
    let mut found = places.get_type().get_poison();
    for i in 0..count {
      let i = i32_t.const_int(i.into(), false);
      let place = e(b.build_extract_element(places, i, "place"))?.into_int_value();
      let place = e(b.build_int_z_extend(place, context.i64_type(), "place"))?;
      let from = super::array::element_ptr(b, i8_t.into(), kept, place)?;
      let x = e(b.build_load(i8_t, from, "x"))?;
      found = e(b.build_insert_element(found, x, i, "found"))?;
    }
    Ok(found)
  }

  /// Each number of `v` as the type of what's given, as `as` makes it (`Emitter::convert` does one).
  fn convert(&self, v: VectorValue<'ctx>) -> Result<BasicValueEnum<'ctx>, String> {
    let (b, to) = (self.b, self.ty.into_vector_type());
    let (Kind::Vector(f, _), Kind::Vector(t, _)) = (self.of, self.gives) else {
      return Err(format!(
        "LLVM backend: no vector of {} as {}",
        self.of, self.gives
      ));
    };
    Ok(match (f.is_int(), t.is_int()) {
      _ if f == t => v.into(),
      (false, false) if t.bits() > f.bits() => e(b.build_float_ext(v, to, ""))?.into(),
      (false, false) => e(b.build_float_trunc(v, to, ""))?.into(),
      (true, false) if f.is_signed() => e(b.build_signed_int_to_float(v, to, ""))?.into(),
      (true, false) => e(b.build_unsigned_int_to_float(v, to, ""))?.into(),
      (false, true) => {
        let name = match t.is_signed() {
          true => "llvm.fptosi.sat",
          false => "llvm.fptoui.sat",
        };
        self.call(name, &[self.ty, v.get_type().into()], &[v.into()])?
      }
      (true, true) if t.bits() == f.bits() => v.into(),
      (true, true) if t.bits() < f.bits() => e(b.build_int_truncate(v, to, ""))?.into(),
      (true, true) if f.is_signed() => e(b.build_int_s_extend(v, to, ""))?.into(),
      (true, true) => e(b.build_int_z_extend(v, to, ""))?.into(),
    })
  }
}

/// A bit for each of these, a comparison's answers: the first is the lowest.
fn bits_of<'ctx>(b: &Builder<'ctx>, each: VectorValue<'ctx>) -> Result<IntValue<'ctx>, String> {
  let ty = each.get_type();
  let count = ty.get_size().try_into().expect("a few numbers");
  let bits = e(ty.get_context().custom_width_int_type(count))?;
  Ok(e(b.build_bit_cast(each, bits, "bits"))?.into_int_value())
}

/// How many bits a vector of integers has.
fn bits(v: VectorValue) -> u32 {
  let ty = v.get_type();
  ty.get_size() * ty.get_element_type().into_int_type().get_bit_width()
}

/// The numbers of `v`, and then of `next`, at these places.
fn moved<'ctx>(
  b: &Builder<'ctx>,
  v: VectorValue<'ctx>,
  next: Option<VectorValue<'ctx>>,
  places: impl Iterator<Item = u32>,
) -> Result<VectorValue<'ctx>, String> {
  let i32_t = v.get_type().get_context().i32_type();
  let places: Vec<_> = places.map(|i| i32_t.const_int(i.into(), false)).collect();
  let places = VectorType::const_vector(&places);
  let next = next.unwrap_or(v.get_type().get_poison());
  e(b.build_shuffle_vector(v, next, places, "moved"))
}

/// Some of the bits of a number: those of `v & 15`, or of `v >> 4`.
#[derive(Clone, Copy)]
enum Bits {
  And(u64),
  From(u32),
}

/// What `v` is bits of, the same ones of each number: `None` if it's anything else, or too large to be made larger.
fn some_bits<'ctx>(v: VectorValue<'ctx>) -> Option<(VectorValue<'ctx>, Bits)> {
  let BasicTypeEnum::IntType(number) = v.get_type().get_element_type() else {
    return None;
  };
  let size = number.get_bit_width();
  let made = v.as_instruction()?;
  let operand = |i| match made.get_operand(i)? {
    inkwell::values::Operand::Value(BasicValueEnum::VectorValue(v)) => Some(v),
    _ => None,
  };
  let (of, by) = (operand(0)?, operand(1)?);
  if size >= 64 || !by.is_const() {
    return None;
  }
  let mut each = (0..v.get_type().get_size()).map(|i| {
    // (`get_element_as_constant` is only for some constants, and one of only zeros isn't one of those.)
    let by = unsafe {
      let by = inkwell::llvm_sys::core::LLVMGetAggregateElement(by.as_value_ref(), i);
      (!by.is_null()).then(|| BasicValueEnum::new(by))
    };
    match by {
      Some(BasicValueEnum::IntValue(by)) => by.get_zero_extended_constant(),
      _ => None,
    }
  });
  let by = each.next()??;
  if !each.all(|n| n == Some(by)) {
    return None;
  }
  match made.get_opcode() {
    InstructionOpcode::And => Some((of, Bits::And(by))),
    InstructionOpcode::LShr if by < size.into() => Some((of, Bits::From(by as u32))),
    _ => None,
  }
}

/// Half as many numbers of `v` from `from` on, or all of `v` and then of `next`.
fn part<'ctx>(
  b: &Builder<'ctx>,
  v: VectorValue<'ctx>,
  next: Option<VectorValue<'ctx>>,
  from: u32,
) -> Result<VectorValue<'ctx>, String> {
  let count = v.get_type().get_size();
  let count = if next.is_some() { count * 2 } else { count / 2 };
  moved(b, v, next, from..from + count)
}

/// What `v`'s numbers come to by `join`: of its first half and its second, then of the halves of that, until there's
/// one. That's the order on every processor, so it's the same on each.
fn halved<'ctx>(
  b: &Builder<'ctx>,
  v: VectorValue<'ctx>,
  join: impl Fn(VectorValue<'ctx>, VectorValue<'ctx>) -> Result<VectorValue<'ctx>, String>,
) -> Result<BasicValueEnum<'ctx>, String> {
  let mut left = v;
  while left.get_type().get_size() > 1 {
    let half = left.get_type().get_size() / 2;
    left = join(part(b, left, None, 0)?, part(b, left, None, half)?)?;
  }
  let first = v.get_type().get_context().i32_type().const_zero();
  e(b.build_extract_element(left, first, "whole"))
}

/// Whether each number of `x` is equal to that of `y`.
pub(crate) fn equal<'ctx>(
  b: &Builder<'ctx>,
  x: VectorValue<'ctx>,
  y: VectorValue<'ctx>,
) -> Result<IntValue<'ctx>, String> {
  let each = match x.get_type().get_element_type() {
    BasicTypeEnum::IntType(_) => e(b.build_int_compare(IntPredicate::EQ, x, y, "each"))?,
    _ => e(b.build_float_compare(FloatPredicate::OEQ, x, y, "each"))?,
  };
  let each = bits_of(b, each)?;
  let all = each.get_type().const_all_ones();
  e(b.build_int_compare(IntPredicate::EQ, each, all, "all"))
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
