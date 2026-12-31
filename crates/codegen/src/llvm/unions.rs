//! How a union (a value that's one of several kinds: any `enum`, `Option`, `Result`) is laid out,
//! and what puts a member in one and takes it out. See `docs/design/enum-layout.md`.
//!
//! A union is an `i64` that says which member it holds, its tag, and then the member, laid out as
//! it is anywhere else. So all of the members have the same room, and a union is as big as its
//! biggest. At the LLVM level it's a struct of the tag and *slots*, which cover that room:
//!
//! ```text
//! enum Token { Number { n: i32 }, Word { s: string }, Open { at: i32, deep: i32 } }
//! { i64 tag, i64 }                  n, s, or `at` and `deep` in one word
//!
//! Option<i32>, and any with one member that holds something
//! { i64 tag, i32 }                  as it was
//! ```
//!
//! For each word (8 bytes) of the room, if the members with something there have the same, the slots are
//! that. If not, the word is an integer, and what's put in it is made one: LLVM sees that a pointer
//! that's put in and taken out is the same pointer. Which way a word goes doesn't move anything, so
//! a member can be read at its address in memory, 8 bytes past its union's.

use inkwell::{
  builder::Builder,
  context::Context,
  types::{BasicTypeEnum, IntType},
  values::{BasicValueEnum, IntValue, PointerValue, StructValue, VectorValue},
  AddressSpace,
};
use tycheck::typed_hir::NumTy;

use super::{
  kinds::{int_type, Kind},
  LlvmGenerator,
};

/// The most parts of a value that a function is passed each by itself. (Measured, in
/// docs/design/large-values.md.)
const MOST_PARTS_PASSED: usize = 4;

/// The bytes of a union's tag, and of each word after it.
const WORD: u64 = 8;

fn e<T, E: std::fmt::Display>(r: Result<T, E>) -> Result<T, String> {
  r.map_err(|e| format!("LLVM backend: {}", e))
}

/// A value that isn't made of others, at the LLVM level.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Scalar {
  /// An integer of so many bits: 1, 8, 16, 32 or 64.
  Int(u32),
  F16,
  BF16,
  F32,
  F64,
  Pointer,
}

impl Scalar {
  /// Its size in memory, in bytes, which is its alignment as well.
  fn size(self) -> u64 {
    match self {
      Scalar::Int(bits) => u64::from(bits.div_ceil(8)),
      Scalar::F16 | Scalar::BF16 => 2,
      Scalar::F32 => 4,
      Scalar::F64 | Scalar::Pointer => 8,
    }
  }

  /// The integer type with its bits.
  fn bits(self, context: &Context) -> IntType<'_> {
    match self {
      Scalar::Int(1) => context.bool_type(),
      Scalar::Int(bits) => int_type(context, bits),
      other => int_type(context, other.size() as u32 * 8),
    }
  }

  fn llvm(self, context: &Context) -> BasicTypeEnum<'_> {
    match self {
      Scalar::Int(_) => self.bits(context).into(),
      Scalar::F16 => context.f16_type().into(),
      Scalar::BF16 => context.bf16_type().into(),
      Scalar::F32 => context.f32_type().into(),
      Scalar::F64 => context.f64_type().into(),
      Scalar::Pointer => context.ptr_type(AddressSpace::default()).into(),
    }
  }
}

/// A scalar in a value of some kind, and how many bytes from the start of the value it is in memory.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct Leaf {
  at: u64,
  scalar: Scalar,
}

/// All that a value of some kind is made of, in the order it's in memory, which is the order that
/// [`parts_of`] takes it apart in and [`made_of`] puts it together in.
struct Layout {
  leaves: Vec<Leaf>,
  size: u64,
  align: u64,
}

impl Layout {
  fn of(scalar: Scalar) -> Layout {
    Layout {
      leaves: vec![Leaf { at: 0, scalar }],
      size: scalar.size(),
      align: scalar.size(),
    }
  }

  /// A vector's: its words, whatever numbers those are of (see `words_of`).
  fn of_vector(bytes: u64) -> Layout {
    let word = |i: u64| Leaf {
      at: i * WORD,
      scalar: Scalar::Int(64),
    };
    Layout {
      leaves: (0..bytes / WORD).map(word).collect(),
      size: bytes,
      align: bytes,
    }
  }

  /// A struct's, from its fields', as LLVM lays one out.
  fn of_struct(fields: impl IntoIterator<Item = Layout>) -> Layout {
    let mut all = Layout {
      leaves: vec![],
      size: 0,
      align: 1,
    };
    for field in fields {
      let start = all.size.next_multiple_of(field.align);
      all.align = all.align.max(field.align);
      all.size = start + field.size;
      all.leaves.extend(field.leaves.into_iter().map(|leaf| Leaf {
        at: start + leaf.at,
        ..leaf
      }));
    }
    all.size = all.size.next_multiple_of(all.align);
    all
  }
}

/// A scalar in the room of a union, and how many bytes past the tag it starts.
pub(crate) type Slot = (u64, Scalar);

/// The slots for members with these layouts, which start past the tag.
fn slots_for(members: &[Layout]) -> Vec<Slot> {
  let words = members.iter().map(|m| m.size.div_ceil(WORD)).max();
  let mut slots: Vec<Slot> = Vec::new();
  // Where LLVM would have the last slot end.
  let mut end: u64 = 0;
  for word in 0..words.unwrap_or(0) {
    let mut held = members
      .iter()
      .map(|m| {
        let here = m.leaves.iter().filter(|leaf| leaf.at / WORD == word);
        here.map(|leaf| (leaf.at, leaf.scalar)).collect::<Vec<_>>()
      })
      .filter(|here| !here.is_empty());
    let Some(first) = held.next() else {
      // (Ahead of a vector, or after what's in a struct with one. It's there all the same.)
      slots.push((word * WORD, Scalar::Int(64)));
      end = (word + 1) * WORD;
      continue;
    };
    // LLVM has each slot as soon after the last as it can be. That's sooner than it is in memory where
    // there's a gap after a struct in a struct, or before a small number that starts a word.
    let mut after = end;
    let in_place = first.iter().all(|(at, scalar)| {
      let start = after.next_multiple_of(scalar.size());
      after = start + scalar.size();
      start == *at
    });
    if in_place && held.all(|here| here == first) {
      slots.extend(first);
      end = after;
    } else {
      slots.push((word * WORD, Scalar::Int(64)));
      end = (word + 1) * WORD;
    }
  }
  slots
}

/// Where in a union's slots a member's scalar is.
enum Held {
  /// It's this slot.
  Whole(usize),
  /// It's these bits of this slot, which is a word: the first of them.
  Bits(usize, u64),
}

fn held(slots: &[Slot], leaf: &Leaf) -> Held {
  if let Some(i) = slots.iter().position(|s| *s == (leaf.at, leaf.scalar)) {
    return Held::Whole(i);
  }
  let word = leaf.at / WORD * WORD;
  let i = slots.iter().position(|s| *s == (word, Scalar::Int(64)));
  Held::Bits(i.expect("a word for what's in it"), (leaf.at - word) * 8)
}

impl LlvmGenerator<'_> {
  fn layout(&self, kind: Kind) -> Layout {
    match kind {
      Kind::Number => Layout::of(Scalar::F64),
      Kind::Num(NumTy::F32) => Layout::of(Scalar::F32),
      Kind::Num(NumTy::F16) => Layout::of(Scalar::F16),
      Kind::Num(NumTy::BF16) => Layout::of(Scalar::BF16),
      Kind::Num(t) => Layout::of(Scalar::Int(t.bits())),
      Kind::Bool => Layout::of(Scalar::Int(1)),
      Kind::Int => Layout::of(Scalar::Int(64)),
      Kind::Str
      | Kind::Bytes
      | Kind::Task(_)
      | Kind::Boxed(_)
      | Kind::Map(_)
      | Kind::Channel(_) => Layout::of(Scalar::Pointer),
      Kind::Mask(count) => Layout::of(Scalar::Int(super::vectors::mask_bits(count))),
      Kind::Vector(num, count) => Layout::of_vector(u64::from(num.bits() / 8 * count)),
      Kind::Array(_) => Layout::of_struct([Scalar::Pointer, Scalar::Int(64)].map(Layout::of)),
      Kind::Object(id) => {
        let fields = self.shape(id).fields;
        Layout::of_struct(fields.into_iter().map(|(_, k)| self.layout(k)))
      }
      Kind::Func(id) => {
        let captures = self.func_shape(id).captures;
        Layout::of_struct(captures.into_iter().map(|(_, k)| self.layout(k)))
      }
      Kind::Union(_) => {
        let slots = self.union_slots(kind);
        let slots = slots.into_iter().map(|(_, scalar)| scalar);
        Layout::of_struct(
          std::iter::once(Scalar::Int(64))
            .chain(slots)
            .map(Layout::of),
        )
      }
    }
  }

  /// Whether a value of this kind is given to a function by pointer (see `mir::by_pointer`): it's an
  /// object or a union of more parts than are worth passing each by itself.
  pub(crate) fn is_large(&self, kind: Kind) -> bool {
    let whole = matches!(kind, Kind::Object(_) | Kind::Func(_) | Kind::Union(_));
    whole && self.layout(kind).leaves.len() > MOST_PARTS_PASSED
  }

  /// The bytes a value of this kind takes in memory.
  pub(crate) fn size_of(&self, kind: Kind) -> u64 {
    self.layout(kind).size
  }

  /// What a union has after its tag.
  fn union_slots(&self, kind: Kind) -> Vec<Slot> {
    let Kind::Union(id) = kind else {
      unreachable!("only a union has slots");
    };
    if let Some(slots) = self.union_slots.borrow().get(&id) {
      return slots.clone();
    }
    let members = self.members(kind).into_iter();
    let slots = slots_for(&members.map(|k| self.layout(k)).collect::<Vec<_>>());
    self.union_slots.borrow_mut().insert(id, slots.clone());
    slots
  }

  /// The fields of a union's struct: its tag and its slots.
  pub(crate) fn union_fields<'ctx>(
    &self,
    kind: Kind,
    context: &'ctx Context,
  ) -> Vec<BasicTypeEnum<'ctx>> {
    let slots = self.union_slots(kind).into_iter();
    std::iter::once(context.i64_type().into())
      .chain(slots.map(|(_, scalar)| scalar.llvm(context)))
      .collect()
  }

  /// A union of the kind `kind` that holds `value`, its member `member`.
  pub(crate) fn put_member<'ctx>(
    &self,
    b: &Builder<'ctx>,
    context: &'ctx Context,
    kind: Kind,
    member: usize,
    value: BasicValueEnum<'ctx>,
  ) -> Result<StructValue<'ctx>, String> {
    let i64_t = context.i64_type();
    let slots = self.union_slots(kind);
    let ty = self.kind_type(kind, context).into_struct_type();
    let tag = i64_t.const_int(member as u64, false);
    // What it doesn't use is left as it is: nothing reads it.
    let mut union = e(b.build_insert_value(ty.get_undef(), tag, 0, "tag"))?.into_struct_value();
    let mut words: Vec<Option<IntValue<'ctx>>> = vec![None; slots.len()];
    let mut parts = Vec::new();
    parts_of(b, value, &mut parts)?;
    let leaves = self.layout(self.members(kind)[member]).leaves;
    debug_assert_eq!(leaves.len(), parts.len());
    for (leaf, part) in leaves.into_iter().zip(parts) {
      match held(&slots, &leaf) {
        Held::Whole(i) => {
          union = e(b.build_insert_value(union, part, i as u32 + 1, "member"))?.into_struct_value();
        }
        Held::Bits(i, first) => {
          let mut bits = match leaf.scalar {
            Scalar::Int(_) => part.into_int_value(),
            Scalar::Pointer => e(b.build_ptr_to_int(part.into_pointer_value(), i64_t, "bits"))?,
            float => e(b.build_bit_cast(part, float.bits(context), "bits"))?.into_int_value(),
          };
          if bits.get_type() != i64_t {
            bits = e(b.build_int_z_extend(bits, i64_t, "bits"))?;
          }
          if first != 0 {
            bits = e(b.build_left_shift(bits, i64_t.const_int(first, false), "bits"))?;
          }
          words[i] = Some(match words[i] {
            Some(word) => e(b.build_or(word, bits, "word"))?,
            None => bits,
          });
        }
      }
    }
    for (i, word) in words.into_iter().enumerate() {
      if let Some(word) = word {
        union = e(b.build_insert_value(union, word, i as u32 + 1, "member"))?.into_struct_value();
      }
    }
    Ok(union)
  }

  /// What `union`, of the kind `kind`, holds, if that's its member `member`: anything if not.
  pub(crate) fn take_member<'ctx>(
    &self,
    b: &Builder<'ctx>,
    context: &'ctx Context,
    kind: Kind,
    member: usize,
    union: StructValue<'ctx>,
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let i64_t = context.i64_type();
    let slots = self.union_slots(kind);
    let member = self.members(kind)[member];
    let mut parts = Vec::new();
    for leaf in self.layout(member).leaves {
      parts.push(match held(&slots, &leaf) {
        Held::Whole(i) => e(b.build_extract_value(union, i as u32 + 1, "member"))?,
        Held::Bits(i, first) => {
          let mut bits = e(b.build_extract_value(union, i as u32 + 1, "word"))?.into_int_value();
          if first != 0 {
            bits = e(b.build_right_shift(bits, i64_t.const_int(first, false), false, "bits"))?;
          }
          let int = leaf.scalar.bits(context);
          if int != i64_t {
            bits = e(b.build_int_truncate(bits, int, "bits"))?;
          }
          let ty = leaf.scalar.llvm(context);
          match leaf.scalar {
            Scalar::Int(_) => bits.into(),
            Scalar::Pointer => {
              e(b.build_int_to_ptr(bits, ty.into_pointer_type(), "member"))?.into()
            }
            _ => e(b.build_bit_cast(bits, ty, "member"))?,
          }
        }
      });
    }
    made_of(b, self.kind_type(member, context), &mut parts.into_iter())
  }

  /// The address of what a union at `union` holds, whichever that is.
  pub(crate) fn member_address<'ctx>(
    &self,
    b: &Builder<'ctx>,
    context: &'ctx Context,
    union: PointerValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let past_the_tag = [context.i64_type().const_int(WORD, false)];
    // SAFETY: it's in the union, or at its end if none of its members hold anything.
    e(unsafe { b.build_in_bounds_gep(context.i8_type(), union, &past_the_tag, "member") })
  }
}

/// The words that `vector` is, as a vector of those.
fn words_of<'ctx>(
  b: &Builder<'ctx>,
  vector: VectorValue<'ctx>,
) -> Result<VectorValue<'ctx>, String> {
  let ty = vector.get_type();
  let bits = match ty.get_element_type() {
    BasicTypeEnum::FloatType(t) => t.get_bit_width(),
    number => number.into_int_type().get_bit_width(),
  };
  let words = ty
    .get_context()
    .i64_type()
    .vec_type(bits * ty.get_size() / 64);
  Ok(e(b.build_bit_cast(vector, words, "words"))?.into_vector_value())
}

/// Adds all that `value` is made of to `parts`: each struct in it is taken apart once.
fn parts_of<'ctx>(
  b: &Builder<'ctx>,
  value: BasicValueEnum<'ctx>,
  parts: &mut Vec<BasicValueEnum<'ctx>>,
) -> Result<(), String> {
  match value {
    BasicValueEnum::StructValue(value) => {
      for i in 0..value.get_type().count_fields() {
        let field = e(b.build_extract_value(value, i, ""))?;
        parts_of(b, field, parts)?;
      }
    }
    BasicValueEnum::VectorValue(vector) => {
      let words = words_of(b, vector)?;
      let i64_t = words.get_type().get_context().i64_type();
      for i in 0..words.get_type().get_size() {
        let at = i64_t.const_int(i.into(), false);
        parts.push(e(b.build_extract_element(words, at, "word"))?);
      }
    }
    scalar => parts.push(scalar),
  }
  Ok(())
}

/// The value of type `ty` made of what's next in `parts`: each struct in it is put together once.
fn made_of<'ctx>(
  b: &Builder<'ctx>,
  ty: BasicTypeEnum<'ctx>,
  parts: &mut impl Iterator<Item = BasicValueEnum<'ctx>>,
) -> Result<BasicValueEnum<'ctx>, String> {
  match ty {
    BasicTypeEnum::StructType(ty) => {
      let mut value = ty.get_undef();
      for (i, field) in ty.get_field_types().into_iter().enumerate() {
        let part = made_of(b, field, parts)?;
        value = e(b.build_insert_value(value, part, i as u32, ""))?.into_struct_value();
      }
      Ok(value.into())
    }
    BasicTypeEnum::VectorType(ty) => {
      let mut words = words_of(b, ty.get_undef())?;
      let i64_t = words.get_type().get_context().i64_type();
      for i in 0..words.get_type().get_size() {
        let at = i64_t.const_int(i.into(), false);
        let word = parts.next().expect("a word of a vector");
        words = e(b.build_insert_element(words, word, at, "words"))?;
      }
      e(b.build_bit_cast(words, ty, "vector"))
    }
    _ => Ok(parts.next().expect("a scalar of a value")),
  }
}

#[cfg(test)]
mod tests {
  use super::*;
  use Scalar::{Int, Pointer, F16, F32, F64};

  fn all(scalars: &[Scalar]) -> Layout {
    Layout::of_struct(scalars.iter().map(|s| Layout::of(*s)))
  }

  #[test]
  fn members_share_their_room() {
    let array = || all(&[Pointer, Int(64)]);
    for (members, slots) in [
      // Nothing, and one that holds something: that, as it is.
      (vec![all(&[]), all(&[Int(32)])], vec![(0, Int(32))]),
      (vec![all(&[]), all(&[])], vec![]),
      (vec![all(&[]), array()], vec![(0, Pointer), (8, Int(64))]),
      // The same in both.
      (
        vec![all(&[Pointer]), Layout::of(Pointer)],
        vec![(0, Pointer)],
      ),
      (
        vec![all(&[F64]), all(&[F64, F64])],
        vec![(0, F64), (8, F64)],
      ),
      // Not the same: the first word of these, and not the second.
      (vec![all(&[Int(32)]), all(&[Pointer])], vec![(0, Int(64))]),
      (vec![all(&[F64]), array()], vec![(0, Int(64)), (8, Int(64))]),
      (
        vec![all(&[F64, F32, Int(8)]), all(&[Pointer])],
        vec![(0, Int(64)), (8, F32), (12, Int(8))],
      ),
      (
        vec![all(&[Int(32)]), all(&[Int(32), Int(32)])],
        vec![(0, Int(64))],
      ),
      // The `f16` starts a word, and would be right after the `i16`.
      (
        vec![Layout::of_struct([
          all(&[Int(64), Int(16)]),
          Layout::of(F16),
        ])],
        vec![(0, Int(64)), (8, Int(16)), (16, Int(64))],
      ),
      // `{ { i16, i8 }, i8 }` has a byte between the last two, that `{ i16, i8, i8 }` wouldn't.
      (
        vec![Layout::of_struct([
          all(&[Int(16), Int(8)]),
          Layout::of(Int(8)),
        ])],
        vec![(0, Int(64))],
      ),
    ] {
      assert_eq!(slots_for(&members), slots);
    }
  }

  /// Every slot is where LLVM has it, and all that a member holds is in one, whole.
  #[test]
  fn slots_are_where_they_say() {
    let small = [Int(1), Int(8), Int(16), F16, Int(32), F32, Int(64), Pointer];
    // Every struct of three of those, with the last two in one of their own or not.
    let structs = || {
      (0..small.len().pow(3) * 2).map(|n| {
        let [a, b, c] = [n, n / 8, n / 64].map(|i| small[i % 8]);
        if n < 512 {
          all(&[a, b, c])
        } else {
          Layout::of_struct([Layout::of(a), all(&[b, c]), Layout::of(b)])
        }
      })
    };
    for (n, one) in structs().enumerate() {
      let members = [one, structs().nth(n * 37 % 1024).unwrap()];
      for members in [&members[..1], &members[..]] {
        let slots = slots_for(members);
        let scalars = std::iter::once(Int(64)).chain(slots.iter().map(|s| s.1));
        let union = Layout::of_struct(scalars.map(Layout::of));
        let places = union.leaves[1..].iter().map(|l| l.at - WORD);
        assert!(places.eq(slots.iter().map(|s| s.0)), "{:?}", slots);
        for member in members {
          assert!(union.size >= WORD + member.size, "{:?}", slots);
          for leaf in &member.leaves {
            held(&slots, leaf);
          }
        }
      }
    }
  }

  #[test]
  fn vectors_are_laid_out_as_llvm_does() {
    let context = Context::create();
    let machine = crate::llvm::module::host_target_machine(crate::OptLevel::None).unwrap();
    let target = machine.get_target_data();
    for (num, count) in [(NumTy::F32, 4), (NumTy::F64, 4), (NumTy::F32, 16)] {
      let vector = crate::llvm::vectors::vector_type(&context, num, count);
      let bytes = target.get_abi_size(&vector);
      let ours = || Layout::of_vector(bytes);
      assert_eq!(ours().align, u64::from(target.get_abi_alignment(&vector)));
      // `{ f64, vector, i32 }`, which has room between, and after.
      let holder = [F64.llvm(&context), vector.into(), Int(32).llvm(&context)];
      let holder = context.struct_type(&holder, false);
      let holds = || Layout::of_struct([Layout::of(F64), ours(), Layout::of(Int(32))]);
      assert_eq!(holds().size, target.get_abi_size(&holder));
      assert_eq!(
        holds().leaves[1].at,
        target.offset_of_element(&holder, 1).unwrap()
      );
      // A union of that and something else has all of it, where it says.
      let slots = slots_for(&[holds(), all(&[Pointer])]);
      let mut fields = vec![context.i64_type().into()];
      fields.extend(slots.iter().map(|(_, s)| s.llvm(&context)));
      let union = context.struct_type(&fields, false);
      assert_eq!(target.get_abi_size(&union), WORD + holds().size);
      for (i, (at, _)) in slots.iter().enumerate() {
        assert_eq!(
          target.offset_of_element(&union, i as u32 + 1),
          Some(WORD + at)
        );
      }
    }
  }

  #[test]
  fn structs_are_laid_out_as_llvm_does() {
    let context = Context::create();
    let machine = crate::llvm::module::host_target_machine(crate::OptLevel::None).unwrap();
    let target = machine.get_target_data();
    let scalars = [Int(1), Int(8), Int(16), Int(32), Int(64), F32, F64, Pointer];
    for (i, a) in scalars.iter().enumerate() {
      for b in &scalars {
        let c = &scalars[(i * 3 + 1) % scalars.len()];
        let inner = context.struct_type(&[a.llvm(&context), b.llvm(&context)], false);
        let outer = context.struct_type(&[c.llvm(&context), inner.into(), a.llvm(&context)], false);
        let ours = Layout::of_struct([Layout::of(*c), all(&[*a, *b]), Layout::of(*a)]);
        assert_eq!(ours.size, target.get_abi_size(&outer));
        assert_eq!(ours.align, u64::from(target.get_abi_alignment(&outer)));
        let start = target.offset_of_element(&outer, 1).unwrap();
        let places = [
          0,
          start,
          start + target.offset_of_element(&inner, 1).unwrap(),
          target.offset_of_element(&outer, 2).unwrap(),
        ];
        assert_eq!(ours.leaves.iter().map(|l| l.at).collect::<Vec<_>>(), places);
      }
    }
  }
}
