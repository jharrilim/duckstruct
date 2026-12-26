//! What programs do most to maps, generated for each kind of map: looking a key up, and setting
//! one that's there in a map nothing else holds (docs/design/map-speed.md, step 4). `map.c`
//! does the same for any kind, through a `Types`, and all the rest. This is only for optimized
//! builds: elsewhere it'd be slower than C, which always is optimized.
//!
//! So how a map is laid out is known both here and in `map.c`, which says what it all is.

use inkwell::builder::Builder;
use inkwell::intrinsics::Intrinsic;
use inkwell::types::VectorType;
use inkwell::values::{
  BasicValue, BasicValueEnum, FunctionValue, IntValue, PointerValue, VectorValue,
};
use inkwell::{AtomicOrdering, IntPredicate};

use super::maps::e;
use super::rc::Rc;
use super::Kind;

/// Where things are from a map's payload, in bytes: how many keys it has, how many
/// buckets, and the bucket whose value was let go of, in the `Table`; and the first bucket's pair. The tags are after the last one's.
const LIVE: i64 = 0;
const BUCKETS: i64 = 8;
const EMPTIED: i64 = 16;
const PAIRS: i64 = 24;
/// How many tags are compared at a time (a bit for each in an `i16`), and how far down in a hash its tag is.
const GROUP: u32 = 16;
const TAG: u64 = 57;
/// A cache line's bytes, on most processors.
const LINE: i64 = 64;

impl<'ctx> Rc<'_, 'ctx> {
  /// Whether maps' common paths are generated.
  pub(super) fn fast_maps(&self) -> bool {
    self.generator.opt_level != crate::OptLevel::None
  }

  fn i64_at(
    &self,
    b: &Builder<'ctx>,
    base: PointerValue<'ctx>,
    offset: i64,
  ) -> Result<PointerValue<'ctx>, String> {
    let offset = self.context.i64_type().const_int(offset as u64, true);
    self.bytes_on(b, base, offset)
  }

  fn bytes_on(
    &self,
    b: &Builder<'ctx>,
    base: PointerValue<'ctx>,
    offset: IntValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    unsafe { e(b.build_in_bounds_gep(self.context.i8_type(), base, &[offset], "at")) }
  }

  fn load_i64(
    &self,
    b: &Builder<'ctx>,
    base: PointerValue<'ctx>,
    offset: i64,
  ) -> Result<IntValue<'ctx>, String> {
    let at = self.i64_at(b, base, offset)?;
    e(b.build_load(self.context.i64_type(), at, "n")).map(|v| v.into_int_value())
  }

  /// Asks for what's at `at`, to read soon. It needn't be memory of ours.
  fn prefetch(&self, b: &Builder<'ctx>, at: PointerValue<'ctx>) -> Result<(), String> {
    let prefetch = Intrinsic::find("llvm.prefetch")
      .and_then(|i| i.get_declaration(self.module, &[self.ptr_t().into()]))
      .ok_or("LLVM backend: no `llvm.prefetch`")?;
    // To read, kept in every cache, and data.
    let [read, near, data] = [0, 3, 1].map(|n| self.context.i32_type().const_int(n, false).into());
    e(b.build_call(prefetch, &[at.into(), read, near, data], "")).map(|_| ())
  }

  /// The address of bucket `i`'s pair in map `m`, of kind `kind`.
  fn map_pair_at(
    &self,
    b: &Builder<'ctx>,
    m: PointerValue<'ctx>,
    kind: Kind,
    i: IntValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let size = self
      .map_pair(kind)?
      .size_of()
      .ok_or("LLVM backend: a map's pair has no size")?;
    let at = e(b.build_int_nsw_mul(i, size, "at"))?;
    let pairs = self.i64_at(b, m, PAIRS)?;
    self.bytes_on(b, pairs, at)
  }

  /// The address of the key (0) or the value (1) of the pair in bucket `i` of `m`.
  fn map_part_at(
    &self,
    b: &Builder<'ctx>,
    m: PointerValue<'ctx>,
    kind: Kind,
    i: IntValue<'ctx>,
    part: u32,
  ) -> Result<PointerValue<'ctx>, String> {
    let pair = self.map_pair_at(b, m, kind, i)?;
    e(b.build_struct_gep(self.map_pair(kind)?, pair, part, "part"))
  }

  /// The value in bucket `i` of `m`.
  pub(super) fn map_value(
    &self,
    b: &Builder<'ctx>,
    m: PointerValue<'ctx>,
    kind: Kind,
    i: IntValue<'ctx>,
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let at = self.map_part_at(b, m, kind, i, 1)?;
    let ty = self
      .generator
      .kind_type(self.parts_of(kind)?.1, self.context);
    e(b.build_load(ty, at, "value"))
  }

  /// `ds_map_live(m) -> i64`: how many keys it has.
  pub(super) fn map_live(&self) -> Result<FunctionValue<'ctx>, String> {
    let (i64_t, ptr_t) = (self.context.i64_type(), self.ptr_t());
    self.map_fn(
      "ds_map_live",
      i64_t.fn_type(&[ptr_t.into()], false),
      |b, f| {
        let m = f.get_nth_param(0).expect("a map").into_pointer_value();
        let [none, some] = self.blocks(f, ["none", "some"]);
        let null = e(b.build_is_null(m, "null"))?;
        e(b.build_conditional_branch(null, none, some))?;
        b.position_at_end(none);
        e(b.build_return(Some(&i64_t.const_zero())))?;
        b.position_at_end(some);
        let n = self.load_i64(b, m, LIVE)?;
        e(b.build_return(Some(&n))).map(|_| ())
      },
    )
  }

  /// `ds_map_hash_8(w) -> i64`: SipHash-1-3 of 8 bytes, as `siphash` in `map.c`.
  pub(super) fn map_hash_8(&self) -> Result<FunctionValue<'ctx>, String> {
    let i64_t = self.context.i64_type();
    let ty = i64_t.fn_type(&[i64_t.into()], false);
    self.map_fn("ds_map_hash_8", ty, |b, f| {
      let w = f.get_nth_param(0).expect("a word").into_int_value();
      let i32_t = self.context.i32_type();
      let global = |name: &str, ty: inkwell::types::BasicTypeEnum<'ctx>| {
        self
          .module
          .get_global(name)
          .unwrap_or_else(|| self.module.add_global(ty, None, name))
          .as_pointer_value()
      };
      let [make, made] = self.blocks(f, ["make", "made"]);
      let state = global("ds_map_seed_state", i32_t.into());
      let state = e(b.build_load(i32_t, state, "state"))?;
      state
        .as_instruction_value()
        .ok_or("LLVM backend: a load that isn't an instruction")?
        .set_atomic_ordering(AtomicOrdering::Acquire)
        .map_err(|err| err.to_string())?;
      let ready = i32_t.const_int(2, false);
      let ready = e(b.build_int_compare(IntPredicate::EQ, state.into_int_value(), ready, "ready"))?;
      e(b.build_conditional_branch(ready, made, make))?;
      b.position_at_end(make);
      let void_t = self.context.void_type();
      let make_seed = self.external("ds_map_make_seed", void_t.fn_type(&[], false));
      e(b.build_call(make_seed, &[], ""))?;
      e(b.build_unconditional_branch(made))?;
      b.position_at_end(made);
      let seed = global("ds_map_seed", i64_t.array_type(2).into());
      let (k0, k1) = (self.load_i64(b, seed, 0)?, self.load_i64(b, seed, 8)?);

      let word = |n: u64| i64_t.const_int(n, false);
      let xor = |x, y| e(b.build_xor(x, y, "x"));
      let add = |x, y| e(b.build_int_add(x, y, "a"));
      let rotated = |x, by: u64| {
        let high = e(b.build_left_shift(x, word(by), "high"))?;
        let low = e(b.build_right_shift(x, word(64 - by), false, "low"))?;
        e(b.build_or(high, low, "rotated"))
      };
      let round = |[mut v0, mut v1, mut v2, mut v3]: [IntValue<'ctx>; 4]| {
        v0 = add(v0, v1)?;
        v1 = xor(rotated(v1, 13)?, v0)?;
        v0 = rotated(v0, 32)?;
        v2 = add(v2, v3)?;
        v3 = xor(rotated(v3, 16)?, v2)?;
        v0 = add(v0, v3)?;
        v3 = xor(rotated(v3, 21)?, v0)?;
        v2 = add(v2, v1)?;
        v1 = xor(rotated(v1, 17)?, v2)?;
        v2 = rotated(v2, 32)?;
        Ok::<_, String>([v0, v1, v2, v3])
      };
      let mut v = [
        xor(k0, word(0x736f6d6570736575))?,
        xor(k1, word(0x646f72616e646f6d))?,
        xor(k0, word(0x6c7967656e657261))?,
        xor(k1, word(0x7465646279746573))?,
      ];
      // The 8 bytes, then how many there were.
      for w in [w, word(8 << 56)] {
        v[3] = xor(v[3], w)?;
        v = round(v)?;
        v[0] = xor(v[0], w)?;
      }
      v[2] = xor(v[2], word(0xff))?;
      for _ in 0..3 {
        v = round(v)?;
      }
      let hash = xor(xor(v[0], v[1])?, xor(v[2], v[3])?)?;
      e(b.build_return(Some(&hash))).map(|_| ())
    })
  }

  /// `ds_map_hash_f64(n) -> i64`: as `ds_map_hash_number` in `map.c`, `-0` being the key `0`,
  /// and every NaN one key.
  pub(super) fn map_hash_f64(&self) -> Result<FunctionValue<'ctx>, String> {
    let (i64_t, f64_t) = (self.context.i64_type(), self.context.f64_type());
    let hash_8 = self.map_hash_8()?;
    let ty = i64_t.fn_type(&[f64_t.into()], false);
    self.map_fn("ds_map_hash_f64", ty, |b, f| {
      use inkwell::FloatPredicate::{OEQ, UNO};
      let n = f.get_nth_param(0).expect("a number").into_float_value();
      let zero = f64_t.const_zero();
      let is_zero = e(b.build_float_compare(OEQ, n, zero, "is_zero"))?;
      let is_nan = e(b.build_float_compare(UNO, n, n, "is_nan"))?;
      let bits = e(b.build_bit_cast(n, i64_t, "bits"))?.into_int_value();
      let nan = i64_t.const_int(0x7ff8000000000000, false);
      let bits = e(b.build_select(is_zero, i64_t.const_zero(), bits, "bits"))?.into_int_value();
      let bits = e(b.build_select(is_nan, nan, bits, "bits"))?;
      self.return_call(b, hash_8, &[bits.into()])
    })
  }

  /// Which of the tags in `group` are those of `wanted`, a bit for each.
  fn tags_alike(
    &self,
    b: &Builder<'ctx>,
    group: VectorValue<'ctx>,
    wanted: VectorValue<'ctx>,
  ) -> Result<IntValue<'ctx>, String> {
    let alike = e(b.build_int_compare(IntPredicate::EQ, group, wanted, "alike"))?;
    let bits = self.context.i16_type();
    e(b.build_bit_cast(alike, bits, "bits")).map(|v| v.into_int_value())
  }

  /// `ds_map_find_<kind>(m, key, hash) -> i64`: which bucket has the key, or -1, as `find` in
  /// `map.c`.
  pub(super) fn map_find(&self, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let (i64_t, i8_t, ptr_t) = (
      self.context.i64_type(),
      self.context.i8_type(),
      self.ptr_t(),
    );
    let group_t = i8_t.vec_type(GROUP);
    let bits_t = self.context.i16_type();
    let key_kind = self.parts_of(kind)?.0;
    let key_t = self.generator.kind_type(key_kind, self.context);
    let ty = i64_t.fn_type(&[ptr_t.into(), key_t.into(), i64_t.into()], false);
    let name = format!("ds_map_find_{}", self.generator.code(kind));
    self.map_fn(&name, ty, |b, f| {
      let m = f.get_nth_param(0).expect("a map").into_pointer_value();
      let key = f.get_nth_param(1).expect("a key");
      let hash = f.get_nth_param(2).expect("a hash").into_int_value();
      let zero = bits_t.const_zero();
      let [some, look, compare, other, others, next, found, none] = self.blocks(
        f,
        [
          "some", "look", "compare", "other", "others", "next", "found", "none",
        ],
      );
      let null = e(b.build_is_null(m, "null"))?;
      e(b.build_conditional_branch(null, none, some))?;

      b.position_at_end(some);
      // A small map's tags are mostly in the cache line after the table's. Asked for now, both
      // come at once: where the tags are is only known once the table has.
      let next_line = self.i64_at(b, m, LINE)?;
      self.prefetch(b, next_line)?;
      let buckets = self.load_i64(b, m, BUCKETS)?;
      let tags = self.map_pair_at(b, m, kind, buckets)?;
      let mask = e(b.build_int_sub(buckets, i64_t.const_int(1, false), "mask"))?;
      let first = e(b.build_and(hash, mask, "first"))?;
      let tag = e(b.build_right_shift(hash, i64_t.const_int(TAG, false), false, "tag"))?;
      let tag = e(b.build_int_truncate(tag, i8_t, "tag"))?;
      let i32_t = self.context.i32_type();
      let tag = e(b.build_insert_element(group_t.get_undef(), tag, i32_t.const_zero(), "tag"))?;
      let each = i32_t.vec_type(GROUP).const_zero();
      let tag = e(b.build_shuffle_vector(tag, group_t.get_undef(), each, "tag"))?;
      e(b.build_unconditional_branch(look))?;

      // Some tags, from bucket `from`. They're there past the last bucket too.
      b.position_at_end(look);
      let from_phi = e(b.build_phi(i64_t, "from"))?;
      let from = from_phi.as_basic_value().into_int_value();
      let group = e(b.build_load(group_t, self.bytes_on(b, tags, from)?, "group"))?;
      let load = group.as_instruction_value();
      let load = load.ok_or("LLVM backend: a load that isn't an instruction")?;
      load.set_alignment(1).map_err(|err| err.to_string())?;
      let group = group.into_vector_value();
      let same = self.tags_alike(b, group, tag)?;
      let any = e(b.build_int_compare(IntPredicate::NE, same, zero, "any"))?;
      e(b.build_conditional_branch(any, compare, others))?;

      // Each bucket whose tag is the key's.
      b.position_at_end(compare);
      let left_phi = e(b.build_phi(bits_t, "left"))?;
      let left = left_phi.as_basic_value().into_int_value();
      let lowest = Intrinsic::find("llvm.cttz")
        .and_then(|i| i.get_declaration(self.module, &[bits_t.into()]))
        .ok_or("LLVM backend: no `llvm.cttz`")?;
      let args = [
        left.into(),
        self.context.bool_type().const_int(1, false).into(),
      ];
      let lowest = self.result(b, lowest, &args)?.into_int_value();
      let i = e(b.build_int_z_extend(lowest, i64_t, "i"))?;
      let i = e(b.build_int_add(from, i, "i"))?;
      let i = e(b.build_and(i, mask, "i"))?;
      let have = self.map_part_at(b, m, kind, i, 0)?;
      let same_key = match key_kind {
        Kind::Num(t) if t.is_int() => {
          let have = e(b.build_load(key_t, have, "have"))?.into_int_value();
          e(b.build_int_compare(IntPredicate::EQ, have, key.into_int_value(), "same"))?
        }
        _ => {
          let wanted = self.slot(b, key_t)?;
          e(b.build_store(wanted, key))?;
          let same = self.same_at("ds_map_key_eq", key_kind)?;
          let same = self.result(b, same, &[have.into(), wanted.into()])?;
          let zero = i64_t.const_zero();
          e(b.build_int_compare(IntPredicate::NE, same.into_int_value(), zero, "same"))?
        }
      };
      e(b.build_conditional_branch(same_key, found, other))?;

      b.position_at_end(other);
      let less = e(b.build_int_sub(left, bits_t.const_int(1, false), "less"))?;
      let rest = e(b.build_and(left, less, "rest"))?;
      let more = e(b.build_int_compare(IntPredicate::NE, rest, zero, "more"))?;
      e(b.build_conditional_branch(more, compare, others))?;
      left_phi.add_incoming(&[(&same, look), (&rest, other)]);

      // It would have been put in one of these if any was never used.
      b.position_at_end(others);
      let never = VectorType::const_vector(&[i8_t.const_all_ones(); GROUP as usize]);
      let empty = self.tags_alike(b, group, never)?;
      let empty = e(b.build_int_compare(IntPredicate::NE, empty, zero, "empty"))?;
      e(b.build_conditional_branch(empty, none, next))?;

      b.position_at_end(next);
      let along = i64_t.const_int(GROUP.into(), false);
      let along = e(b.build_int_add(from, along, "along"))?;
      let along = e(b.build_and(along, mask, "along"))?;
      e(b.build_unconditional_branch(look))?;
      from_phi.add_incoming(&[(&first, some), (&along, next)]);

      b.position_at_end(found);
      e(b.build_return(Some(&i)))?;
      b.position_at_end(none);
      e(b.build_return(Some(&i64_t.const_all_ones()))).map(|_| ())
    })
  }

  /// To `there` if `i` is a bucket of `m`, not -1, and nothing else holds `m`, or to `not`.
  fn if_own_bucket(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    m: PointerValue<'ctx>,
    i: IntValue<'ctx>,
    [there, not]: [inkwell::basic_block::BasicBlock<'ctx>; 2],
  ) -> Result<(), String> {
    let i64_t = self.context.i64_type();
    let [found] = self.blocks(f, ["found"]);
    let is_found = e(b.build_int_compare(IntPredicate::SGE, i, i64_t.const_zero(), "is_found"))?;
    e(b.build_conditional_branch(is_found, found, not))?;
    b.position_at_end(found);
    let only = self.is_unique(b, m)?;
    e(b.build_conditional_branch(only, there, not)).map(|_| ())
  }

  /// Lets go of the value at `at`, in bucket `i` of `m`, unless that was done before (it's the
  /// `EMPTIED` one). Afterwards that's `now`. Nothing's done if values aren't counted. Goes on in
  /// a new block.
  #[allow(clippy::too_many_arguments)]
  fn drop_map_value(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    m: PointerValue<'ctx>,
    i: IntValue<'ctx>,
    at: PointerValue<'ctx>,
    value: Kind,
    now: IntValue<'ctx>,
  ) -> Result<(), String> {
    let Some(drop) = self.drop(value)? else {
      return Ok(());
    };
    let [held, done] = self.blocks(f, ["held", "done"]);
    let emptied = self.load_i64(b, m, EMPTIED)?;
    e(b.build_store(self.i64_at(b, m, EMPTIED)?, now))?;
    let is_held = e(b.build_int_compare(IntPredicate::NE, emptied, i, "is_held"))?;
    e(b.build_conditional_branch(is_held, held, done))?;
    b.position_at_end(held);
    let old = e(b.build_load(self.generator.kind_type(value, self.context), at, "old"))?;
    e(b.build_call(drop, &[old.into()], ""))?;
    e(b.build_unconditional_branch(done))?;
    b.position_at_end(done);
    Ok(())
  }

  /// `ds_map_set_at_<kind>(m, key, value, hash, i) -> m`, as `ds_map_set_at` in `map.c`, which
  /// it leaves a key that isn't there and a shared map to.
  pub(super) fn map_set_at(&self, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let (i64_t, ptr_t) = (self.context.i64_type(), self.ptr_t());
    let (key_kind, value_kind) = self.parts_of(kind)?;
    let kind_type = |k| self.generator.kind_type(k, self.context);
    let params = [
      ptr_t.into(),
      kind_type(key_kind).into(),
      kind_type(value_kind).into(),
      i64_t.into(),
      i64_t.into(),
    ];
    let name = format!("ds_map_set_at_{}", self.generator.code(kind));
    self.map_fn(&name, ptr_t.fn_type(&params, false), |b, f| {
      let m = f.get_nth_param(0).expect("a map").into_pointer_value();
      let (key, value) = (
        f.get_nth_param(1).expect("a key"),
        f.get_nth_param(2).expect("a value"),
      );
      let (hash, i) = (
        f.get_nth_param(3).expect("a hash").into_int_value(),
        f.get_nth_param(4).expect("a place").into_int_value(),
      );
      let [there, not] = self.blocks(f, ["there", "not"]);
      self.if_own_bucket(b, f, m, i, [there, not])?;

      b.position_at_end(not);
      let (key_at, value_at) = (
        self.slot(b, key.get_type())?,
        self.slot(b, value.get_type())?,
      );
      e(b.build_store(key_at, key))?;
      e(b.build_store(value_at, value))?;
      let args = [
        m.into(),
        self.map_types(kind)?.into(),
        key_at.into(),
        value_at.into(),
        hash.into(),
        i.into(),
      ];
      let set = self.map_call(b, "ds_map_set_at", ptr_t.into(), &args)?;
      e(b.build_return(Some(&set)))?;

      b.position_at_end(there);
      let at = self.map_part_at(b, m, kind, i, 1)?;
      if let Some(drop) = self.drop(key_kind)? {
        e(b.build_call(drop, &[key.into()], ""))?;
      }
      self.drop_map_value(b, f, m, i, at, value_kind, i64_t.const_all_ones())?;
      e(b.build_store(at, value))?;
      e(b.build_return(Some(&m))).map(|_| ())
    })
  }

  /// `ds_map_emptied_at_<kind>(m, i) -> m`, as `ds_map_emptied_at` in `map.c`. `None` if there's
  /// nothing to let go of, and so nothing to do.
  pub(super) fn map_emptied_at(&self, kind: Kind) -> Result<Option<FunctionValue<'ctx>>, String> {
    let (i64_t, ptr_t) = (self.context.i64_type(), self.ptr_t());
    let value_kind = self.parts_of(kind)?.1;
    if !self.generator.is_counted(value_kind) {
      return Ok(None);
    }
    let name = format!("ds_map_emptied_at_{}", self.generator.code(kind));
    let ty = ptr_t.fn_type(&[ptr_t.into(), i64_t.into()], false);
    let f = self.map_fn(&name, ty, |b, f| {
      let m = f.get_nth_param(0).expect("a map").into_pointer_value();
      let i = f.get_nth_param(1).expect("a place").into_int_value();
      let [there, not] = self.blocks(f, ["there", "not"]);
      self.if_own_bucket(b, f, m, i, [there, not])?;
      b.position_at_end(there);
      let at = self.map_part_at(b, m, kind, i, 1)?;
      self.drop_map_value(b, f, m, i, at, value_kind, i)?;
      e(b.build_unconditional_branch(not))?;
      b.position_at_end(not);
      e(b.build_return(Some(&m))).map(|_| ())
    })?;
    Ok(Some(f))
  }
}
