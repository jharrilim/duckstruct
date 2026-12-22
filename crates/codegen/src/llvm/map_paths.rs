//! What programs do most to maps, generated for each kind of map: looking a key up, and setting
//! one that's there in a map nothing else holds (docs/design/map-speed.md, step 4). `map.c`
//! does the same for any kind, through a `Types`, and all the rest. This is only for optimized
//! builds: elsewhere it'd be slower than C, which always is optimized.
//!
//! So how a map is laid out is known both here and in `map.c`, which says what it all is.

use inkwell::builder::Builder;
use inkwell::values::{BasicValue, BasicValueEnum, FunctionValue, IntValue, PointerValue};
use inkwell::{AtomicOrdering, IntPredicate};

use super::maps::e;
use super::rc::Rc;
use super::Kind;

/// Where things are from a map's payload, in bytes: its count and how many entries there's room
/// for, in the header; how many are live, and how many slots there are, in the `Table`; and the
/// first entry.
const COUNT: i64 = -24;
const CAPACITY: i64 = -8;
const LIVE_ENTRIES: i64 = 0;
const SLOTS: i64 = 8;
const ENTRIES: i64 = 16;
/// The size of the word an entry starts with, and what its low bits say.
const WORD: u64 = 8;
const LIVE: u64 = 1;
const EMPTIED: u64 = 3;
const STATE: u64 = 3;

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

  /// The address of entry `i` of map `m`, of kind `kind`.
  fn map_entry_at(
    &self,
    b: &Builder<'ctx>,
    m: PointerValue<'ctx>,
    kind: Kind,
    i: IntValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let i64_t = self.context.i64_type();
    let pair = self
      .map_pair(kind)?
      .size_of()
      .ok_or("LLVM backend: a map's pair has no size")?;
    let size = pair.const_add(i64_t.const_int(WORD, false));
    let at = e(b.build_int_nsw_mul(i, size, "at"))?;
    let entries = self.i64_at(b, m, ENTRIES)?;
    self.bytes_on(b, entries, at)
  }

  /// The address of the key (0) or the value (1) of the entry at `entry`.
  fn map_part_at(
    &self,
    b: &Builder<'ctx>,
    entry: PointerValue<'ctx>,
    kind: Kind,
    part: u32,
  ) -> Result<PointerValue<'ctx>, String> {
    let pair = self.i64_at(b, entry, WORD as i64)?;
    e(b.build_struct_gep(self.map_pair(kind)?, pair, part, "part"))
  }

  /// The value of entry `i` of `m`.
  pub(super) fn map_value(
    &self,
    b: &Builder<'ctx>,
    m: PointerValue<'ctx>,
    kind: Kind,
    i: IntValue<'ctx>,
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let entry = self.map_entry_at(b, m, kind, i)?;
    let at = self.map_part_at(b, entry, kind, 1)?;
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
        let n = self.load_i64(b, m, LIVE_ENTRIES)?;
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

  /// `ds_map_find_<kind>(m, key, hash) -> i64`: where the key is, or -1, as `find` in `map.c`.
  pub(super) fn map_find(&self, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let (i64_t, i32_t, ptr_t) = (
      self.context.i64_type(),
      self.context.i32_type(),
      self.ptr_t(),
    );
    let key_kind = self.parts_of(kind)?.0;
    let key_t = self.generator.kind_type(key_kind, self.context);
    let ty = i64_t.fn_type(&[ptr_t.into(), key_t.into(), i64_t.into()], false);
    let name = format!("ds_map_find_{}", self.generator.code(kind));
    self.map_fn(&name, ty, |b, f| {
      let m = f.get_nth_param(0).expect("a map").into_pointer_value();
      let key = f.get_nth_param(1).expect("a key");
      let hash = f.get_nth_param(2).expect("a hash").into_int_value();
      let one = i64_t.const_int(1, false);
      let [some, probe, used, compare, next, found, none] = self.blocks(
        f,
        ["some", "probe", "used", "compare", "next", "found", "none"],
      );
      let null = e(b.build_is_null(m, "null"))?;
      e(b.build_conditional_branch(null, none, some))?;

      b.position_at_end(some);
      let capacity = self.load_i64(b, m, CAPACITY)?;
      let slots = self.map_entry_at(b, m, kind, capacity)?;
      let mask = e(b.build_int_sub(self.load_i64(b, m, SLOTS)?, one, "mask"))?;
      let state = i64_t.const_int(STATE, false);
      let wanted = e(b.build_or(hash, state, "wanted"))?;
      let first = e(b.build_right_shift(hash, i64_t.const_int(2, false), false, "first"))?;
      let first = e(b.build_and(first, mask, "first"))?;
      e(b.build_unconditional_branch(probe))?;

      b.position_at_end(probe);
      let s = e(b.build_phi(i64_t, "s"))?;
      let at = s.as_basic_value().into_int_value();
      let slot = unsafe { e(b.build_in_bounds_gep(i32_t, slots, &[at], "slot"))? };
      let slot = e(b.build_load(i32_t, slot, "held"))?.into_int_value();
      // Empty (0): it isn't there. A removed one's (the most there is): the next.
      let cases = [(i32_t.const_zero(), none), (i32_t.const_all_ones(), next)];
      e(b.build_switch(slot, used, &cases))?;

      b.position_at_end(used);
      let i = e(b.build_int_z_extend(slot, i64_t, "i"))?;
      let i = e(b.build_int_sub(i, one, "i"))?;
      let entry = self.map_entry_at(b, m, kind, i)?;
      let word = e(b.build_or(self.load_i64(b, entry, 0)?, state, "word"))?;
      let alike = e(b.build_int_compare(IntPredicate::EQ, word, wanted, "alike"))?;
      e(b.build_conditional_branch(alike, compare, next))?;

      b.position_at_end(compare);
      let have = self.map_part_at(b, entry, kind, 0)?;
      let same = match key_kind {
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
      e(b.build_conditional_branch(same, found, next))?;

      b.position_at_end(next);
      let along = e(b.build_int_add(at, one, "along"))?;
      let along = e(b.build_and(along, mask, "along"))?;
      e(b.build_unconditional_branch(probe))?;
      s.add_incoming(&[(&first, some), (&along, next)]);

      b.position_at_end(found);
      e(b.build_return(Some(&i)))?;
      b.position_at_end(none);
      e(b.build_return(Some(&i64_t.const_all_ones()))).map(|_| ())
    })
  }

  /// To `there` if place `i` is an entry of `m` and nothing else holds `m`, or to `not`.
  fn if_own_entry(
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
    let count = self.load_i64(b, m, COUNT)?;
    let only = e(b.build_int_compare(IntPredicate::EQ, count, i64_t.const_int(1, false), "only"))?;
    e(b.build_conditional_branch(only, there, not)).map(|_| ())
  }

  /// Lets go of the value at `at` of an entry whose word is `word`, unless that was done
  /// before (`EMPTIED`), if values are counted. Goes on in a new block.
  fn drop_map_value(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    word: IntValue<'ctx>,
    at: PointerValue<'ctx>,
    value: Kind,
  ) -> Result<(), String> {
    let Some(drop) = self.drop(value)? else {
      return Ok(());
    };
    let i64_t = self.context.i64_type();
    let [held, done] = self.blocks(f, ["held", "done"]);
    let state = e(b.build_and(word, i64_t.const_int(STATE, false), "state"))?;
    let emptied = i64_t.const_int(EMPTIED, false);
    let is_held = e(b.build_int_compare(IntPredicate::NE, state, emptied, "is_held"))?;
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
      self.if_own_entry(b, f, m, i, [there, not])?;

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
      let entry = self.map_entry_at(b, m, kind, i)?;
      let at = self.map_part_at(b, entry, kind, 1)?;
      if let Some(drop) = self.drop(key_kind)? {
        e(b.build_call(drop, &[key.into()], ""))?;
      }
      // (Only one that's counted is ever emptied.)
      if self.generator.is_counted(value_kind) {
        let word = self.load_i64(b, entry, 0)?;
        self.drop_map_value(b, f, word, at, value_kind)?;
        let word = e(b.build_and(word, i64_t.const_int(!STATE, false), "word"))?;
        let word = e(b.build_or(word, i64_t.const_int(LIVE, false), "word"))?;
        e(b.build_store(entry, word))?;
      }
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
      self.if_own_entry(b, f, m, i, [there, not])?;
      b.position_at_end(there);
      let entry = self.map_entry_at(b, m, kind, i)?;
      let at = self.map_part_at(b, entry, kind, 1)?;
      let word = self.load_i64(b, entry, 0)?;
      let emptied = e(b.build_or(word, i64_t.const_int(EMPTIED, false), "emptied"))?;
      e(b.build_store(entry, emptied))?;
      self.drop_map_value(b, f, word, at, value_kind)?;
      e(b.build_unconditional_branch(not))?;
      b.position_at_end(not);
      e(b.build_return(Some(&m))).map(|_| ())
    })?;
    Ok(Some(f))
  }
}
