//! Many numbers as bytes at once, and back: `xs.to_le_bytes()`, `xs.to_be_bytes()` and
//! `b.read_f32s_le(at, count)`. Each number is the bytes of its type, and every NaN is the same one,
//! as in the prelude's `x.to_le_bytes()`.
//!
//! Each is one plain loop over integers as wide as the numbers, without a check in it, which LLVM
//! makes into a copy of memory, or does many at a time.

use inkwell::intrinsics::Intrinsic;
use inkwell::values::{BasicValue, FunctionValue, IntValue};
use inkwell::IntPredicate;
use tycheck::typed_hir::NumTy;

use super::rc::Rc;
use super::string_methods::{e, param_ptr};

/// The bits of `ty`'s infinity, and of the NaN with only its quiet bit set.
fn special_bits(ty: NumTy) -> Option<(u64, u64)> {
  Some(match ty {
    NumTy::F64 | NumTy::Any | NumTy::Float => (0x7ff0 << 48, 0x7ff8 << 48),
    NumTy::F32 => (0x7f80 << 16, 0x7fc0 << 16),
    NumTy::BF16 => (0x7f80, 0x7fc0),
    NumTy::F16 => (0x7c00, 0x7e00),
    _ => return None,
  })
}

impl<'ctx> Rc<'_, 'ctx> {
  /// `ds_bytes_of_<ty>s_<le|be>(xs)`: new bytes, of an array of `ty`s.
  pub(crate) fn bytes_of_numbers(
    &self,
    ty: NumTy,
    big: bool,
  ) -> Result<FunctionValue<'ctx>, String> {
    let name = format!(
      "ds_bytes_of_{}s_{}",
      ty.name(),
      if big { "be" } else { "le" }
    );
    let array_t = super::array::array_type(self.context);
    self.str_fn(&name, self.ptr_t().into(), &[array_t.into()], |rc, b, f| {
      let xs = f.get_nth_param(0).expect("an array").into_struct_value();
      let (data, n) = super::array::array_parts(b, xs)?;
      let bits_t = super::kinds::int_type(rc.context, ty.bits());
      let size = n.get_type().const_int(u64::from(ty.bits() / 8), false);
      let len = e(b.build_int_nuw_mul(n, size, "len"))?;
      let out = rc.new_string(b, len)?;
      rc.each_index(b, f, n, |b, i| {
        let from = unsafe { e(b.build_gep(bits_t, data, &[i], "from"))? };
        let x = e(b.build_load(bits_t, from, "x"))?.into_int_value();
        let x = match special_bits(ty) {
          None => x,
          Some((infinity, nan)) => {
            let k = |v| bits_t.const_int(v, false);
            let sign = 1u64 << (ty.bits() - 1);
            let magnitude = e(b.build_and(x, k(sign - 1), "magnitude"))?;
            let is_nan =
              e(b.build_int_compare(IntPredicate::UGT, magnitude, k(infinity), "is_nan"))?;
            e(b.build_select(is_nan, k(nan), x, "bits"))?.into_int_value()
          }
        };
        let x = rc.in_order(b, x, big)?;
        let to = unsafe { e(b.build_gep(bits_t, out, &[i], "to"))? };
        let store = e(b.build_store(to, x))?;
        store.set_alignment(1).map_err(|e| e.to_string())
      })?;
      e(b.build_return(Some(&out))).map(|_| ())
    })
  }

  /// `ds_<ty>s_of_bytes_<le|be>(b, at, count)`: a new array of `count` `ty`s from byte `at`, which
  /// are there.
  pub(crate) fn numbers_of_bytes(
    &self,
    ty: NumTy,
    big: bool,
  ) -> Result<FunctionValue<'ctx>, String> {
    let name = format!(
      "ds_{}s_of_bytes_{}",
      ty.name(),
      if big { "be" } else { "le" }
    );
    let i64_t = self.context.i64_type();
    let array_t = super::array::array_type(self.context);
    self.str_fn(
      &name,
      array_t.into(),
      &[self.ptr_t().into(), i64_t.into(), i64_t.into()],
      |rc, b, f| {
        let [at, n] = [1, 2].map(|i| f.get_nth_param(i).expect("a number").into_int_value());
        let first = rc.byte_ptr(b, param_ptr(f, 0), at)?;
        let bits_t = super::kinds::int_type(rc.context, ty.bits());
        let data = super::array::malloc_elements(rc.context, rc.module, b, bits_t.into(), n)?;
        rc.each_index(b, f, n, |b, i| {
          let from = unsafe { e(b.build_gep(bits_t, first, &[i], "from"))? };
          let x = e(b.build_load(bits_t, from, "x"))?;
          let load = x.as_instruction_value().expect("a load is an instruction");
          load.set_alignment(1).map_err(|e| e.to_string())?;
          let x = rc.in_order(b, x.into_int_value(), big)?;
          let to = unsafe { e(b.build_gep(bits_t, data, &[i], "to"))? };
          e(b.build_store(to, x)).map(|_| ())
        })?;
        let xs = rc.array_value(b, data, n)?;
        e(b.build_return(Some(&xs))).map(|_| ())
      },
    )
  }

  /// The `ty` that the bytes of `bytes` from `at` are, which are there: one load, wherever it starts.
  pub(crate) fn word_at(
    &self,
    b: &inkwell::builder::Builder<'ctx>,
    bytes: inkwell::values::PointerValue<'ctx>,
    at: IntValue<'ctx>,
    ty: NumTy,
    big: bool,
  ) -> Result<IntValue<'ctx>, String> {
    let bits_t = super::kinds::int_type(self.context, ty.bits());
    let from = self.byte_ptr(b, bytes, at)?;
    let x = e(b.build_load(bits_t, from, "word"))?;
    let load = x.as_instruction_value().expect("a load is an instruction");
    load.set_alignment(1).map_err(|e| e.to_string())?;
    self.in_order(b, x.into_int_value(), big)
  }

  /// `x`, with its bytes the other way around if `big`. (Every processor we compile for has the
  /// least significant first.)
  fn in_order(
    &self,
    b: &inkwell::builder::Builder<'ctx>,
    x: IntValue<'ctx>,
    big: bool,
  ) -> Result<IntValue<'ctx>, String> {
    let ty = x.get_type();
    if !big || ty.get_bit_width() == 8 {
      return Ok(x);
    }
    let swap = Intrinsic::find("llvm.bswap").ok_or("LLVM has no bswap")?;
    let swap = swap
      .get_declaration(self.module, &[ty.into()])
      .ok_or("LLVM has no bswap of this type")?;
    self.call_int(b, swap, &[x.into()])
  }
}
