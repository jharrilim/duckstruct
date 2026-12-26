//! `exp` of an `f32`, as arithmetic that has no branches: a loop with it does as many at a time as the
//! processor can, where one that calls the C library's does one. It's within 1.03 units in the last
//! place for every `f32`. (An `f64`'s is the C library's, which is closer and as quick by itself.)

use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::values::{FloatValue, FunctionValue, IntValue};
use inkwell::FloatPredicate;

use super::rc::Rc;
use super::string_methods::e;

/// What `math`'s `__exp32` is. It takes and gives an `f64`, as all of its leaves do.
pub(crate) const NAME: &str = "ds_exp_f32";

/// 1.5 * 2^23. Added to a number that's not too large, the sum has the nearest whole number in its lowest
/// bits.
const WHOLE: f64 = 12582912.0;

/// The logarithm of 2, as the `f32`s 0x1.62e4p-1, which a whole number up to 2^10 multiplies without
/// rounding, and 0x1.7f7d1cp-20.
const LN_2: (f64, f64) = (0.693145751953125, 1.428606765330187e-6);

impl<'ctx> Rc<'_, 'ctx> {
  /// [`NAME`]: x is n * ln 2 + r, with n whole and r from -0.35 to 0.35. So e^x is 2^n * e^r, and e^r is
  /// the first of the terms it's the sum of, 1 + r + r² / 2 + r³ / 6 and so on.
  pub(crate) fn exp_f32(&self) -> Result<FunctionValue<'ctx>, String> {
    let (f64_t, f32_t) = (self.context.f64_type(), self.context.f32_type());
    let i32_t = self.context.i32_type();
    let made = self.str_fn(NAME, f64_t.into(), &[f64_t.into()], |_, b, f| {
      let of = |x: f64| f32_t.const_float(x);
      let add = |x: FloatValue<'ctx>, y| e(b.build_float_add(x, y, ""));
      let sub = |x: FloatValue<'ctx>, y| e(b.build_float_sub(x, y, ""));
      let mul = |x: FloatValue<'ctx>, y| e(b.build_float_mul(x, y, ""));

      let x = f.get_nth_param(0).expect("a number").into_float_value();
      let x = e(b.build_float_trunc(x, f32_t, "x"))?;
      // Beyond these it's infinity, and 0. (A NaN stays one.)
      let x = [
        (FloatPredicate::OGT, of(89.0)),
        (FloatPredicate::OLT, of(-104.0)),
      ]
      .into_iter()
      .try_fold(x, |x, (beyond, end)| {
        let is_beyond = e(b.build_float_compare(beyond, x, end, ""))?;
        let x = e(b.build_select(is_beyond, end, x, ""))?;
        Ok::<_, String>(x.into_float_value())
      })?;

      let sum = add(mul(x, of(std::f64::consts::LOG2_E))?, of(WHOLE))?;
      let n = sub(sum, of(WHOLE))?;
      let r = sub(sub(x, mul(n, of(LN_2.0))?)?, mul(n, of(LN_2.1))?)?;
      let mut terms = of(1.0 / 5040.0);
      for below in [720.0, 120.0, 24.0, 6.0, 2.0] {
        terms = add(mul(terms, r)?, of(1.0 / below))?;
      }
      let power = add(of(1.0), add(r, mul(mul(r, r)?, terms)?)?)?;

      // 2^n, as two numbers: it may be less than the smallest that has all of its digits.
      let bits = e(b.build_bit_cast(sum, i32_t, ""))?.into_int_value();
      let zero = i32_t.const_int(u64::from((WHOLE as f32).to_bits()), false);
      let n = e(b.build_int_sub(bits, zero, "n"))?;
      let half = e(b.build_right_shift(n, i32_t.const_int(1, false), true, ""))?;
      let rest = e(b.build_int_sub(n, half, ""))?;
      let two_to = |n: IntValue<'ctx>| -> Result<_, String> {
        let exponent = e(b.build_int_add(n, i32_t.const_int(127, false), ""))?;
        let bits = e(b.build_left_shift(exponent, i32_t.const_int(23, false), ""))?;
        Ok(e(b.build_bit_cast(bits, f32_t, ""))?.into_float_value())
      };
      let all = mul(mul(power, two_to(half)?)?, two_to(rest)?)?;
      let all = e(b.build_float_ext(all, f64_t, ""))?;
      e(b.build_return(Some(&all))).map(|_| ())
    })?;
    let inline = Attribute::get_named_enum_kind_id("alwaysinline");
    let inline = self.context.create_enum_attribute(inline, 0);
    made.add_attribute(AttributeLoc::Function, inline);
    Ok(made)
  }
}
