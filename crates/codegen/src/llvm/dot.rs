//! `a.dot(b)`: each element of `a` times the one of `b` at its index, added up.
//!
//! Adding floats in another order rounds them differently, so LLVM can't make one running sum
//! into several, and a program that adds up in one waits for each addition before the next. Here
//! there are 16 from the start, in a set order that's part of what `dot` promises: the result is
//! the same on every processor, in JavaScript (`values.js`), and worked out when compiling
//! (`array_dot_evaluate`).
//!
//! 16 `f32`s are four of the registers every x86-64 processor has. That's as many additions as one
//! does at a time where each takes four cycles, and there's little to gain from 32
//! (docs/design/vector-db.md).

use inkwell::types::VectorType;
use inkwell::values::{BasicValue, BasicValueEnum, FunctionValue, VectorValue};
use inkwell::IntPredicate;

use super::rc::Rc;
use super::string_methods::e;
use super::Kind;

/// How many running sums there are.
const SUMS: u32 = 16;

impl<'ctx> Rc<'_, 'ctx> {
  /// `ds_dot_<kind>(a, b, n)`: of the `n` floats, `elem`s, that are at `a` and at `b`.
  pub(crate) fn array_dot(&self, elem: Kind) -> Result<FunctionValue<'ctx>, String> {
    let (name, float_t) = match elem {
      Kind::Number => ("f64", self.context.f64_type()),
      Kind::Num(t) if t.is_float() => (
        t.name(),
        self
          .generator
          .kind_type(elem, self.context)
          .into_float_type(),
      ),
      other => return Err(format!("MIR: a dot product of {}s", other)),
    };
    let ptr_t = self.context.ptr_type(Default::default());
    let i64_t = self.context.i64_type();
    let sums_t = float_t.vec_type(SUMS);
    self.str_fn(
      &format!("ds_dot_{}", name),
      float_t.into(),
      &[ptr_t.into(), ptr_t.into(), i64_t.into()],
      |rc, b, f| {
        let param = |i| f.get_nth_param(i).expect("three parameters");
        let (a, other) = (param(0).into_pointer_value(), param(1).into_pointer_value());
        let n = param(2).into_int_value();
        // The elements from `i`, one or 16, of both arrays, multiplied.
        let product = |ty: inkwell::types::BasicTypeEnum<'ctx>, i| -> Result<_, String> {
          let mut both = [a, other].into_iter().map(|data| {
            let at = unsafe { e(b.build_gep(float_t, data, &[i], "at"))? };
            let x = e(b.build_load(ty, at, "x"))?;
            // (Only an element's own alignment is sure.)
            let load = x.as_instruction_value().expect("a load is an instruction");
            let bytes = float_t.get_bit_width() / 8;
            load.set_alignment(bytes).map_err(|e| e.to_string())?;
            Ok::<BasicValueEnum<'ctx>, String>(x)
          });
          let (x, y) = (both.next().expect("two")?, both.next().expect("two")?);
          Ok((x, y))
        };
        let entry = b.get_insert_block().expect("in the function");
        let [rounds, round, halves, rest, one, done] =
          rc.blocks(f, ["rounds", "round", "halves", "rest", "one", "done"]);
        let whole = e(b.build_and(n, i64_t.const_int(!(SUMS as u64 - 1), false), "whole"))?;
        e(b.build_unconditional_branch(rounds))?;

        // 16 at a time, as long as there are.
        b.position_at_end(rounds);
        let i = e(b.build_phi(i64_t, "i"))?;
        let sums = e(b.build_phi(sums_t, "sums"))?;
        i.add_incoming(&[(&i64_t.const_zero(), entry)]);
        sums.add_incoming(&[(&sums_t.const_zero(), entry)]);
        let at = i.as_basic_value().into_int_value();
        let so_far = sums.as_basic_value().into_vector_value();
        let more = e(b.build_int_compare(IntPredicate::ULT, at, whole, "more"))?;
        e(b.build_conditional_branch(more, round, halves))?;
        b.position_at_end(round);
        let (x, y) = product(sums_t.into(), at)?;
        let xy = e(b.build_float_mul(x.into_vector_value(), y.into_vector_value(), "xy"))?;
        let next = e(b.build_float_add(so_far, xy, "next"))?;
        let next_i = e(b.build_int_nuw_add(at, i64_t.const_int(SUMS as u64, false), "next_i"))?;
        i.add_incoming(&[(&next_i, round)]);
        sums.add_incoming(&[(&next, round)]);
        e(b.build_unconditional_branch(rounds))?;

        // The upper half of the sums added to the lower, until there's one.
        b.position_at_end(halves);
        let mut left = so_far;
        let mut half = SUMS / 2;
        while half > 0 {
          let part = |from: u32| -> Result<VectorValue<'ctx>, String> {
            let which: Vec<_> = (from..from + half)
              .map(|i| rc.context.i32_type().const_int(i as u64, false))
              .collect();
            let undef = left.get_type().get_undef();
            e(b.build_shuffle_vector(left, undef, VectorType::const_vector(&which), "half"))
          };
          let (lower, upper) = (part(0)?, part(half)?);
          left = e(b.build_float_add(lower, upper, "halved"))?;
          half /= 2;
        }
        let first = rc.context.i32_type().const_zero();
        let of_rounds = e(b.build_extract_element(left, first, "sum"))?.into_float_value();
        e(b.build_unconditional_branch(rest))?;

        // And what's left over.
        b.position_at_end(rest);
        let i = e(b.build_phi(i64_t, "i"))?;
        let sum = e(b.build_phi(float_t, "sum"))?;
        i.add_incoming(&[(&whole, halves)]);
        sum.add_incoming(&[(&of_rounds, halves)]);
        let at = i.as_basic_value().into_int_value();
        let so_far = sum.as_basic_value().into_float_value();
        let more = e(b.build_int_compare(IntPredicate::ULT, at, n, "more"))?;
        e(b.build_conditional_branch(more, one, done))?;
        b.position_at_end(one);
        let (x, y) = product(float_t.into(), at)?;
        let xy = e(b.build_float_mul(x.into_float_value(), y.into_float_value(), "xy"))?;
        let next = e(b.build_float_add(so_far, xy, "next"))?;
        let next_i = e(b.build_int_nuw_add(at, i64_t.const_int(1, false), "next_i"))?;
        i.add_incoming(&[(&next_i, one)]);
        sum.add_incoming(&[(&next, one)]);
        e(b.build_unconditional_branch(rest))?;
        b.position_at_end(done);
        e(b.build_return(Some(&so_far))).map(|_| ())
      },
    )
  }
}
