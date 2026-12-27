//! `a.dot(b)`: each element of `a` times the one of `b` at its index, added up.
//!
//! Adding floats in another order rounds them differently, so LLVM can't make one running sum
//! into several, and a program that adds up in one waits for each addition before the next. Here
//! there are several from the start, as many as suit the processor, and those with AVX2 multiply and
//! add with one rounding. So the last digits may be others on another processor, in JavaScript
//! (`values.js`), and where it's worked out when compiling (`array_dot_evaluate`). Those have 16
//! sums, as a processor without AVX2 has.
//!
//! How long each takes, by length, is in docs/design/tensors.md.

use inkwell::intrinsics::Intrinsic;
use inkwell::types::{FloatType, VectorType};
use inkwell::values::{BasicValue, BasicValueEnum, FunctionValue, IntValue, VectorValue};
use inkwell::IntPredicate;

use super::cpu;
use super::mir::Wide;
use super::rc::Rc;
use super::string_methods::{e, returned};
use super::Kind;

/// How many running sums there are on any processor.
const SUMS: u32 = 16;
/// How many registers of them there are on one with more: an addition can start in two each cycle, and
/// takes about four.
const REGISTERS: u32 = 4;
/// From how many elements each is quicker, with asking which processor it is.
const LEAST: [(Wide, u64); 2] = [(Wide::W512, 256), (Wide::W256, 32)];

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
    let name = format!("ds_dot_{}", name);
    // (Smaller floats are worked with as `f32`s and rounded each time, which wider registers don't help.)
    let is_wide = cpu::MAY_HAVE_WIDE && float_t.get_bit_width() >= 32;
    if !is_wide {
      return self.dot_with(&name, float_t, None);
    }
    let (ptr_t, i64_t) = (self.ptr_t(), self.context.i64_type());
    self.str_fn(
      &name,
      float_t.into(),
      &[ptr_t.into(), ptr_t.into(), i64_t.into()],
      |rc, b, f| {
        let args: Vec<_> = f.get_params().into_iter().map(|p| p.into()).collect();
        let n = f.get_nth_param(2).expect("a length").into_int_value();
        let call = |with| -> Result<(), String> {
          let suffix = match with {
            None => "any",
            Some(Wide::W256 | Wide::W256Vnni) => "wide",
            Some(Wide::W512) => "widest",
            Some(Wide::Dot | Wide::I8mm) => {
              return Err("a dot product of floats isn't for bytes".into())
            }
          };
          let dot = rc.dot_with(&format!("{name}.{suffix}"), float_t, with)?;
          let sum = returned(e(b.build_call(dot, &args, "sum"))?)?;
          e(b.build_return(Some(&sum))).map(|_| ())
        };
        for (wide, least) in LEAST {
          let [ask, with, without] = rc.blocks(f, ["ask", "with", "without"]);
          let least = i64_t.const_int(least, false);
          let enough = e(b.build_int_compare(IntPredicate::UGE, n, least, "enough"))?;
          e(b.build_conditional_branch(enough, ask, without))?;
          b.position_at_end(ask);
          let has = cpu::has_wide(rc.context, rc.module, b, wide)?;
          e(b.build_conditional_branch(has, with, without))?;
          b.position_at_end(with);
          call(Some(wide))?;
          b.position_at_end(without);
        }
        call(None)
      },
    )
  }

  /// The same, called `name`, with all that a processor with `wide` has, or with what any has.
  fn dot_with(
    &self,
    name: &str,
    float_t: FloatType<'ctx>,
    wide: Option<Wide>,
  ) -> Result<FunctionValue<'ctx>, String> {
    let ptr_t = self.context.ptr_type(Default::default());
    let i64_t = self.context.i64_type();
    // How many sums, and how many of them are in one register.
    let (sums, lanes) = match wide {
      Some(wide) => {
        let lanes = wide.bits() / float_t.get_bit_width();
        (lanes * REGISTERS, lanes)
      }
      None => (SUMS, SUMS),
    };
    self.str_fn(
      name,
      float_t.into(),
      &[ptr_t.into(), ptr_t.into(), i64_t.into()],
      |rc, b, f| {
        if let Some(wide) = wide {
          cpu::widen_apart(rc.context, f, wide);
        }
        let param = |i| f.get_nth_param(i).expect("three parameters");
        let (a, other) = (param(0).into_pointer_value(), param(1).into_pointer_value());
        let n = param(2).into_int_value();
        // `sum` with the products of the elements from `i`, one or several, of both arrays.
        let added = |sum: BasicValueEnum<'ctx>, i: IntValue<'ctx>| -> Result<_, String> {
          let ty = sum.get_type();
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
          if wide.is_some() {
            let fused = Intrinsic::find("llvm.fma")
              .and_then(|f| f.get_declaration(rc.module, &[ty]))
              .ok_or("LLVM backend: no `llvm.fma`")?;
            return returned(e(b.build_call(
              fused,
              &[x.into(), y.into(), sum.into()],
              "sum",
            ))?);
          }
          Ok::<BasicValueEnum<'ctx>, String>(if ty.is_vector_type() {
            let xy = e(b.build_float_mul(x.into_vector_value(), y.into_vector_value(), "xy"))?;
            e(b.build_float_add(sum.into_vector_value(), xy, "sum"))?.into()
          } else {
            let xy = e(b.build_float_mul(x.into_float_value(), y.into_float_value(), "xy"))?;
            e(b.build_float_add(sum.into_float_value(), xy, "sum"))?.into()
          })
        };
        // `sums` with what's added in each round of as many elements as it has, from `from` to the last whole
        // one, and where that ends.
        let rounds = |sums: BasicValueEnum<'ctx>, from: IntValue<'ctx>, many: u32| {
          let before = b.get_insert_block().expect("in the function");
          let [rounds, round, after] = rc.blocks(f, ["rounds", "round", "after"]);
          let many = i64_t.const_int(u64::from(many), false);
          e(b.build_unconditional_branch(rounds))?;
          b.position_at_end(rounds);
          let i = e(b.build_phi(i64_t, "i"))?;
          let so_far = e(b.build_phi(sums.get_type(), "sums"))?;
          i.add_incoming(&[(&from, before)]);
          so_far.add_incoming(&[(&sums, before)]);
          let at = i.as_basic_value().into_int_value();
          let end = e(b.build_int_nuw_add(at, many, "end"))?;
          let more = e(b.build_int_compare(IntPredicate::ULE, end, n, "more"))?;
          e(b.build_conditional_branch(more, round, after))?;
          b.position_at_end(round);
          let next = added(so_far.as_basic_value(), at)?;
          i.add_incoming(&[(&end, round)]);
          so_far.add_incoming(&[(&next, round)]);
          e(b.build_unconditional_branch(rounds))?;
          b.position_at_end(after);
          Ok::<_, String>((so_far.as_basic_value(), at))
        };
        // Some of what's in a vector.
        let part = |of: VectorValue<'ctx>, from: u32, many: u32| {
          let which: Vec<_> = (from..from + many)
            .map(|i| rc.context.i32_type().const_int(u64::from(i), false))
            .collect();
          let undef = of.get_type().get_undef();
          e(b.build_shuffle_vector(of, undef, VectorType::const_vector(&which), "part"))
        };
        // The upper half of the sums added to the lower, until there are `until`.
        let halved =
          |mut left: VectorValue<'ctx>, until: u32| -> Result<VectorValue<'ctx>, String> {
            while left.get_type().get_size() > until {
              let half = left.get_type().get_size() / 2;
              left = e(b.build_float_add(part(left, 0, half)?, part(left, half, half)?, "halved"))?;
            }
            Ok(left)
          };

        let none = float_t.vec_type(sums).const_zero();
        let (all, at) = rounds(none.into(), i64_t.const_zero(), sums)?;
        // A register at a time of what's left, added to the first. (There's nothing for it to do where all the
        // sums are one.)
        let (first, at) = if lanes < sums {
          rounds(halved(all.into_vector_value(), lanes)?.into(), at, lanes)?
        } else {
          (all, at)
        };
        let one = halved(first.into_vector_value(), 1)?;
        let first = rc.context.i32_type().const_zero();
        let one = e(b.build_extract_element(one, first, "sum"))?;
        // And what's left of that, one at a time.
        let (sum, _) = rounds(one, at, 1)?;
        e(b.build_return(Some(&sum))).map(|_| ())
      },
    )
  }
}
