//! Asking for memory before it's read (`xs.__fetch(at, count)`).
//!
//! A processor fetches what comes next where it sees a program go through memory in order. It can't
//! see where one that hops about will be, so that waits at each hop. But the program often knows some
//! hops ahead, and what it asks for arrives while it's at the ones before (docs/design/rows.md).

use inkwell::intrinsics::Intrinsic;
use inkwell::values::FunctionValue;
use inkwell::IntPredicate;

use super::rc::Rc;
use super::string_methods::e;

/// What's fetched at once, on every x86-64 processor and most others.
const LINE: u64 = 64;
/// How much is asked for at most. Past this the processor has seen where it's going.
const MOST: u64 = 512;

impl<'ctx> Rc<'_, 'ctx> {
  /// `ds_fetch(p, bytes)`: asks for the first of the `bytes` at `p`. There's no harm if nothing is
  /// there: such an instruction never fails.
  pub(crate) fn fetch(&self) -> Result<FunctionValue<'ctx>, String> {
    let ptr_t = self.context.ptr_type(Default::default());
    let i64_t = self.context.i64_type();
    let params = [ptr_t.into(), i64_t.into()];
    // (Always true, as every operation has a value.)
    let bool_t = self.context.bool_type();
    self.str_fn("ds_fetch", bool_t.into(), &params, |rc, b, f| {
      let from = f.get_nth_param(0).expect("a pointer").into_pointer_value();
      let bytes = f.get_nth_param(1).expect("a size").into_int_value();
      let entry = b.get_insert_block().expect("in the function");
      let [next, line, done] = rc.blocks(f, ["next", "line", "done"]);
      let most = i64_t.const_int(MOST, false);
      let is_less = e(b.build_int_compare(IntPredicate::ULT, bytes, most, "is_less"))?;
      let end = e(b.build_select(is_less, bytes, most, "end"))?.into_int_value();
      e(b.build_unconditional_branch(next))?;

      b.position_at_end(next);
      let at = e(b.build_phi(i64_t, "at"))?;
      at.add_incoming(&[(&i64_t.const_zero(), entry)]);
      let i = at.as_basic_value().into_int_value();
      let more = e(b.build_int_compare(IntPredicate::ULT, i, end, "more"))?;
      e(b.build_conditional_branch(more, line, done))?;

      b.position_at_end(line);
      let p = unsafe { e(b.build_gep(rc.context.i8_type(), from, &[i], "p"))? };
      let prefetch = Intrinsic::find("llvm.prefetch")
        .and_then(|p| p.get_declaration(rc.module, &[ptr_t.into()]))
        .ok_or("LLVM has no `prefetch`")?;
      // To read, to keep in every cache, and of data.
      let how = [0, 3, 1].map(|x| rc.context.i32_type().const_int(x, false).into());
      e(b.build_call(prefetch, &[p.into(), how[0], how[1], how[2]], ""))?;
      let after = e(b.build_int_nuw_add(i, i64_t.const_int(LINE, false), "after"))?;
      at.add_incoming(&[(&after, line)]);
      e(b.build_unconditional_branch(next))?;

      b.position_at_end(done);
      e(b.build_return(Some(&bool_t.const_int(1, false)))).map(|_| ())
    })
  }
}
