//! `==` and `+` on arrays and objects, generated into the module as private LLVM functions
//! the first time a kind needs them:
//!
//! - `ds_eq_<kind>(a, b) -> i1`: deep equality. Numbers, booleans and strings as `==` on
//!   them; arrays by length, then element by element; objects field by field; unions by
//!   tag, then the member they hold. Neither value is consumed.
//! - `ds_join_<kind>(a, b) -> array`: a new array of `a`'s elements, then `b`'s (`[1] + [2]`).
//!   Neither array is consumed; counted elements are `dup`ed into the new one.

use inkwell::module::Linkage;
use inkwell::types::BasicType;
use inkwell::values::{BasicValueEnum, FunctionValue, IntValue, ValueKind};
use inkwell::{FloatPredicate, IntPredicate};

use super::mir::CmpOp;
use super::rc::Rc;
use super::runtime::ALLOC_RC;
use super::Kind;

fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
  r.map_err(|err| err.to_string())
}

fn returned<'ctx>(
  call: inkwell::values::CallSiteValue<'ctx>,
) -> Result<BasicValueEnum<'ctx>, String> {
  match call.try_as_basic_value() {
    ValueKind::Basic(v) => Ok(v),
    _ => Err("LLVM backend: a call that should return a value didn't".to_string()),
  }
}

impl<'ctx> Rc<'_, 'ctx> {
  /// `ds_eq_<kind>(a, b) -> i1`.
  pub(crate) fn equal(&self, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let name = format!("ds_eq_{}", kind.code());
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    if let Kind::Func(_) = kind {
      return Err("LLVM backend: functions can't be compared with `==`".to_string());
    }
    let context = self.context;
    let ty = self.generator.kind_type(kind, context);
    let bool_t = context.bool_type();
    let f = self
      .module
      .add_function(&name, bool_t.fn_type(&[ty.into(), ty.into()], false), None);
    f.set_linkage(Linkage::Private);
    let b = context.create_builder();
    b.position_at_end(context.append_basic_block(f, "entry"));
    let a = f.get_nth_param(0).expect("a");
    let c = f.get_nth_param(1).expect("b");
    let yes = bool_t.const_int(1, false);
    let no = bool_t.const_zero();

    match kind {
      Kind::Number => {
        let r = e(b.build_float_compare(
          FloatPredicate::OEQ,
          a.into_float_value(),
          c.into_float_value(),
          "eq",
        ))?;
        e(b.build_return(Some(&r)))?;
      }
      Kind::Bool | Kind::Int => {
        let r = e(b.build_int_compare(
          IntPredicate::EQ,
          a.into_int_value(),
          c.into_int_value(),
          "eq",
        ))?;
        e(b.build_return(Some(&r)))?;
      }
      Kind::Str => {
        let r = super::strings::compare(
          context,
          self.module,
          &b,
          CmpOp::Eq,
          a.into_pointer_value(),
          c.into_pointer_value(),
        )?;
        e(b.build_return(Some(&r)))?;
      }
      Kind::Object(shape) => {
        // Every field equal.
        let mut all: IntValue = yes;
        for (i, (_, field_kind)) in self.generator.shape(shape).fields.iter().enumerate() {
          let eq = self.equal(*field_kind)?;
          let x = e(b.build_extract_value(a.into_struct_value(), i as u32, "x"))?;
          let y = e(b.build_extract_value(c.into_struct_value(), i as u32, "y"))?;
          let r = returned(e(b.build_call(eq, &[x.into(), y.into()], "field_eq"))?)?;
          all = e(b.build_and(all, r.into_int_value(), "all"))?;
        }
        e(b.build_return(Some(&all)))?;
      }
      Kind::Union(_) => {
        // The same member, and equal there.
        let (av, cv) = (a.into_struct_value(), c.into_struct_value());
        let ta = e(b.build_extract_value(av, 0, "ta"))?.into_int_value();
        let tc = e(b.build_extract_value(cv, 0, "tc"))?.into_int_value();
        let same = e(b.build_int_compare(IntPredicate::EQ, ta, tc, "same"))?;
        let (check, differ) = (
          context.append_basic_block(f, "check"),
          context.append_basic_block(f, "differ"),
        );
        e(b.build_conditional_branch(same, check, differ))?;
        b.position_at_end(differ);
        e(b.build_return(Some(&no)))?;
        b.position_at_end(check);
        let members = self.generator.members(kind);
        for (i, member) in members.iter().enumerate() {
          let next = context.append_basic_block(f, "next");
          let this = context.append_basic_block(f, "member");
          let is_this = e(b.build_int_compare(
            IntPredicate::EQ,
            ta,
            context.i64_type().const_int(i as u64, false),
            "is_this",
          ))?;
          e(b.build_conditional_branch(is_this, this, next))?;
          b.position_at_end(this);
          let eq = self.equal(*member)?;
          let x = e(b.build_extract_value(av, i as u32 + 1, "x"))?;
          let y = e(b.build_extract_value(cv, i as u32 + 1, "y"))?;
          let r = returned(e(b.build_call(eq, &[x.into(), y.into()], "member_eq"))?)?;
          e(b.build_return(Some(&r)))?;
          b.position_at_end(next);
        }
        e(b.build_return(Some(&no)))?;
      }
      Kind::Array(arr) => {
        // The same length, then each element equal.
        let (av, cv) = (a.into_struct_value(), c.into_struct_value());
        let la = e(b.build_extract_value(av, 1, "la"))?.into_int_value();
        let lc = e(b.build_extract_value(cv, 1, "lc"))?.into_int_value();
        let same_len = e(b.build_int_compare(IntPredicate::EQ, la, lc, "same_len"))?;
        let Some(elem) = self.generator.array_elem(arr) else {
          // No elements to compare (`[]`): equal when both are empty.
          e(b.build_return(Some(&same_len)))?;
          return Ok(f);
        };
        let elem_eq = self.equal(elem)?;
        let elem_ty = self.generator.kind_type(elem, context);
        let da = e(b.build_extract_value(av, 0, "da"))?.into_pointer_value();
        let dc = e(b.build_extract_value(cv, 0, "dc"))?.into_pointer_value();
        let i64_t = context.i64_type();
        let start = b.get_insert_block().expect("positioned");
        let (head, body, differ) = (
          context.append_basic_block(f, "each"),
          context.append_basic_block(f, "each_body"),
          context.append_basic_block(f, "differ"),
        );
        e(b.build_conditional_branch(same_len, head, differ))?;
        b.position_at_end(differ);
        e(b.build_return(Some(&no)))?;
        b.position_at_end(head);
        let i = e(b.build_phi(i64_t, "i"))?;
        i.add_incoming(&[(&i64_t.const_zero(), start)]);
        let iv = i.as_basic_value().into_int_value();
        let more = e(b.build_int_compare(IntPredicate::ULT, iv, la, "more"))?;
        let done = context.append_basic_block(f, "done");
        e(b.build_conditional_branch(more, body, done))?;
        b.position_at_end(done);
        e(b.build_return(Some(&yes)))?;
        b.position_at_end(body);
        let sa = unsafe { e(b.build_gep(elem_ty, da, &[iv], "sa"))? };
        let sc = unsafe { e(b.build_gep(elem_ty, dc, &[iv], "sc"))? };
        let x = e(b.build_load(elem_ty, sa, "x"))?;
        let y = e(b.build_load(elem_ty, sc, "y"))?;
        let r = returned(e(b.build_call(elem_eq, &[x.into(), y.into()], "elem_eq"))?)?;
        let next_i = e(b.build_int_add(iv, i64_t.const_int(1, false), "next_i"))?;
        let body_end = b.get_insert_block().expect("positioned");
        i.add_incoming(&[(&next_i, body_end)]);
        e(b.build_conditional_branch(r.into_int_value(), head, differ))?;
      }
      Kind::Func(_) => unreachable!("rejected above"),
    }
    Ok(f)
  }

  /// `ds_join_<kind>(a, b) -> array`: `a`'s elements, then `b`'s, in a new array.
  pub(crate) fn join_arrays(&self, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let name = format!("ds_join_{}", kind.code());
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let Kind::Array(arr) = kind else {
      return Err(format!("LLVM backend: joining {} as arrays", kind));
    };
    let context = self.context;
    let ty = self.generator.kind_type(kind, context);
    let f = self
      .module
      .add_function(&name, ty.fn_type(&[ty.into(), ty.into()], false), None);
    f.set_linkage(Linkage::Private);
    let b = context.create_builder();
    b.position_at_end(context.append_basic_block(f, "entry"));
    let (a, c) = (
      f.get_nth_param(0).expect("a").into_struct_value(),
      f.get_nth_param(1).expect("b").into_struct_value(),
    );
    let Some(elem) = self.generator.array_elem(arr) else {
      // Nothing in either: an empty array.
      e(b.build_return(Some(&a)))?;
      return Ok(f);
    };
    let elem_ty = self.generator.kind_type(elem, context);
    let size = elem_ty.size_of().expect("sized element");
    let la = e(b.build_extract_value(a, 1, "la"))?.into_int_value();
    let lc = e(b.build_extract_value(c, 1, "lc"))?.into_int_value();
    let len = e(b.build_int_add(la, lc, "len"))?;
    let bytes = e(b.build_int_mul(len, size, "bytes"))?;
    let alloc = self
      .module
      .get_function(ALLOC_RC)
      .ok_or("the runtime's ds_alloc_rc isn't defined")?;
    let data = returned(e(b.build_call(
      alloc,
      &[bytes.into(), len.into(), len.into()],
      "data",
    ))?)?
    .into_pointer_value();
    let da = e(b.build_extract_value(a, 0, "da"))?.into_pointer_value();
    let dc = e(b.build_extract_value(c, 0, "dc"))?.into_pointer_value();
    let a_bytes = e(b.build_int_mul(la, size, "a_bytes"))?;
    let c_bytes = e(b.build_int_mul(lc, size, "c_bytes"))?;
    e(b.build_memcpy(data, 1, da, 1, a_bytes))?;
    let after = unsafe { e(b.build_gep(elem_ty, data, &[la], "after"))? };
    e(b.build_memcpy(after, 1, dc, 1, c_bytes))?;
    let out = e(b.build_insert_value(ty.into_struct_type().get_undef(), data, 0, "out"))?;
    let out = e(b.build_insert_value(out, len, 1, "out"))?.into_struct_value();
    // The new array holds its own reference to each counted element.
    if let Some(dup_elements) = self.dup_elements(kind)? {
      e(b.build_call(dup_elements, &[out.into()], ""))?;
    }
    e(b.build_return(Some(&out)))?;
    Ok(f)
  }
}
