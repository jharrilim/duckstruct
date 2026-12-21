//! `==` and `+` on arrays and objects, generated into the module as private LLVM functions
//! the first time a kind needs them:
//!
//! - `ds_eq_<kind>(a, b) -> i1`: deep equality. Numbers, booleans and strings as `==` on
//!   them; arrays by length, then element by element; objects field by field; unions by
//!   tag, then the member they hold; boxes by what they hold. Neither value is consumed.
//! - `ds_join_<kind>(a, b) -> array`: a new array of `a`'s elements, then `b`'s (`[1] + [2]`).
//!   Neither array is consumed; counted elements are `dup`ed into the new one. When the
//!   arrays' elements are of different kinds (`[1] + ["a"]`), each element is also put into
//!   the union of both (`ds_convert_<from>_<to>`), as `coerce` does for one value.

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
    let name = format!("ds_eq_{}", self.generator.code(kind));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    if let Kind::Func(_) = kind {
      return Err("LLVM backend: functions can't be compared with `==`".to_string());
    }
    if let Kind::Task(_) = kind {
      return Err(
        "LLVM backend: tasks can't be compared with `==` (compare their values, with `await`)"
          .to_string(),
      );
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
      Kind::Num(t) if t.is_int() => {
        let r = e(b.build_int_compare(
          IntPredicate::EQ,
          a.into_int_value(),
          c.into_int_value(),
          "eq",
        ))?;
        e(b.build_return(Some(&r)))?;
      }
      Kind::Number | Kind::Num(_) => {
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
      Kind::Bytes => {
        let r = e(b.build_call(self.bytes_equal()?, &[a.into(), c.into()], "bytes_eq"))?;
        let ValueKind::Basic(r) = r.try_as_basic_value() else {
          return Err("ds_bytes_eq returned no value".to_string());
        };
        e(b.build_return(Some(&r)))?;
      }
      Kind::Str => {
        let r = super::strings::compare(
          self,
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
      Kind::Boxed(id) => {
        // The struct values they hold equal (the same box always is).
        let inner = self.generator.box_inner(id);
        let inner_ty = self.generator.kind_type(inner, context);
        let (pa, pc) = (a.into_pointer_value(), c.into_pointer_value());
        let same = e(b.build_int_compare(IntPredicate::EQ, pa, pc, "same"))?;
        let (check, done) = (
          context.append_basic_block(f, "check"),
          context.append_basic_block(f, "same"),
        );
        e(b.build_conditional_branch(same, done, check))?;
        b.position_at_end(done);
        e(b.build_return(Some(&yes)))?;
        b.position_at_end(check);
        let x = e(b.build_load(inner_ty, pa, "x"))?;
        let y = e(b.build_load(inner_ty, pc, "y"))?;
        let eq = self.equal(inner)?;
        let r = returned(e(b.build_call(eq, &[x.into(), y.into()], "boxed_eq"))?)?;
        e(b.build_return(Some(&r)))?;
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
      Kind::Map(_) => {
        let r = self.maps_equal(&b, kind, a.into_pointer_value(), c.into_pointer_value())?;
        e(b.build_return(Some(&r)))?;
      }
      // A channel is itself: two are equal when they're the same one.
      Kind::Channel(_) => {
        let r = e(b.build_int_compare(
          IntPredicate::EQ,
          e(b.build_ptr_to_int(a.into_pointer_value(), context.i64_type(), "a"))?,
          e(b.build_ptr_to_int(c.into_pointer_value(), context.i64_type(), "b"))?,
          "same",
        ))?;
        e(b.build_return(Some(&r)))?;
      }
      Kind::Func(_) | Kind::Task(_) => unreachable!("rejected above"),
    }
    Ok(f)
  }

  /// `ds_join_*(a, b) -> array`: `a`'s elements, then `b`'s, in a new array of kind `to`.
  /// When the two arrays and the result are one kind, the elements are copied as they
  /// are; otherwise each is converted into the result's element union.
  pub(crate) fn join_arrays_into(
    &self,
    from_a: Kind,
    from_b: Kind,
    to: Kind,
  ) -> Result<FunctionValue<'ctx>, String> {
    let elem = |k: Kind| match k {
      Kind::Array(id) => self.generator.array_elem(id),
      _ => None,
    };
    // `[]` has no elements to convert: it joins as the result's kind.
    let same = |k: Kind| k == to || elem(k).is_none();
    if same(from_a) && same(from_b) {
      return self.join_arrays(to);
    }
    let name = format!(
      "ds_join_{}_{}_{}",
      self.generator.code(from_a),
      self.generator.code(from_b),
      self.generator.code(to)
    );
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let context = self.context;
    let i64_t = context.i64_type();
    let to_elem = elem(to).ok_or("LLVM backend: joining into an array without elements")?;
    let (ta, tb, tt) = (
      self.generator.kind_type(from_a, context),
      self.generator.kind_type(from_b, context),
      self.generator.kind_type(to, context),
    );
    let f = self
      .module
      .add_function(&name, tt.fn_type(&[ta.into(), tb.into()], false), None);
    f.set_linkage(Linkage::Private);
    let b = context.create_builder();
    b.position_at_end(context.append_basic_block(f, "entry"));
    let (a, c) = (
      f.get_nth_param(0).expect("a").into_struct_value(),
      f.get_nth_param(1).expect("b").into_struct_value(),
    );
    let to_ty = self.generator.kind_type(to_elem, context);
    let size = to_ty.size_of().expect("sized element");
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
    // Each array's elements, from `start` on in the new one: `dup`ed (the new array holds
    // them too) and converted.
    for (arr, arr_kind, start) in [(a, from_a, i64_t.const_zero()), (c, from_b, la)] {
      let Some(from_elem) = elem(arr_kind) else {
        continue;
      };
      let from_ty = self.generator.kind_type(from_elem, context);
      let src = e(b.build_extract_value(arr, 0, "src"))?.into_pointer_value();
      let n = e(b.build_extract_value(arr, 1, "n"))?.into_int_value();
      let dup = self.dup(from_elem)?;
      let convert = (from_elem != to_elem)
        .then(|| self.convert(from_elem, to_elem))
        .transpose()?;
      let before = b.get_insert_block().expect("positioned");
      let (head, body, done) = (
        context.append_basic_block(f, "copy"),
        context.append_basic_block(f, "copy_body"),
        context.append_basic_block(f, "copy_done"),
      );
      e(b.build_unconditional_branch(head))?;
      b.position_at_end(head);
      let i = e(b.build_phi(i64_t, "i"))?;
      i.add_incoming(&[(&i64_t.const_zero(), before)]);
      let iv = i.as_basic_value().into_int_value();
      let more = e(b.build_int_compare(IntPredicate::ULT, iv, n, "more"))?;
      e(b.build_conditional_branch(more, body, done))?;
      b.position_at_end(body);
      let from_slot = unsafe { e(b.build_gep(from_ty, src, &[iv], "from_slot"))? };
      let v = e(b.build_load(from_ty, from_slot, "v"))?;
      if let Some(dup) = dup {
        e(b.build_call(dup, &[v.into()], ""))?;
      }
      let v = match convert {
        Some(convert) => returned(e(b.build_call(convert, &[v.into()], "converted"))?)?,
        None => v,
      };
      let at = e(b.build_int_add(start, iv, "at"))?;
      let to_slot = unsafe { e(b.build_gep(to_ty, data, &[at], "to_slot"))? };
      e(b.build_store(to_slot, v))?;
      let next = e(b.build_int_add(iv, i64_t.const_int(1, false), "next"))?;
      let body_end = b.get_insert_block().expect("positioned");
      i.add_incoming(&[(&next, body_end)]);
      e(b.build_unconditional_branch(head))?;
      b.position_at_end(done);
    }
    let out = e(b.build_insert_value(tt.into_struct_type().get_undef(), data, 0, "out"))?;
    let out = e(b.build_insert_value(out, len, 1, "out"))?.into_struct_value();
    e(b.build_return(Some(&out)))?;
    Ok(f)
  }

  /// `ds_convert_<from>_<to>(v) -> to`: `v` as a value of union `to`, which `from` (a
  /// member, or a smaller union) fits in.
  fn convert(&self, from: Kind, to: Kind) -> Result<FunctionValue<'ctx>, String> {
    let name = format!(
      "ds_convert_{}_{}",
      self.generator.code(from),
      self.generator.code(to)
    );
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let context = self.context;
    let (tf, tt) = (
      self.generator.kind_type(from, context),
      self.generator.kind_type(to, context),
    );
    let f = self
      .module
      .add_function(&name, tt.fn_type(&[tf.into()], false), None);
    f.set_linkage(Linkage::Private);
    let b = context.create_builder();
    b.position_at_end(context.append_basic_block(f, "entry"));
    let v = f.get_nth_param(0).expect("value");
    let to_members = self.generator.members(to);
    let wrap = |b: &inkwell::builder::Builder<'ctx>, kind: Kind, value: BasicValueEnum<'ctx>| {
      let member = to_members
        .iter()
        .position(|k| *k == kind)
        .ok_or_else(|| format!("LLVM backend: {} isn't one of the kinds of {}", kind, to))?;
      let agg: inkwell::values::AggregateValueEnum = tt.into_struct_type().const_zero().into();
      let tag = context.i64_type().const_int(member as u64, false);
      let agg = e(b.build_insert_value(agg, tag, 0, "tag"))?;
      let agg = e(b.build_insert_value(agg, value, member as u32 + 1, "member"))?;
      Ok::<_, String>(agg.into_struct_value())
    };
    match from {
      // A smaller union: re-tag the member it holds.
      Kind::Union(_) => {
        let sv = v.into_struct_value();
        let tag = e(b.build_extract_value(sv, 0, "tag"))?.into_int_value();
        for (i, member) in self.generator.members(from).iter().enumerate() {
          let (this, next) = (
            context.append_basic_block(f, "member"),
            context.append_basic_block(f, "next"),
          );
          let is_this = e(b.build_int_compare(
            IntPredicate::EQ,
            tag,
            context.i64_type().const_int(i as u64, false),
            "is_this",
          ))?;
          e(b.build_conditional_branch(is_this, this, next))?;
          b.position_at_end(this);
          let m = e(b.build_extract_value(sv, i as u32 + 1, "m"))?;
          let out = wrap(&b, *member, m)?;
          e(b.build_return(Some(&out)))?;
          b.position_at_end(next);
        }
        e(b.build_unreachable())?;
      }
      _ => {
        let out = wrap(&b, from, v)?;
        e(b.build_return(Some(&out)))?;
      }
    }
    Ok(f)
  }

  /// `ds_rest_<kind>(arr, from, trailing) -> array`: `arr`'s elements from index `from` up
  /// to `trailing` from the end (none when that leaves none), in a new array; counted
  /// elements are `dup`ed into it.
  pub(crate) fn array_rest(&self, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let name = format!("ds_rest_{}", self.generator.code(kind));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let Kind::Array(arr) = kind else {
      return Err(format!("LLVM backend: the rest of {}", kind));
    };
    let context = self.context;
    let i64_t = context.i64_type();
    let ty = self.generator.kind_type(kind, context);
    let f = self.module.add_function(
      &name,
      ty.fn_type(&[ty.into(), i64_t.into(), i64_t.into()], false),
      None,
    );
    f.set_linkage(Linkage::Private);
    let b = context.create_builder();
    b.position_at_end(context.append_basic_block(f, "entry"));
    let a = f.get_nth_param(0).expect("array").into_struct_value();
    let from = f.get_nth_param(1).expect("from").into_int_value();
    let trailing = f.get_nth_param(2).expect("trailing").into_int_value();
    let Some(elem) = self.generator.array_elem(arr) else {
      // `[]`: nothing to take.
      e(b.build_return(Some(&a)))?;
      return Ok(f);
    };
    let elem_ty = self.generator.kind_type(elem, context);
    let size = elem_ty.size_of().expect("sized element");
    let len = e(b.build_extract_value(a, 1, "len"))?.into_int_value();
    // Up to `trailing` from the end (or the start), from no further than that.
    let short = e(b.build_int_compare(IntPredicate::UGT, trailing, len, "short"))?;
    let back = e(b.build_int_sub(len, trailing, "back"))?;
    let end = e(b.build_select(short, i64_t.const_zero(), back, "end"))?.into_int_value();
    let past = e(b.build_int_compare(IntPredicate::UGT, from, end, "past"))?;
    let from = e(b.build_select(past, end, from, "from"))?.into_int_value();
    let n = e(b.build_int_sub(end, from, "n"))?;
    let bytes = e(b.build_int_mul(n, size, "bytes"))?;
    let alloc = self
      .module
      .get_function(ALLOC_RC)
      .ok_or("the runtime's ds_alloc_rc isn't defined")?;
    let data = returned(e(b.build_call(
      alloc,
      &[bytes.into(), n.into(), n.into()],
      "data",
    ))?)?
    .into_pointer_value();
    let src = e(b.build_extract_value(a, 0, "src"))?.into_pointer_value();
    let start = unsafe { e(b.build_gep(elem_ty, src, &[from], "start"))? };
    e(b.build_memcpy(data, 1, start, 1, bytes))?;
    let out = e(b.build_insert_value(ty.into_struct_type().get_undef(), data, 0, "out"))?;
    let out = e(b.build_insert_value(out, n, 1, "out"))?.into_struct_value();
    // The new array holds its own reference to each counted element.
    if let Some(dup_elements) = self.dup_elements(kind)? {
      e(b.build_call(dup_elements, &[out.into()], ""))?;
    }
    e(b.build_return(Some(&out)))?;
    Ok(f)
  }

  /// `ds_join_<kind>(a, b) -> array`: `a`'s elements, then `b`'s, in a new array.
  pub(crate) fn join_arrays(&self, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let name = format!("ds_join_{}", self.generator.code(kind));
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
