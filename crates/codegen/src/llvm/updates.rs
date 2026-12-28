//! `.push`, `.set` and string `+`, updating in place when they can (stage 5 of
//! docs/design/memory-management.md, and docs/design/array-set.md).
//!
//! They consume their receiver (the array, the left string). When its count is 1, nothing
//! else can see it, so the update happens in its own block: written in place if there's
//! room, otherwise after growing the block to double its capacity (`ds_realloc`, which
//! may move it). When it's shared (or a static literal, or null), the result is a copy,
//! and the receiver's reference is given up (`drop`: others held it, but a thread may have let
//! go meanwhile). Either way the old value isn't seen again, so duckstruct's immutable
//! semantics hold.

use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::builder::Builder;
use inkwell::module::Linkage;
use inkwell::types::{BasicType, BasicTypeEnum};
use inkwell::values::{BasicValueEnum, FunctionValue, IntValue, PointerValue, ValueKind};
use inkwell::{AddressSpace, IntPredicate};

use super::rc::Rc;
use super::runtime::{ALLOC_RC, HEADER_BYTES, REALLOC};
use super::Kind;

fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
  r.map_err(|err| err.to_string())
}

/// A new `[]` gets room for this many elements on its first push.
const FIRST_CAPACITY: u64 = 4;
/// The most elements room is made for at once (a million million).
const MOST_RESERVED: u64 = 1 << 40;

impl<'ctx> Rc<'_, 'ctx> {
  /// `ds_push_{code}(array, value) -> array`, for arrays of kind `result` (the kind after
  /// the push). Consumes both.
  ///
  /// In an optimized build this only writes the value where nothing else holds the array and
  /// there's room, and leaves the rest to `push_any`: it's then small enough for LLVM to put
  /// in the loops that push. (In another build that'd only be one more call.)
  pub(crate) fn push(&self, result: Kind) -> Result<FunctionValue<'ctx>, String> {
    let any = self.push_any(result)?;
    if self.generator.opt_level == crate::OptLevel::None {
      return Ok(any);
    }
    let name = format!("ds_push_{}", self.generator.code(result));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let noinline = Attribute::get_named_enum_kind_id("noinline");
    any.add_attribute(
      AttributeLoc::Function,
      self.context.create_enum_attribute(noinline, 0),
    );
    let one = self.context.i64_type().const_int(1, false);
    let f = self.module.add_function(&name, any.get_type(), None);
    f.set_linkage(Linkage::Private);
    let b = self.context.create_builder();
    let [entry, check, unique, write, rest] =
      self.blocks(f, ["entry", "check", "unique", "write", "rest"]);
    b.position_at_end(entry);
    let xs = f.get_nth_param(0).expect("array");
    let v = f.get_nth_param(1).expect("value");
    let data = e(b.build_extract_value(xs.into_struct_value(), 0, "data"))?.into_pointer_value();
    let len = e(b.build_extract_value(xs.into_struct_value(), 1, "len"))?.into_int_value();
    let is_null = e(b.build_is_null(data, "is_null"))?;
    e(b.build_conditional_branch(is_null, rest, check))?;
    b.position_at_end(check);
    let is_unique = self.is_unique(&b, data)?;
    e(b.build_conditional_branch(is_unique, unique, rest))?;
    b.position_at_end(unique);
    let capacity = self.header_field(&b, data, 2)?;
    let has_room = e(b.build_int_compare(IntPredicate::ULT, len, capacity, "has_room"))?;
    e(b.build_conditional_branch(has_room, write, rest))?;
    b.position_at_end(write);
    self.store_element(&b, v.get_type(), data, len, v)?;
    let new_len = e(b.build_int_add(len, one, "new_len"))?;
    e(b.build_store(self.header_ptr(&b, data, 1)?, new_len))?;
    self.return_array(&b, data, new_len)?;
    b.position_at_end(rest);
    let ValueKind::Basic(pushed) =
      e(b.build_call(any, &[xs.into(), v.into()], "pushed"))?.try_as_basic_value()
    else {
      return Err("LLVM backend: `.push` returned no value".to_string());
    };
    e(b.build_return(Some(&pushed)))?;
    Ok(f)
  }

  /// `ds_set_{code}(array, index, value) -> array`: the array with another element at an index
  /// that's in it. Consumes the array and the value, and lets go of the element that was there.
  /// When it's `sure` that nothing else holds the array (`ds_put_{code}`), that isn't asked.
  ///
  /// `given` is the kind of the value: the elements', or for an array of numbers a vector of such, which goes in
  /// place of as many (`ds_set_{code}_{code}`).
  pub(crate) fn set(
    &self,
    kind: Kind,
    given: Kind,
    sure: bool,
  ) -> Result<FunctionValue<'ctx>, String> {
    if kind == Kind::Bytes {
      return self.set_bytes(given, sure);
    }
    let elem = self.element_of(kind)?;
    let several = matches!(given, Kind::Vector(..)) && given != elem;
    let name = format!(
      "ds_{}_{}{}",
      if sure { "put" } else { "set" },
      self.generator.code(kind),
      match several {
        true => format!("_{}", self.generator.code(given)),
        false => String::new(),
      }
    );
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let arr_ty = super::array::array_type(self.context);
    let elem_ty = self.generator.kind_type(elem, self.context);
    let given_ty = match several {
      true => self.generator.kind_type(given, self.context),
      false => elem_ty,
    };
    let own = if sure {
      None
    } else {
      Some(self.own_if(kind, true)?)
    };
    let index_ty = self.context.i64_type();
    let f = self.module.add_function(
      &name,
      arr_ty.fn_type(&[arr_ty.into(), index_ty.into(), given_ty.into()], false),
      None,
    );
    f.set_linkage(Linkage::Private);
    let b = self.context.create_builder();
    b.position_at_end(self.context.append_basic_block(f, "entry"));
    let mut xs = f.get_nth_param(0).expect("array");
    let i = f.get_nth_param(1).expect("index").into_int_value();
    let v = f.get_nth_param(2).expect("value");
    if let Some(own) = own {
      let yes = self.context.bool_type().const_int(1, false);
      let ValueKind::Basic(owned) =
        e(b.build_call(own, &[xs.into(), yes.into()], "own"))?.try_as_basic_value()
      else {
        return Err("LLVM backend: owning an array gave no value".to_string());
      };
      xs = owned;
    }
    let data = e(b.build_extract_value(xs.into_struct_value(), 0, "data"))?.into_pointer_value();
    // (Let go of once it's replaced: that may run anything that's freed with it.)
    let old = match self.drop(elem)? {
      Some(drop) => {
        let slot = unsafe { e(b.build_gep(elem_ty, data, &[i], "slot"))? };
        Some((drop, e(b.build_load(elem_ty, slot, "old"))?))
      }
      None => None,
    };
    self.store_element(&b, elem_ty, data, i, v)?;
    if let Some((drop, old)) = old {
      e(b.build_call(drop, &[old.into()], ""))?;
    }
    e(b.build_return(Some(&xs)))?;
    Ok(f)
  }

  /// `ds_set_{code}_{code}(bytes, index, vector) -> bytes`: `set`, of bytes and a vector of `u8`s.
  fn set_bytes(&self, given: Kind, sure: bool) -> Result<FunctionValue<'ctx>, String> {
    let name = format!(
      "ds_{}_{}_{}",
      if sure { "put" } else { "set" },
      self.generator.code(Kind::Bytes),
      self.generator.code(given)
    );
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let own = if sure { None } else { Some(self.own_bytes()?) };
    let ptr_t = self.context.ptr_type(AddressSpace::default());
    let index_ty = self.context.i64_type();
    let given_ty = self.generator.kind_type(given, self.context);
    let f = self.module.add_function(
      &name,
      ptr_t.fn_type(&[ptr_t.into(), index_ty.into(), given_ty.into()], false),
      None,
    );
    f.set_linkage(Linkage::Private);
    let b = self.context.create_builder();
    b.position_at_end(self.context.append_basic_block(f, "entry"));
    let mut data = f.get_nth_param(0).expect("bytes").into_pointer_value();
    let i = f.get_nth_param(1).expect("index").into_int_value();
    let v = f.get_nth_param(2).expect("vector");
    if let Some(own) = own {
      let ValueKind::Basic(owned) =
        e(b.build_call(own, &[data.into()], "own"))?.try_as_basic_value()
      else {
        return Err("LLVM backend: owning bytes gave no value".to_string());
      };
      data = owned.into_pointer_value();
    }
    self.store_element(&b, self.context.i8_type().into(), data, i, v)?;
    e(b.build_return(Some(&data)))?;
    Ok(f)
  }

  /// `ds_own_y(bytes) -> bytes`: the bytes held by nothing else, which is a copy when something does hold them.
  /// Consumes them. (They aren't empty, so there's a block.)
  fn own_bytes(&self) -> Result<FunctionValue<'ctx>, String> {
    let name = format!("ds_own_{}", self.generator.code(Kind::Bytes));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let i64_t = self.context.i64_type();
    let ptr_t = self.context.ptr_type(AddressSpace::default());
    let f = self
      .module
      .add_function(&name, ptr_t.fn_type(&[ptr_t.into()], false), None);
    f.set_linkage(Linkage::Private);
    let b = self.context.create_builder();
    let [entry, shared, done] = self.blocks(f, ["entry", "shared", "done"]);
    b.position_at_end(entry);
    let data = f.get_nth_param(0).expect("bytes").into_pointer_value();
    let is_unique = self.is_unique(&b, data)?;
    e(b.build_conditional_branch(is_unique, done, shared))?;
    b.position_at_end(shared);
    let len = self.header_field(&b, data, 1)?;
    // With the NUL after them.
    let one = i64_t.const_int(1, false);
    let size = e(b.build_int_add(len, one, "bytes"))?;
    let alloc_rc = self
      .module
      .get_function(ALLOC_RC)
      .ok_or_else(|| "LLVM module is missing the runtime's ds_alloc_rc".to_string())?;
    let site = e(b.build_call(alloc_rc, &[size.into(), len.into(), len.into()], "buffer"))?;
    let ValueKind::Basic(buffer) = site.try_as_basic_value() else {
      return Err("ds_alloc_rc returned no value".to_string());
    };
    e(b.build_memcpy(buffer.into_pointer_value(), 1, data, 1, size))?;
    let drop = self.drop(Kind::Bytes)?.expect("bytes are counted");
    e(b.build_call(drop, &[data.into()], ""))?;
    e(b.build_return(Some(&buffer)))?;
    b.position_at_end(done);
    e(b.build_return(Some(&data)))?;
    Ok(f)
  }

  /// `ds_lone_{code}(array) -> boolean`: whether nothing else holds it. (No to an empty one with no block.)
  pub(crate) fn lone(&self, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let name = format!("ds_lone_{}", self.generator.code(kind));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let arr_ty = super::array::array_type(self.context);
    let bool_t = self.context.bool_type();
    let f = self
      .module
      .add_function(&name, bool_t.fn_type(&[arr_ty.into()], false), None);
    f.set_linkage(Linkage::Private);
    let b = self.context.create_builder();
    let [entry, check, none] = self.blocks(f, ["entry", "check", "none"]);
    b.position_at_end(entry);
    let xs = f.get_nth_param(0).expect("array").into_struct_value();
    let data = e(b.build_extract_value(xs, 0, "data"))?.into_pointer_value();
    let is_null = e(b.build_is_null(data, "is_null"))?;
    e(b.build_conditional_branch(is_null, none, check))?;
    b.position_at_end(check);
    let is_unique = self.is_unique(&b, data)?;
    e(b.build_return(Some(&is_unique)))?;
    b.position_at_end(none);
    e(b.build_return(Some(&bool_t.const_zero())))?;
    Ok(f)
  }

  /// `ds_own_{code}(array, wanted) -> array`: if `wanted` is `is`, the array held by nothing else,
  /// which is a copy when something does hold it. Consumes the array. (For the other `is`, it's
  /// `ds_own_not_{code}`.)
  pub(crate) fn own_if(&self, kind: Kind, is: bool) -> Result<FunctionValue<'ctx>, String> {
    let name = format!(
      "ds_own_{}{}",
      if is { "" } else { "not_" },
      self.generator.code(kind)
    );
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let copy = self.copy_array(kind)?;
    let arr_ty = super::array::array_type(self.context);
    let bool_t = self.context.bool_type();
    let f = self.module.add_function(
      &name,
      arr_ty.fn_type(&[arr_ty.into(), bool_t.into()], false),
      None,
    );
    f.set_linkage(Linkage::Private);
    let b = self.context.create_builder();
    let [entry, wanted, check, shared, done] =
      self.blocks(f, ["entry", "wanted", "check", "shared", "done"]);
    b.position_at_end(entry);
    let xs = f.get_nth_param(0).expect("array");
    let cond = f.get_nth_param(1).expect("wanted").into_int_value();
    let (yes, no) = if is { (wanted, done) } else { (done, wanted) };
    e(b.build_conditional_branch(cond, yes, no))?;
    b.position_at_end(wanted);
    let data = e(b.build_extract_value(xs.into_struct_value(), 0, "data"))?.into_pointer_value();
    let is_null = e(b.build_is_null(data, "is_null"))?;
    e(b.build_conditional_branch(is_null, done, check))?;
    b.position_at_end(check);
    let is_unique = self.is_unique(&b, data)?;
    e(b.build_conditional_branch(is_unique, done, shared))?;
    b.position_at_end(shared);
    let ValueKind::Basic(copied) =
      e(b.build_call(copy, &[xs.into()], "copied"))?.try_as_basic_value()
    else {
      return Err("LLVM backend: copying an array gave no value".to_string());
    };
    e(b.build_return(Some(&copied)))?;
    b.position_at_end(done);
    e(b.build_return(Some(&xs)))?;
    Ok(f)
  }

  /// `ds_copy_{code}(array) -> array`: a copy with the elements, which gain an owner. Consumes the
  /// array, which something else holds too. Out of the way of the loops that ask for one.
  fn copy_array(&self, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let elem = self.element_of(kind)?;
    let name = format!("ds_copy_{}", self.generator.code(kind));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let arr_ty = super::array::array_type(self.context);
    let f = self
      .module
      .add_function(&name, arr_ty.fn_type(&[arr_ty.into()], false), None);
    f.set_linkage(Linkage::Private);
    for attribute in ["noinline", "cold"] {
      let id = Attribute::get_named_enum_kind_id(attribute);
      f.add_attribute(
        AttributeLoc::Function,
        self.context.create_enum_attribute(id, 0),
      );
    }
    let b = self.context.create_builder();
    b.position_at_end(self.context.append_basic_block(f, "entry"));
    let xs = f.get_nth_param(0).expect("array").into_struct_value();
    let data = e(b.build_extract_value(xs, 0, "data"))?.into_pointer_value();
    let len = e(b.build_extract_value(xs, 1, "len"))?.into_int_value();
    let size = self.elem_size(&b, self.generator.kind_type(elem, self.context))?;
    let buffer = self.alloc_rc(&b, size, len, len)?;
    let bytes = e(b.build_int_mul(len, size, "bytes"))?;
    e(b.build_memcpy(buffer, 1, data, 1, bytes))?;
    if let Some(dup_elements) = self.dup_elements(kind)? {
      e(b.build_call(dup_elements, &[xs.into()], ""))?;
    }
    let drop = self.drop(kind)?.expect("arrays are counted");
    e(b.build_call(drop, &[xs.into()], ""))?;
    self.return_array(&b, buffer, len)?;
    Ok(f)
  }

  /// The kind of the elements of the arrays of `kind`.
  fn element_of(&self, kind: Kind) -> Result<Kind, String> {
    match kind {
      Kind::Array(arr) => self.generator.array_elem(arr),
      _ => None,
    }
    .ok_or_else(|| format!("LLVM backend: replacing an element of {}", kind))
  }

  /// `ds_push_any_{code}`: `push`, whether or not the array can be written in place.
  fn push_any(&self, result: Kind) -> Result<FunctionValue<'ctx>, String> {
    let Kind::Array(arr) = result else {
      return Err(format!(
        "LLVM backend: `.push` makes {}, not an array",
        result
      ));
    };
    let elem = self
      .generator
      .array_elem(arr)
      .ok_or_else(|| "LLVM backend: `.push` result without an element kind".to_string())?;
    let name = format!("ds_push_any_{}", self.generator.code(result));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let (context, i64_t) = (self.context, self.context.i64_type());
    let arr_ty = super::array::array_type(context);
    let elem_ty = self.generator.kind_type(elem, context);
    let f = self.module.add_function(
      &name,
      arr_ty.fn_type(&[arr_ty.into(), elem_ty.into()], false),
      None,
    );
    f.set_linkage(Linkage::Private);
    let b = context.create_builder();
    let block = |n: &str| context.append_basic_block(f, n);
    let (entry, check, unique, grow, write, fresh, shared) = (
      block("entry"),
      block("check"),
      block("unique"),
      block("grow"),
      block("write"),
      block("fresh"),
      block("shared"),
    );

    b.position_at_end(entry);
    let xs = f.get_nth_param(0).expect("array").into_struct_value();
    let v = f.get_nth_param(1).expect("value");
    let data = e(b.build_extract_value(xs, 0, "data"))?.into_pointer_value();
    let len = e(b.build_extract_value(xs, 1, "len"))?.into_int_value();
    let one = i64_t.const_int(1, false);
    let new_len = e(b.build_int_add(len, one, "new_len"))?;
    let size = self.elem_size(&b, elem_ty)?;
    let is_null = e(b.build_is_null(data, "is_null"))?;
    e(b.build_conditional_branch(is_null, fresh, check))?;

    // Unique: in place, growing first if it's full.
    b.position_at_end(check);
    let is_unique = self.is_unique(&b, data)?;
    e(b.build_conditional_branch(is_unique, unique, shared))?;
    b.position_at_end(unique);
    let capacity = self.header_field(&b, data, 2)?;
    let has_room = e(b.build_int_compare(IntPredicate::ULT, len, capacity, "has_room"))?;
    e(b.build_conditional_branch(has_room, write, grow))?;
    b.position_at_end(grow);
    // Twice the room, and at least 4: a unique buffer can have room for none (an empty
    // array widened from `[]`), which doubling would leave with none.
    let doubled = e(b.build_int_mul(capacity, i64_t.const_int(2, false), "doubled"))?;
    let four = i64_t.const_int(4, false);
    let small = e(b.build_int_compare(IntPredicate::ULT, doubled, four, "small"))?;
    let doubled = e(b.build_select(small, four, doubled, "new_capacity"))?.into_int_value();
    let grown = self.grow(&b, data, size, capacity, doubled)?;
    e(b.build_unconditional_branch(write))?;
    b.position_at_end(write);
    let at = e(b.build_phi(data.get_type(), "at"))?;
    at.add_incoming(&[(&data, unique), (&grown, grow)]);
    let at = at.as_basic_value().into_pointer_value();
    self.store_element(&b, elem_ty, at, len, v)?;
    e(b.build_store(self.header_ptr(&b, at, 1)?, new_len))?;
    self.return_array(&b, at, new_len)?;

    // `[]`: a new buffer.
    b.position_at_end(fresh);
    let first = i64_t.const_int(FIRST_CAPACITY, false);
    let buffer = self.alloc_rc(&b, size, first, one)?;
    self.store_element(&b, elem_ty, buffer, len, v)?;
    self.return_array(&b, buffer, new_len)?;

    // Shared: a copy with the elements (which gain an owner), then give up this
    // reference to the old buffer.
    b.position_at_end(shared);
    let buffer = self.alloc_rc(&b, size, new_len, new_len)?;
    let bytes = e(b.build_int_mul(len, size, "bytes"))?;
    e(b.build_memcpy(buffer, 1, data, 1, bytes))?;
    if let Some(dup_elements) = self.dup_elements(result)? {
      e(b.build_call(dup_elements, &[xs.into()], ""))?;
    }
    let drop = self.drop(result)?.expect("arrays are counted");
    e(b.build_call(drop, &[xs.into()], ""))?;
    self.store_element(&b, elem_ty, buffer, len, v)?;
    self.return_array(&b, buffer, new_len)?;
    Ok(f)
  }

  /// `ds_reserve_{code}(length) -> array`: a new array of kind `result` with exactly this
  /// many elements, for a loop to write one after another (`Op::ArrayInit`), with no check
  /// of whether there's room. `[]` if there are none (or less).
  ///
  /// Its header says how many are written, where they're counted: the array may be released
  /// partway (a `?` in the loop's body), and that's how many are dropped (see
  /// `set_written`). Otherwise nothing is done to the elements then, and it says how many
  /// there will be, so that writing one is a store and no more.
  pub(crate) fn reserve(&self, result: Kind) -> Result<FunctionValue<'ctx>, String> {
    let Kind::Array(arr) = result else {
      return Err(format!(
        "LLVM backend: a loop makes {}, not an array",
        result
      ));
    };
    let name = format!("ds_reserve_{}", self.generator.code(result));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let (context, i64_t) = (self.context, self.context.i64_type());
    let arr_ty = super::array::array_type(context);
    let f = self
      .module
      .add_function(&name, arr_ty.fn_type(&[i64_t.into()], false), None);
    f.set_linkage(Linkage::Private);
    let b = context.create_builder();
    let (entry, some, none) = (
      context.append_basic_block(f, "entry"),
      context.append_basic_block(f, "some"),
      context.append_basic_block(f, "none"),
    );
    b.position_at_end(entry);
    let len = f.get_nth_param(0).expect("length").into_int_value();
    let any = e(b.build_int_compare(IntPredicate::SGT, len, i64_t.const_zero(), "any"))?;
    e(b.build_conditional_branch(any, some, none))?;
    b.position_at_end(some);
    match self.generator.array_elem(arr) {
      Some(elem) => {
        let size = self.elem_size(&b, self.generator.kind_type(elem, context))?;
        // More than any memory holds: kept from overflowing to a small number of bytes.
        let most = i64_t.const_int(MOST_RESERVED, false);
        let too_many = e(b.build_int_compare(IntPredicate::SGT, len, most, "too_many"))?;
        let room = e(b.build_select(too_many, most, len, "room"))?.into_int_value();
        let written = if self.generator.is_counted(elem) {
          i64_t.const_zero()
        } else {
          len
        };
        let data = self.alloc_rc(&b, size, room, written)?;
        self.return_array(&b, data, len)?;
      }
      // The loop's body never gives an element.
      None => e(b.build_return(Some(&arr_ty.const_zero()))).map(|_| ())?,
    }
    b.position_at_end(none);
    e(b.build_return(Some(&arr_ty.const_zero())))?;
    Ok(f)
  }

  /// Say in the header of a reserved array that its elements up to the one at `index` are
  /// written.
  pub(crate) fn set_written(
    &self,
    b: &Builder<'ctx>,
    data: PointerValue<'ctx>,
    index: IntValue<'ctx>,
  ) -> Result<(), String> {
    let one = self.context.i64_type().const_int(1, false);
    let written = e(b.build_int_add(index, one, "written"))?;
    e(b.build_store(self.header_ptr(b, data, 1)?, written)).map(|_| ())
  }

  /// `ds_concat(left, right) -> string`: consumes `left`, reads `right`. (The ownership
  /// pass never passes the same unique string as both.)
  pub(crate) fn concat(&self) -> Result<FunctionValue<'ctx>, String> {
    let name = "ds_concat";
    if let Some(f) = self.module.get_function(name) {
      return Ok(f);
    }
    let (context, i64_t) = (self.context, self.context.i64_type());
    let ptr_t = context.ptr_type(AddressSpace::default());
    let f = self.module.add_function(
      name,
      ptr_t.fn_type(&[ptr_t.into(), ptr_t.into()], false),
      None,
    );
    f.set_linkage(Linkage::Private);
    let b = context.create_builder();
    let block = |n: &str| context.append_basic_block(f, n);
    let (entry, check, unique, grow, write, copy) = (
      block("entry"),
      block("check"),
      block("unique"),
      block("grow"),
      block("write"),
      block("copy"),
    );

    b.position_at_end(entry);
    let left = f.get_nth_param(0).expect("left").into_pointer_value();
    let right = f.get_nth_param(1).expect("right").into_pointer_value();
    let str_len = self.str_len()?;
    let call_len = |p: PointerValue<'ctx>| -> Result<IntValue<'ctx>, String> {
      let site = e(b.build_call(str_len, &[p.into()], "len"))?;
      match site.try_as_basic_value() {
        ValueKind::Basic(v) => Ok(v.into_int_value()),
        _ => Err("ds_str_len returned no value".to_string()),
      }
    };
    let left_len = call_len(left)?;
    let right_len = call_len(right)?;
    let total = e(b.build_int_add(left_len, right_len, "total"))?;
    let one = i64_t.const_int(1, false);
    let is_null = e(b.build_is_null(left, "is_null"))?;
    e(b.build_conditional_branch(is_null, copy, check))?;

    // Unique: append in place, growing first if it doesn't fit. (A static literal's count
    // is never 1.)
    b.position_at_end(check);
    let is_unique = self.is_unique(&b, left)?;
    e(b.build_conditional_branch(is_unique, unique, copy))?;
    b.position_at_end(unique);
    let capacity = self.header_field(&b, left, 2)?;
    let fits = e(b.build_int_compare(IntPredicate::ULE, total, capacity, "fits"))?;
    e(b.build_conditional_branch(fits, write, grow))?;
    b.position_at_end(grow);
    let doubled = e(b.build_int_mul(capacity, i64_t.const_int(2, false), "doubled"))?;
    let enough = e(b.build_int_compare(IntPredicate::UGE, doubled, total, "enough"))?;
    let new_capacity = e(b.build_select(enough, doubled, total, "new_capacity"))?.into_int_value();
    // Capacities count characters; the block also holds the NUL.
    let grown = self.grow_bytes(
      &b,
      left,
      e(b.build_int_add(capacity, one, "old_bytes"))?,
      e(b.build_int_add(new_capacity, one, "new_bytes"))?,
    )?;
    e(b.build_store(self.header_ptr(&b, grown, 2)?, new_capacity))?;
    e(b.build_unconditional_branch(write))?;
    b.position_at_end(write);
    let at = e(b.build_phi(ptr_t, "at"))?;
    at.add_incoming(&[(&left, unique), (&grown, grow)]);
    let at = at.as_basic_value().into_pointer_value();
    self.append(&b, at, left_len, right, right_len, total)?;
    e(b.build_store(self.header_ptr(&b, at, 1)?, total))?;
    e(b.build_return(Some(&at)))?;

    // Shared, static or null: a new string, then give up this reference to the left one.
    b.position_at_end(copy);
    // Room for `total` characters (the capacity) and the NUL.
    let bytes = e(b.build_int_add(total, one, "bytes"))?;
    let alloc_rc = self
      .module
      .get_function(ALLOC_RC)
      .ok_or_else(|| "LLVM module is missing the runtime's ds_alloc_rc".to_string())?;
    let site = e(b.build_call(
      alloc_rc,
      &[bytes.into(), total.into(), total.into()],
      "buffer",
    ))?;
    let ValueKind::Basic(buffer) = site.try_as_basic_value() else {
      return Err("ds_alloc_rc returned no value".to_string());
    };
    let buffer = buffer.into_pointer_value();
    let _ = e(b.build_memcpy(buffer, 1, left, 1, left_len))?;
    self.append(&b, buffer, left_len, right, right_len, total)?;
    let drop = self.drop(Kind::Str)?.expect("strings are counted");
    e(b.build_call(drop, &[left.into()], ""))?;
    e(b.build_return(Some(&buffer)))?;
    Ok(f)
  }

  /// `ds_bytes_eq(a, b) -> i1`: whether two bytes values hold the same bytes (`memcmp`
  /// on the header's lengths: a 0 inside is a byte like any other).
  pub(crate) fn bytes_equal(&self) -> Result<FunctionValue<'ctx>, String> {
    let name = "ds_bytes_eq";
    if let Some(f) = self.module.get_function(name) {
      return Ok(f);
    }
    let context = self.context;
    let (i64_t, i32_t, bool_t) = (context.i64_type(), context.i32_type(), context.bool_type());
    let ptr_t = context.ptr_type(AddressSpace::default());
    let memcmp = self.module.get_function("memcmp").unwrap_or_else(|| {
      let f = self.module.add_function(
        "memcmp",
        i32_t.fn_type(&[ptr_t.into(), ptr_t.into(), i64_t.into()], false),
        None,
      );
      f.set_linkage(Linkage::External);
      f
    });
    let str_len = self.str_len()?;
    let f = self.module.add_function(
      name,
      bool_t.fn_type(&[ptr_t.into(), ptr_t.into()], false),
      None,
    );
    f.set_linkage(Linkage::Private);
    let b = context.create_builder();
    let entry = context.append_basic_block(f, "entry");
    let (same_len, compare, differ) = (
      context.append_basic_block(f, "same_len"),
      context.append_basic_block(f, "compare"),
      context.append_basic_block(f, "differ"),
    );
    let equal = context.append_basic_block(f, "equal");
    b.position_at_end(entry);
    let (l, r) = (
      f.get_nth_param(0).expect("left").into_pointer_value(),
      f.get_nth_param(1).expect("right").into_pointer_value(),
    );
    let len_of = |p: PointerValue<'ctx>, label: &str| -> Result<IntValue<'ctx>, String> {
      let site = e(b.build_call(str_len, &[p.into()], label))?;
      match site.try_as_basic_value() {
        ValueKind::Basic(v) => Ok(v.into_int_value()),
        _ => Err("ds_str_len returned no value".to_string()),
      }
    };
    let (ll, rl) = (len_of(l, "left_len")?, len_of(r, "right_len")?);
    let lens_equal = e(b.build_int_compare(IntPredicate::EQ, ll, rl, "lens_equal"))?;
    e(b.build_conditional_branch(lens_equal, same_len, differ))?;
    // No bytes: equal, whatever the pointers are (either may be null). And one value is equal to
    // itself, which spares reading an image of megabytes.
    b.position_at_end(same_len);
    let none = e(b.build_int_compare(IntPredicate::EQ, ll, i64_t.const_zero(), "none"))?;
    let same = e(b.build_int_compare(IntPredicate::EQ, l, r, "same"))?;
    let known = e(b.build_or(none, same, "known"))?;
    e(b.build_conditional_branch(known, equal, compare))?;
    b.position_at_end(compare);
    let site = e(b.build_call(memcmp, &[l.into(), r.into(), ll.into()], "order"))?;
    let ValueKind::Basic(order) = site.try_as_basic_value() else {
      return Err("memcmp returned no value".to_string());
    };
    let same = e(b.build_int_compare(
      IntPredicate::EQ,
      order.into_int_value(),
      i32_t.const_zero(),
      "same",
    ))?;
    e(b.build_return(Some(&same)))?;
    b.position_at_end(differ);
    e(b.build_return(Some(&bool_t.const_zero())))?;
    b.position_at_end(equal);
    e(b.build_return(Some(&bool_t.const_all_ones())))?;
    Ok(f)
  }

  /// `ds_str_cmp(a, b) -> i32`: below, at or above 0 as string `a` comes before, is or
  /// comes after `b`. `memcmp` on the bytes both have (unsigned, as `strcmp`), then the
  /// shorter first: by the header's lengths, so a NUL inside is a byte like any other.
  pub(crate) fn str_cmp(&self) -> Result<FunctionValue<'ctx>, String> {
    let name = "ds_str_cmp";
    if let Some(f) = self.module.get_function(name) {
      return Ok(f);
    }
    let context = self.context;
    let (i64_t, i32_t) = (context.i64_type(), context.i32_type());
    let ptr_t = context.ptr_type(AddressSpace::default());
    let memcmp = self.module.get_function("memcmp").unwrap_or_else(|| {
      let f = self.module.add_function(
        "memcmp",
        i32_t.fn_type(&[ptr_t.into(), ptr_t.into(), i64_t.into()], false),
        None,
      );
      f.set_linkage(Linkage::External);
      f
    });
    let str_len = self.str_len()?;
    let f = self.module.add_function(
      name,
      i32_t.fn_type(&[ptr_t.into(), ptr_t.into()], false),
      None,
    );
    f.set_linkage(Linkage::Private);
    let b = context.create_builder();
    let entry = context.append_basic_block(f, "entry");
    let (bytes, differ, lengths) = (
      context.append_basic_block(f, "bytes"),
      context.append_basic_block(f, "differ"),
      context.append_basic_block(f, "lengths"),
    );
    b.position_at_end(entry);
    let (l, r) = (
      f.get_nth_param(0).expect("left").into_pointer_value(),
      f.get_nth_param(1).expect("right").into_pointer_value(),
    );
    let len_of = |p: PointerValue<'ctx>, label: &str| -> Result<IntValue<'ctx>, String> {
      let site = e(b.build_call(str_len, &[p.into()], label))?;
      match site.try_as_basic_value() {
        ValueKind::Basic(v) => Ok(v.into_int_value()),
        _ => Err("ds_str_len returned no value".to_string()),
      }
    };
    let (ll, rl) = (len_of(l, "left_len")?, len_of(r, "right_len")?);
    let shorter = e(b.build_int_compare(IntPredicate::ULT, ll, rl, "shorter"))?;
    let common = e(b.build_select(shorter, ll, rl, "common"))?.into_int_value();
    // No bytes in common: the lengths say (and either pointer may be null).
    let none = e(b.build_int_compare(IntPredicate::EQ, common, i64_t.const_zero(), "none"))?;
    e(b.build_conditional_branch(none, lengths, bytes))?;
    b.position_at_end(bytes);
    let site = e(b.build_call(memcmp, &[l.into(), r.into(), common.into()], "order"))?;
    let ValueKind::Basic(order) = site.try_as_basic_value() else {
      return Err("memcmp returned no value".to_string());
    };
    let order = order.into_int_value();
    let differs = e(b.build_int_compare(IntPredicate::NE, order, i32_t.const_zero(), "differs"))?;
    e(b.build_conditional_branch(differs, differ, lengths))?;
    b.position_at_end(differ);
    e(b.build_return(Some(&order)))?;
    b.position_at_end(lengths);
    let longer = e(b.build_int_compare(IntPredicate::UGT, ll, rl, "longer"))?;
    let longer = e(b.build_int_z_extend(longer, i32_t, "longer"))?;
    let shorter = e(b.build_int_z_extend(shorter, i32_t, "shorter"))?;
    let by_length = e(b.build_int_sub(longer, shorter, "by_length"))?;
    e(b.build_return(Some(&by_length)))?;
    Ok(f)
  }

  /// `ds_str_len(string) -> i64`: the length in the header (0 for null).
  pub(crate) fn str_len(&self) -> Result<FunctionValue<'ctx>, String> {
    let name = "ds_str_len";
    if let Some(f) = self.module.get_function(name) {
      return Ok(f);
    }
    let (context, i64_t) = (self.context, self.context.i64_type());
    let ptr_t = context.ptr_type(AddressSpace::default());
    let f = self
      .module
      .add_function(name, i64_t.fn_type(&[ptr_t.into()], false), None);
    f.set_linkage(Linkage::Private);
    let b = context.create_builder();
    let (entry, read) = (
      context.append_basic_block(f, "entry"),
      context.append_basic_block(f, "read"),
    );
    let none = context.append_basic_block(f, "none");
    b.position_at_end(entry);
    let p = f.get_nth_param(0).expect("string").into_pointer_value();
    let is_null = e(b.build_is_null(p, "is_null"))?;
    e(b.build_conditional_branch(is_null, none, read))?;
    b.position_at_end(none);
    e(b.build_return(Some(&i64_t.const_zero())))?;
    b.position_at_end(read);
    let len = self.header_field(&b, p, 1)?;
    e(b.build_return(Some(&len)))?;
    Ok(f)
  }

  /// Copy `right` (`right_len` characters) to `at + at_len`, then the NUL at `at + total`.
  fn append(
    &self,
    b: &Builder<'ctx>,
    at: PointerValue<'ctx>,
    at_len: IntValue<'ctx>,
    right: PointerValue<'ctx>,
    right_len: IntValue<'ctx>,
    total: IntValue<'ctx>,
  ) -> Result<(), String> {
    let i8_t = self.context.i8_type();
    let end = unsafe { e(b.build_gep(i8_t, at, &[at_len], "end"))? };
    e(b.build_memcpy(end, 1, right, 1, right_len))?;
    let nul = unsafe { e(b.build_gep(i8_t, at, &[total], "nul"))? };
    e(b.build_store(nul, i8_t.const_zero()))?;
    Ok(())
  }

  /// The size of one element, as an `i64`.
  fn elem_size(
    &self,
    b: &Builder<'ctx>,
    elem_ty: BasicTypeEnum<'ctx>,
  ) -> Result<IntValue<'ctx>, String> {
    let size = elem_ty
      .size_of()
      .ok_or_else(|| "LLVM backend: array element has no size".to_string())?;
    e(b.build_int_cast(size, self.context.i64_type(), "elem_size"))
  }

  /// A new counted block for `capacity` items of `size` bytes, holding `length` of them.
  fn alloc_rc(
    &self,
    b: &Builder<'ctx>,
    size: IntValue<'ctx>,
    capacity: IntValue<'ctx>,
    length: IntValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let alloc_rc = self
      .module
      .get_function(ALLOC_RC)
      .ok_or_else(|| "LLVM module is missing the runtime's ds_alloc_rc".to_string())?;
    let bytes = e(b.build_int_mul(capacity, size, "bytes"))?;
    let site = e(b.build_call(
      alloc_rc,
      &[bytes.into(), length.into(), capacity.into()],
      "buffer",
    ))?;
    match site.try_as_basic_value() {
      ValueKind::Basic(v) => Ok(v.into_pointer_value()),
      _ => Err("ds_alloc_rc returned no value".to_string()),
    }
  }

  /// Grow the array buffer at `data` from `capacity` to `new_capacity` items of `size`
  /// bytes, returning where its payload is now, with the new capacity in its header.
  fn grow(
    &self,
    b: &Builder<'ctx>,
    data: PointerValue<'ctx>,
    size: IntValue<'ctx>,
    capacity: IntValue<'ctx>,
    new_capacity: IntValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let old_bytes = e(b.build_int_mul(capacity, size, "old_bytes"))?;
    let new_bytes = e(b.build_int_mul(new_capacity, size, "new_bytes"))?;
    let moved = self.grow_bytes(b, data, old_bytes, new_bytes)?;
    e(b.build_store(self.header_ptr(b, moved, 2)?, new_capacity))?;
    Ok(moved)
  }

  /// Grow the block whose payload is at `data` from `old_bytes` to `new_bytes` of payload,
  /// returning where its payload is now.
  fn grow_bytes(
    &self,
    b: &Builder<'ctx>,
    data: PointerValue<'ctx>,
    old_bytes: IntValue<'ctx>,
    new_bytes: IntValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let i64_t = self.context.i64_type();
    let header = i64_t.const_int(HEADER_BYTES, false);
    let realloc = self
      .module
      .get_function(REALLOC)
      .ok_or_else(|| "LLVM module is missing the runtime's ds_realloc".to_string())?;
    let block = self.header_ptr(b, data, 0)?;
    let old_size = e(b.build_int_add(header, old_bytes, "old_size"))?;
    let new_size = e(b.build_int_add(header, new_bytes, "new_size"))?;
    let site = e(b.build_call(
      realloc,
      &[block.into(), old_size.into(), new_size.into()],
      "moved",
    ))?;
    let ValueKind::Basic(moved) = site.try_as_basic_value() else {
      return Err("ds_realloc returned no value".to_string());
    };
    unsafe {
      e(b.build_gep(
        self.context.i8_type(),
        moved.into_pointer_value(),
        &[header],
        "data",
      ))
    }
  }

  fn store_element(
    &self,
    b: &Builder<'ctx>,
    elem_ty: BasicTypeEnum<'ctx>,
    data: PointerValue<'ctx>,
    index: IntValue<'ctx>,
    v: BasicValueEnum<'ctx>,
  ) -> Result<(), String> {
    let slot = unsafe { e(b.build_gep(elem_ty, data, &[index], "slot"))? };
    super::array::store_slot(b, slot, v)
  }

  fn return_array(
    &self,
    b: &Builder<'ctx>,
    data: PointerValue<'ctx>,
    len: IntValue<'ctx>,
  ) -> Result<(), String> {
    let arr_ty = super::array::array_type(self.context);
    let v = e(b.build_insert_value(arr_ty.get_undef(), data, 0, "arr"))?;
    let v = e(b.build_insert_value(v, len, 1, "arr"))?;
    e(b.build_return(Some(&v.into_struct_value()))).map(|_| ())
  }
}
