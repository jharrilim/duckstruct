//! Reference counting: `dup` and `drop` for each kind of value, generated into the module
//! as private LLVM functions the first time they're needed (see
//! docs/design/memory-management.md).
//!
//! Counted values are strings and arrays, which point at the payload of a counted block
//! (`runtime::ALLOC_RC`): the header before it holds the count. A null pointer (a global
//! not yet set, the data of `[]`) and a static block (a string literal) are left alone.
//!
//! | Kind | `dup` | `drop` |
//! |---|---|---|
//! | string | count += 1 | count -= 1; at 0, free |
//! | array | count += 1 on the buffer | count -= 1; at 0, drop each element, then free |
//! | map | count += 1 | count -= 1; at 0, drop each key and value, then free |
//! | box | count += 1 | count -= 1; at 0, free, then drop the value it held |
//!
//! | object / function value | `dup` each counted field / capture | `drop` each one |
//!
//! Objects and function values are by-value structs with no count of their own; they're
//! counted when they hold something counted. Numbers and booleans need nothing.
//!
//! In a program that starts threads, they share values (docs/design/sharing.md), and every count is
//! changed atomically. Any other program has none of that (`LlvmGenerator::threads`).

use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::basic_block::BasicBlock;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::{Linkage, Module};
use inkwell::types::BasicTypeEnum;
use inkwell::values::{BasicValue, BasicValueEnum, FunctionValue, IntValue, PointerValue};
use inkwell::{AddressSpace, AtomicOrdering, AtomicRMWBinOp, IntPredicate};

use super::runtime::{FREE, HEADER_BYTES, STATIC_COUNT};
use super::{Kind, LlvmGenerator};

/// Has LLVM leave calls of `f` as they are, rather than copy it to where it's called.
pub(crate) fn never_inline<'ctx>(context: &'ctx Context, f: FunctionValue<'ctx>) {
  let kind = Attribute::get_named_enum_kind_id("noinline");
  f.add_attribute(
    AttributeLoc::Function,
    context.create_enum_attribute(kind, 0),
  );
}

fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
  r.map_err(|err| err.to_string())
}

impl LlvmGenerator<'_> {
  /// Whether values of `kind` need `dup` and `drop`: strings and arrays, and objects and
  /// function values holding one (directly or further in).
  pub(crate) fn is_counted(&self, kind: Kind) -> bool {
    match kind {
      Kind::Str
      | Kind::Bytes
      | Kind::Array(_)
      | Kind::Map(_)
      | Kind::Task(_)
      | Kind::Boxed(_)
      | Kind::Channel(_)
      | Kind::Erased(_) => true,
      Kind::Object(id) => self
        .shape(id)
        .fields
        .iter()
        .any(|(_, k)| self.is_counted(*k)),
      Kind::Func(id) => self
        .func_shape(id)
        .captures
        .iter()
        .any(|(_, k)| self.is_counted(*k)),
      Kind::Union(_) => self.members(kind).into_iter().any(|k| self.is_counted(k)),
      Kind::Number | Kind::Num(_) | Kind::Bool | Kind::Int => false,
    }
  }

  /// Whether a value of `kind` has a box in it, itself: `id`, or any.
  fn holds_box(&self, kind: Kind, id: Option<usize>) -> bool {
    match kind {
      Kind::Boxed(i) => id.is_none_or(|id| i == id),
      Kind::Union(_) => self
        .members(kind)
        .into_iter()
        .any(|k| self.holds_box(k, id)),
      _ => {
        let parts = self.counted_parts(kind);
        parts.into_iter().any(|(_, k)| self.holds_box(k, id))
      }
    }
  }

  /// The counted parts of an object (fields) or function value (captures), by position.
  pub(crate) fn counted_parts(&self, kind: Kind) -> Vec<(u32, Kind)> {
    let parts: Vec<Kind> = match kind {
      Kind::Object(id) => self.shape(id).fields.iter().map(|(_, k)| *k).collect(),
      Kind::Func(id) => self
        .func_shape(id)
        .captures
        .iter()
        .map(|(_, k)| *k)
        .collect(),
      _ => Vec::new(),
    };
    parts
      .into_iter()
      .enumerate()
      .filter(|(_, k)| self.is_counted(*k))
      .map(|(i, k)| (i as u32, k))
      .collect()
  }
}

/// Generates the counting functions into one module.
pub(crate) struct Rc<'a, 'ctx> {
  pub(crate) generator: &'a LlvmGenerator<'a>,
  pub(crate) context: &'ctx Context,
  pub(crate) module: &'a Module<'ctx>,
}

impl<'ctx> Rc<'_, 'ctx> {
  /// `dup` for `kind`: takes a value, returns nothing. `None` if the kind isn't counted.
  pub(crate) fn dup(&self, kind: Kind) -> Result<Option<FunctionValue<'ctx>>, String> {
    if !self.generator.is_counted(kind) {
      return Ok(None);
    }
    match kind {
      Kind::Str
      | Kind::Bytes
      | Kind::Map(_)
      | Kind::Task(_)
      | Kind::Boxed(_)
      | Kind::Channel(_)
      | Kind::Erased(_) => self.retain().map(Some),
      Kind::Array(_) => self.array_fn("ds_dup", kind, |rc, b, _, data, _| {
        e(b.build_call(rc.retain()?, &[data.into()], "")).map(|_| ())
      }),
      Kind::Union(_) => self.live_member("ds_dup", kind, |rc, k| rc.dup(k)),
      // An object or function value has no count of its own: `dup` what it holds.
      _ => self.each_part("ds_dup", kind, |rc, k| rc.dup(k)),
    }
  }

  /// `drop` for `kind`: takes a value, returns nothing. `None` if the kind isn't counted.
  pub(crate) fn drop(&self, kind: Kind) -> Result<Option<FunctionValue<'ctx>>, String> {
    if !self.generator.is_counted(kind) {
      return Ok(None);
    }
    match kind {
      Kind::Str | Kind::Bytes => self.defined(
        &format!("ds_drop_{}", self.generator.code(kind)),
        kind,
        |rc, b, f| {
          let p = f.get_nth_param(0).expect("value").into_pointer_value();
          rc.release_then(b, f, p, |_, _, _| Ok(()))
        },
      ),
      // So is a map's, with its keys and values.
      Kind::Map(_) => self.defined(
        &format!("ds_drop_{}", self.generator.code(kind)),
        kind,
        |rc, b, f| {
          let p = f.get_nth_param(0).expect("value").into_pointer_value();
          rc.release_then(b, f, p, |b, _, p| rc.clear_map(b, p, kind))
        },
      ),
      // So is a channel's, with what's in it.
      Kind::Channel(_) => self.defined(
        &format!("ds_drop_{}", self.generator.code(kind)),
        kind,
        |rc, b, f| {
          let p = f.get_nth_param(0).expect("value").into_pointer_value();
          rc.release_then(b, f, p, |b, _, p| rc.clear_channel(b, p))
        },
      ),
      // What it captured is dropped by a function that the block has the address of.
      Kind::Erased(_) => self.defined(
        &format!("ds_drop_{}", self.generator.code(kind)),
        kind,
        |rc, b, f| {
          let p = f.get_nth_param(0).expect("value").into_pointer_value();
          rc.release_then(b, f, p, |b, _, p| {
            let ptr_t = rc.context.ptr_type(inkwell::AddressSpace::default());
            let at = rc.erased_part(b, p, 1)?;
            let drop = e(b.build_load(ptr_t, at, "drop"))?.into_pointer_value();
            let captures = rc.erased_part(b, p, 2)?;
            let ty = rc.context.void_type().fn_type(&[ptr_t.into()], false);
            e(b.build_indirect_call(ty, drop, &[captures.into()], "")).map(|_| ())
          })
        },
      ),
      Kind::Boxed(id) => self.defined(
        &format!("ds_drop_{}", self.generator.code(kind)),
        kind,
        |rc, b, f| rc.drop_boxes(b, f, id),
      ),
      Kind::Array(arr) => self.array_fn("ds_drop", kind, move |rc, b, f, data, _| {
        let elem = rc.generator.array_elem(arr);
        rc.release_then(b, f, data, |b, f, data| {
          // Drop the elements, as many as the buffer's header says it holds.
          if let Some(drop_elem) = elem.map(|k| rc.drop(k)).transpose()?.flatten() {
            let len = rc.header_field(b, data, 1)?;
            let elem_ty = rc
              .generator
              .kind_type(elem.expect("element kind"), rc.context);
            rc.for_each(b, f, elem_ty, data, len, |b, slot| {
              let v = e(b.build_load(elem_ty, slot, "elem"))?;
              e(b.build_call(drop_elem, &[v.into()], "")).map(|_| ())
            })?;
          }
          Ok(())
        })
      }),
      Kind::Union(_) => self.live_member("ds_drop", kind, |rc, k| rc.drop(k)),
      // At 0, the result (when there is one yet) goes too.
      Kind::Task(id) => self.defined(
        &format!("ds_drop_{}", self.generator.code(kind)),
        kind,
        |rc, b, f| {
          let p = f.get_nth_param(0).expect("value").into_pointer_value();
          let result = rc.generator.task_result(id);
          rc.release_then(b, f, p, |b, f, p| rc.release_task_result(b, f, p, result))
        },
      ),
      // An object or function value has no count of its own: `drop` what it holds.
      _ => self.each_part("ds_drop", kind, |rc, k| rc.drop(k)),
    }
  }

  /// Drops a box: at its last reference, it's freed, and then what it holds goes too. If that holds
  /// another such box, as the rest of a list does, this goes on with that one: a call for each
  /// would run out of stack at the end of a long list.
  fn drop_boxes(&self, b: &Builder<'ctx>, f: FunctionValue<'ctx>, id: usize) -> Result<(), String> {
    let given = f.get_nth_param(0).expect("value").into_pointer_value();
    let start = b.get_insert_block().expect("builder is positioned");
    let head = self.context.append_basic_block(f, "each");
    e(b.build_unconditional_branch(head))?;
    b.position_at_end(head);
    let boxed = e(b.build_phi(given.get_type(), "box"))?;
    boxed.add_incoming(&[(&given, start)]);
    let p = boxed.as_basic_value().into_pointer_value();
    let inner = self.generator.box_inner(id);
    let go_on = |next: PointerValue<'ctx>| {
      let from = b.get_insert_block().expect("builder is positioned");
      boxed.add_incoming(&[(&next, from)]);
      e(b.build_unconditional_branch(head)).map(|_| ())
    };
    self.when_counted(b, f, p, |rc, b, count_ptr, count| {
      let kept_bb = rc.count_down(b, f, count_ptr, count)?;
      let ty = rc.generator.kind_type(inner, rc.context);
      let held = e(b.build_load(ty, p, "boxed"))?;
      rc.free(b, p)?;
      rc.drop_then(b, f, held, inner, id, &go_on)?;
      b.position_at_end(kept_bb);
      Ok(())
    })
  }

  /// Drops `value`, but for a box `id` it holds, which `go_on` is given. All that's left to do is
  /// return, which this does where there's no such box.
  fn drop_then(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    value: BasicValueEnum<'ctx>,
    kind: Kind,
    id: usize,
    go_on: &impl Fn(PointerValue<'ctx>) -> Result<(), String>,
  ) -> Result<(), String> {
    match kind {
      Kind::Boxed(i) if i == id => return go_on(value.into_pointer_value()),
      Kind::Object(_) | Kind::Func(_) => {
        let parts = self.generator.counted_parts(kind);
        let of_it = |i: u32| e(b.build_extract_value(value.into_struct_value(), i, "part"));
        // The one that has the box, or else one that has another: two types can hold each other.
        let has = |any: bool| {
          let mut parts = parts.iter().rev();
          parts.find(|(_, k)| {
            self
              .generator
              .holds_box(*k, if any { None } else { Some(id) })
          })
        };
        let left = has(false).or_else(|| has(true)).or(parts.last()).copied();
        for (index, part) in parts.iter().filter(|p| Some(**p) != left) {
          let drop = self.drop(*part)?.expect("counted part");
          e(b.build_call(drop, &[of_it(*index)?.into()], ""))?;
        }
        if let Some((index, part)) = left {
          return self.drop_then(b, f, of_it(index)?, part, id, go_on);
        }
      }
      Kind::Union(_) => {
        let value = value.into_struct_value();
        let tag = e(b.build_extract_value(value, 0, "tag"))?.into_int_value();
        for (i, member) in self.generator.members(kind).into_iter().enumerate() {
          if !self.generator.is_counted(member) {
            continue;
          }
          let (this, next) = (
            self.context.append_basic_block(f, "member"),
            self.context.append_basic_block(f, "next"),
          );
          let number = self.context.i64_type().const_int(i as u64, false);
          let is_this = e(b.build_int_compare(IntPredicate::EQ, tag, number, "is_this"))?;
          e(b.build_conditional_branch(is_this, this, next))?;
          b.position_at_end(this);
          let held = self
            .generator
            .take_member(b, self.context, kind, i, value)?;
          self.drop_then(b, f, held, member, id, go_on)?;
          b.position_at_end(next);
        }
      }
      _ => {
        if let Some(drop) = self.drop(kind)? {
          // (Nothing here is used by it, so an optimized build can go to it and not come back.)
          e(b.build_call(drop, &[value.into()], ""))?.set_tail_call(true);
        }
      }
    }
    e(b.build_return(None)).map(|_| ())
  }

  /// Part `i` of an erased function's block: its code, how to drop what it captured, and that.
  pub(crate) fn erased_part(
    &self,
    b: &Builder<'ctx>,
    p: PointerValue<'ctx>,
    i: u64,
  ) -> Result<PointerValue<'ctx>, String> {
    let offset = self.context.i64_type().const_int(8 * i, false);
    unsafe { e(b.build_gep(self.context.i8_type(), p, &[offset], "part")) }
  }

  /// `drop` for a value of `kind` that's at an address, for an erased function's captures.
  pub(crate) fn drop_at(&self, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let name = format!("ds_drop_at_{}", self.generator.code(kind));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let ptr_t = self.context.ptr_type(inkwell::AddressSpace::default());
    let ty = self.context.void_type().fn_type(&[ptr_t.into()], false);
    let f = self.module.add_function(&name, ty, None);
    f.set_linkage(Linkage::Private);
    let b = self.context.create_builder();
    b.position_at_end(self.context.append_basic_block(f, "entry"));
    if let Some(drop) = self.drop(kind)? {
      let ty = self.generator.kind_type(kind, self.context);
      let at = f.get_nth_param(0).expect("address").into_pointer_value();
      let v = e(b.build_load(ty, at, "captures"))?;
      e(b.build_call(drop, &[v.into()], ""))?;
    }
    e(b.build_return(None))?;
    Ok(f)
  }

  /// Frees the block whose payload is `p`.
  fn free(&self, b: &Builder<'ctx>, p: PointerValue<'ctx>) -> Result<(), String> {
    let block = self.header_ptr(b, p, 0)?;
    let free = self
      .module
      .get_function(FREE)
      .ok_or_else(|| "LLVM module is missing the runtime's ds_free".to_string())?;
    e(b.build_call(free, &[block.into()], "")).map(|_| ())
  }

  /// A function `{prefix}_{code}` on an object or function value that calls `part_fn`'s
  /// function on each counted field or capture.
  fn each_part(
    &self,
    prefix: &str,
    kind: Kind,
    part_fn: impl Fn(&Self, Kind) -> Result<Option<FunctionValue<'ctx>>, String>,
  ) -> Result<Option<FunctionValue<'ctx>>, String> {
    let parts = self.generator.counted_parts(kind);
    self.defined(
      &format!("{}_{}", prefix, self.generator.code(kind)),
      kind,
      |rc, b, f| {
        let value = f.get_nth_param(0).expect("value").into_struct_value();
        for (index, part_kind) in parts {
          let part = e(b.build_extract_value(value, index, "part"))?;
          let callee = part_fn(rc, part_kind)?.expect("counted part");
          e(b.build_call(callee, &[part.into()], ""))?;
        }
        Ok(())
      },
    )
  }

  /// A function `{prefix}_{code}` on a union that calls `member_fn`'s function on the
  /// member the union holds (the only one its tag says is set).
  fn live_member(
    &self,
    prefix: &str,
    kind: Kind,
    member_fn: impl Fn(&Self, Kind) -> Result<Option<FunctionValue<'ctx>>, String>,
  ) -> Result<Option<FunctionValue<'ctx>>, String> {
    let members = self.generator.members(kind);
    self.defined(
      &format!("{}_{}", prefix, self.generator.code(kind)),
      kind,
      |rc, b, f| {
        let value = f.get_nth_param(0).expect("value").into_struct_value();
        let tag = e(b.build_extract_value(value, 0, "tag"))?.into_int_value();
        let i64_t = rc.context.i64_type();
        for (i, member) in members.iter().enumerate() {
          let Some(callee) = member_fn(rc, *member)? else {
            continue;
          };
          let (this, next) = (
            rc.context.append_basic_block(f, "member"),
            rc.context.append_basic_block(f, "next"),
          );
          let is_this = e(b.build_int_compare(
            IntPredicate::EQ,
            tag,
            i64_t.const_int(i as u64, false),
            "is_this",
          ))?;
          e(b.build_conditional_branch(is_this, this, next))?;
          b.position_at_end(this);
          let part = rc.generator.take_member(b, rc.context, kind, i, value)?;
          e(b.build_call(callee, &[part.into()], ""))?;
          e(b.build_unconditional_branch(next))?;
          b.position_at_end(next);
        }
        Ok(())
      },
    )
  }

  /// `dup` each element of an array (taken by value): for `.push`, which copies the
  /// elements into a new buffer. `None` if the elements aren't counted.
  pub(crate) fn dup_elements(&self, kind: Kind) -> Result<Option<FunctionValue<'ctx>>, String> {
    let Kind::Array(arr) = kind else {
      return Ok(None);
    };
    let Some(elem) = self
      .generator
      .array_elem(arr)
      .filter(|k| self.generator.is_counted(*k))
    else {
      return Ok(None);
    };
    self.array_fn("ds_dup_elements", kind, move |rc, b, f, data, len| {
      let dup_elem = rc.dup(elem)?.expect("counted element");
      let elem_ty = rc.generator.kind_type(elem, rc.context);
      rc.for_each(b, f, elem_ty, data, len, |b, slot| {
        let v = e(b.build_load(elem_ty, slot, "elem"))?;
        e(b.build_call(dup_elem, &[v.into()], "")).map(|_| ())
      })
    })
  }

  /// The function `name` taking one value of `kind` and returning nothing, defining it with
  /// `body` the first time.
  pub(super) fn defined(
    &self,
    name: &str,
    kind: Kind,
    body: impl FnOnce(&Self, &Builder<'ctx>, FunctionValue<'ctx>) -> Result<(), String>,
  ) -> Result<Option<FunctionValue<'ctx>>, String> {
    if let Some(f) = self.module.get_function(name) {
      return Ok(Some(f));
    }
    let ty = self.generator.kind_type(kind, self.context);
    let f = self.module.add_function(
      name,
      self.context.void_type().fn_type(&[ty.into()], false),
      None,
    );
    f.set_linkage(Linkage::Private);
    let b = self.context.create_builder();
    b.position_at_end(self.context.append_basic_block(f, "entry"));
    body(self, &b, f)?;
    e(b.build_return(None))?;
    Ok(Some(f))
  }

  /// A function `{prefix}_{code}` on an array value, whose body gets the data pointer and
  /// the length.
  fn array_fn(
    &self,
    prefix: &str,
    kind: Kind,
    body: impl FnOnce(
      &Self,
      &Builder<'ctx>,
      FunctionValue<'ctx>,
      PointerValue<'ctx>,
      IntValue<'ctx>,
    ) -> Result<(), String>,
  ) -> Result<Option<FunctionValue<'ctx>>, String> {
    self.defined(
      &format!("{}_{}", prefix, self.generator.code(kind)),
      kind,
      |rc, b, f| {
        let arr = f.get_nth_param(0).expect("array").into_struct_value();
        let data = e(b.build_extract_value(arr, 0, "data"))?.into_pointer_value();
        let len = e(b.build_extract_value(arr, 1, "len"))?.into_int_value();
        body(rc, b, f, data, len)
      },
    )
  }

  /// Field `index` of the header before payload `data` (0 count, 1 length, 2 capacity).
  pub(super) fn header_field(
    &self,
    b: &Builder<'ctx>,
    data: PointerValue<'ctx>,
    index: u64,
  ) -> Result<IntValue<'ctx>, String> {
    let ptr = self.header_ptr(b, data, index)?;
    Ok(e(b.build_load(self.context.i64_type(), ptr, "header"))?.into_int_value())
  }

  pub(super) fn header_ptr(
    &self,
    b: &Builder<'ctx>,
    data: PointerValue<'ctx>,
    index: u64,
  ) -> Result<PointerValue<'ctx>, String> {
    let offset = index as i64 * 8 - HEADER_BYTES as i64;
    let i64_t = self.context.i64_type();
    unsafe {
      e(b.build_gep(
        self.context.i8_type(),
        data,
        &[i64_t.const_int(offset as u64, true)],
        "field",
      ))
    }
  }

  /// `ds_retain(ptr)`: count += 1 on a counted block's payload, unless null or static.
  pub(super) fn retain(&self) -> Result<FunctionValue<'ctx>, String> {
    let name = "ds_retain";
    if let Some(f) = self.module.get_function(name) {
      return Ok(f);
    }
    let ptr_t = self.context.ptr_type(AddressSpace::default());
    let f = self.module.add_function(
      name,
      self.context.void_type().fn_type(&[ptr_t.into()], false),
      None,
    );
    f.set_linkage(Linkage::Private);
    let b = self.context.create_builder();
    b.position_at_end(self.context.append_basic_block(f, "entry"));
    let p = f.get_nth_param(0).expect("ptr").into_pointer_value();
    self.when_counted(&b, f, p, |rc, b, count_ptr, count| {
      let one = rc.context.i64_type().const_int(1, false);
      if rc.generator.threads() {
        // (Nothing else has to have happened by then: it's held already, by who gives it.)
        let add = AtomicRMWBinOp::Add;
        return e(b.build_atomicrmw(add, count_ptr, one, AtomicOrdering::Monotonic)).map(|_| ());
      }
      let next = e(b.build_int_add(count, one, "count"))?;
      e(b.build_store(count_ptr, next)).map(|_| ())
    })?;
    e(b.build_return(None))?;
    Ok(f)
  }

  /// Decrement the count of the block whose payload is `p` (unless null or static); when it
  /// reaches zero, run `contents` (to drop what the block holds), then free the block.
  ///
  /// The count is what most calls come to, and is small enough to inline wherever a value is let
  /// go of. The rest is in a function of its own, `{f}_last`, which is never inlined: a program has
  /// hundreds of places that let go of something, and LLVM would copy it to most. It's given the
  /// payload's address and nothing else, so `contents` gets that function and its parameter.
  pub(super) fn release_then(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    p: PointerValue<'ctx>,
    contents: impl FnOnce(&Builder<'ctx>, FunctionValue<'ctx>, PointerValue<'ctx>) -> Result<(), String>,
  ) -> Result<(), String> {
    let last = self.module.add_function(
      &format!("{}_last", f.get_name().to_string_lossy()),
      self
        .context
        .void_type()
        .fn_type(&[p.get_type().into()], false),
      None,
    );
    last.set_linkage(Linkage::Private);
    never_inline(self.context, last);
    let end = self.context.create_builder();
    end.position_at_end(self.context.append_basic_block(last, "entry"));
    let payload = last.get_nth_param(0).expect("payload").into_pointer_value();
    contents(&end, last, payload)?;
    self.free(&end, payload)?;
    e(end.build_return(None))?;
    self.when_counted(b, f, p, |rc, b, count_ptr, count| {
      let kept_bb = rc.count_down(b, f, count_ptr, count)?;
      e(b.build_call(last, &[p.into()], ""))?;
      e(b.build_unconditional_branch(kept_bb))?;
      b.position_at_end(kept_bb);
      Ok(())
    })
  }

  /// The count of the block whose payload is `p`, counted, once less: goes on in a new block where
  /// that was the last, and gives the block to go to otherwise.
  ///
  /// Where threads share values, someone else may let go of it meanwhile. But if the count is 1 it's
  /// only held here, and nobody can hand it on, so that needs nothing atomic. Whoever frees it has
  /// to see all that the others did with it before they let go.
  fn count_down(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    count_ptr: PointerValue<'ctx>,
    count: IntValue<'ctx>,
  ) -> Result<BasicBlock<'ctx>, String> {
    let i64_t = self.context.i64_type();
    let one = i64_t.const_int(1, false);
    let eq = IntPredicate::EQ;
    let block = |name| self.context.append_basic_block(f, name);
    let (free_bb, kept_bb);
    if self.generator.threads() {
      let shared_bb = block("shared");
      (free_bb, kept_bb) = (block("free"), block("kept"));
      let only = e(b.build_int_compare(eq, count, one, "only"))?;
      e(b.build_conditional_branch(only, free_bb, shared_bb))?;
      b.position_at_end(shared_bb);
      let (sub, order) = (AtomicRMWBinOp::Sub, AtomicOrdering::AcquireRelease);
      let before = e(b.build_atomicrmw(sub, count_ptr, one, order))?;
      let last = e(b.build_int_compare(eq, before, one, "last"))?;
      e(b.build_conditional_branch(last, free_bb, kept_bb))?;
    } else {
      let next = e(b.build_int_sub(count, one, "count"))?;
      e(b.build_store(count_ptr, next))?;
      let last = e(b.build_int_compare(eq, next, i64_t.const_zero(), "last"))?;
      (free_bb, kept_bb) = (block("free"), block("kept"));
      e(b.build_conditional_branch(last, free_bb, kept_bb))?;
    }
    b.position_at_end(free_bb);
    Ok(kept_bb)
  }

  /// Where the count of the block whose payload is `p` is, and what it is. Where threads share
  /// values, it's read so that if it's 1, all that others did with the block has happened.
  fn count_of(
    &self,
    b: &Builder<'ctx>,
    p: PointerValue<'ctx>,
  ) -> Result<(PointerValue<'ctx>, IntValue<'ctx>), String> {
    let count_ptr = self.header_ptr(b, p, 0)?;
    let count = e(b.build_load(self.context.i64_type(), count_ptr, "count"))?;
    if self.generator.threads() {
      let load = count.as_instruction_value().expect("a load");
      load
        .set_atomic_ordering(AtomicOrdering::Acquire)
        .map_err(|e| e.to_string())?;
      // (What an atomic one has to have, to be one instruction. A block always does.)
      load.set_alignment(8).map_err(|e| e.to_string())?;
    }
    Ok((count_ptr, count.into_int_value()))
  }

  /// Whether nothing else holds the block whose payload is `p` (not null): it can then be changed
  /// in place. A static block never says so.
  ///
  /// With threads, that it's held by others can stop being so at any time, but never the other way
  /// around. So what's done where it says no has to be right even if it's the only one by then:
  /// give the block up with a `drop`, say, which frees it if so.
  pub(super) fn is_unique(
    &self,
    b: &Builder<'ctx>,
    p: PointerValue<'ctx>,
  ) -> Result<IntValue<'ctx>, String> {
    let (_, count) = self.count_of(b, p)?;
    let one = self.context.i64_type().const_int(1, false);
    e(b.build_int_compare(IntPredicate::EQ, count, one, "is_unique"))
  }

  /// Run `body` with the count's address and value when `p` is neither null nor static, and
  /// continue after it either way.
  fn when_counted(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    p: PointerValue<'ctx>,
    body: impl FnOnce(&Self, &Builder<'ctx>, PointerValue<'ctx>, IntValue<'ctx>) -> Result<(), String>,
  ) -> Result<(), String> {
    let i64_t = self.context.i64_type();
    let check_bb = self.context.append_basic_block(f, "check");
    let counted_bb = self.context.append_basic_block(f, "counted");
    let done_bb = self.context.append_basic_block(f, "done");
    let is_null = e(b.build_is_null(p, "is_null"))?;
    e(b.build_conditional_branch(is_null, done_bb, check_bb))?;
    b.position_at_end(check_bb);
    let (count_ptr, count) = self.count_of(b, p)?;
    let is_static = e(b.build_int_compare(
      IntPredicate::EQ,
      count,
      i64_t.const_int(STATIC_COUNT as u64, true),
      "is_static",
    ))?;
    e(b.build_conditional_branch(is_static, done_bb, counted_bb))?;
    b.position_at_end(counted_bb);
    body(self, b, count_ptr, count)?;
    e(b.build_unconditional_branch(done_bb))?;
    b.position_at_end(done_bb);
    Ok(())
  }

  /// A loop running `body` with a pointer to each of `len` elements of type `elem_ty` at
  /// `data`.
  pub(super) fn for_each(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    elem_ty: BasicTypeEnum<'ctx>,
    data: PointerValue<'ctx>,
    len: IntValue<'ctx>,
    body: impl FnOnce(&Builder<'ctx>, PointerValue<'ctx>) -> Result<(), String>,
  ) -> Result<(), String> {
    let i64_t = self.context.i64_type();
    let start = b.get_insert_block().expect("builder is positioned");
    let head = self.context.append_basic_block(f, "each");
    let step = self.context.append_basic_block(f, "each_body");
    let done = self.context.append_basic_block(f, "each_done");
    e(b.build_unconditional_branch(head))?;
    b.position_at_end(head);
    let i = e(b.build_phi(i64_t, "i"))?;
    i.add_incoming(&[(&i64_t.const_zero(), start)]);
    let i_v = i.as_basic_value().into_int_value();
    let more = e(b.build_int_compare(IntPredicate::ULT, i_v, len, "more"))?;
    e(b.build_conditional_branch(more, step, done))?;
    b.position_at_end(step);
    let slot = unsafe { e(b.build_gep(elem_ty, data, &[i_v], "slot"))? };
    body(b, slot)?;
    let next = e(b.build_int_add(i_v, i64_t.const_int(1, false), "next"))?;
    let end = b.get_insert_block().expect("builder is positioned");
    i.add_incoming(&[(&next, end)]);
    e(b.build_unconditional_branch(head))?;
    b.position_at_end(done);
    Ok(())
  }
}
