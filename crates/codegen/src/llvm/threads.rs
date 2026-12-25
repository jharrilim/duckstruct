//! Threads, for the `thread` module (see docs/design/threads.md): a pool of them, kept by a C
//! runtime, `thread.c`, which a program that starts one is linked with.
//!
//! Counts aren't atomic, so a thread and the tasks never share a counted value:
//!
//! - What a thread's function captures is copied on the program's main thread before it's
//!   handed over (`ds_thread_copy_<kind>`): every string, bytes, array, map and box in it anew, so
//!   the thread holds the only references to its copy, and drops them itself.
//! - What the function returns is made on the thread, and only the thread holds it when it's
//!   handed back: it's moved into the task, not copied. A block freed on another thread than
//!   the one that made it joins that thread's lists (`runtime::define_pool`).
//! - A channel isn't copied but shared (`channel.c`'s `ds_chan_share`): its count is changed
//!   atomically, and what's sent on it is copied as it's sent.
//! - Tasks and the things the system keeps (a socket's number is a value, but what it's for
//!   isn't) can't be copied: a thread can't be given one.

use inkwell::builder::Builder;
use inkwell::module::Linkage;
use inkwell::types::BasicType;
use inkwell::values::{BasicValueEnum, FunctionValue, ValueKind};
use inkwell::{AddressSpace, IntPredicate};

use super::rc::Rc;
use super::runtime::ALLOC_RC;
use super::Kind;

/// The C runtime, which a program that starts a thread is linked with.
pub const RUNTIME_C: &str = include_str!("thread.c");

/// `ds_thread_start(ptr task, ptr entry, ptr work)`: runs `entry(work, id, task)` on a thread.
pub(crate) const START: &str = "ds_thread_start";
/// `ds_thread_stopping(double id) -> i1`: whether the running thread's task has been
/// cancelled.
pub(crate) const STOPPING: &str = "ds_thread_stopping";

/// `ds_thread_sleep(double ms) -> i1`, on a thread: waits `ms` milliseconds, or until the
/// thread's task is cancelled (false then).
pub(crate) const SLEEP: &str = "ds_thread_sleep";

/// `ds_map_copy(ptr map, ptr types, ptr copy_key, ptr copy_value) -> ptr`, of `map.c`.
pub(crate) const MAP_COPY: &str = "ds_map_copy";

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

/// Why a value of `kind` can't be given to a thread, if it can't.
pub(crate) fn uncopyable(generator: &super::LlvmGenerator<'_>, kind: Kind) -> Option<String> {
  let mut seen = Vec::new();
  uncopyable_in(generator, kind, &mut seen)
}

fn uncopyable_in(
  generator: &super::LlvmGenerator<'_>,
  kind: Kind,
  seen: &mut Vec<Kind>,
) -> Option<String> {
  if seen.contains(&kind) {
    return None;
  }
  seen.push(kind);
  match kind {
    Kind::Task(_) => Some("a task".to_string()),
    Kind::Channel(_) => match generator.channel_carries(kind) {
      Some(carried) => uncopyable_in(generator, carried, seen),
      None => Some("a channel whose values' kind isn't known".to_string()),
    },
    Kind::Object(id) => generator
      .shape(id)
      .fields
      .iter()
      .find_map(|(_, k)| uncopyable_in(generator, *k, seen)),
    Kind::Func(id) => generator
      .func_shape(id)
      .captures
      .iter()
      .find_map(|(_, k)| uncopyable_in(generator, *k, seen)),
    Kind::Union(_) => generator
      .members(kind)
      .into_iter()
      .find_map(|k| uncopyable_in(generator, k, seen)),
    Kind::Boxed(id) => uncopyable_in(generator, generator.box_inner(id), seen),
    Kind::Array(arr) => generator
      .array_elem(arr)
      .and_then(|k| uncopyable_in(generator, k, seen)),
    Kind::Map(_) => {
      let (key, value) = generator.map_parts(kind)?;
      uncopyable_in(generator, key, seen).or_else(|| uncopyable_in(generator, value, seen))
    }
    _ => None,
  }
}

impl<'ctx> Rc<'_, 'ctx> {
  /// `ds_thread_copy_<kind>(value) -> value`: a copy of `value` sharing nothing counted with it,
  /// which isn't consumed. `None` when the kind isn't counted, and the value is its own copy.
  pub(crate) fn copy(&self, kind: Kind) -> Result<Option<FunctionValue<'ctx>>, String> {
    if !self.generator.is_counted(kind) {
      return Ok(None);
    }
    if let Some(why) = uncopyable(self.generator, kind) {
      return Err(format!(
        "LLVM backend: a thread can't be given {}: it's only for the tasks",
        why
      ));
    }
    // (`ds_copy_` is the one an update makes, which gives up the original.)
    let name = format!("ds_thread_copy_{}", self.generator.code(kind));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(Some(f));
    }
    let context = self.context;
    let ty = self.generator.kind_type(kind, context);
    let f = self
      .module
      .add_function(&name, ty.fn_type(&[ty.into()], false), None);
    f.set_linkage(Linkage::Private);
    let b = context.create_builder();
    b.position_at_end(context.append_basic_block(f, "entry"));
    let v = f.get_nth_param(0).expect("value");
    let i64_t = context.i64_type();
    let ptr_t = context.ptr_type(AddressSpace::default());
    let alloc = self
      .module
      .get_function(ALLOC_RC)
      .ok_or("LLVM module is missing the runtime's ds_alloc_rc")?;
    match kind {
      Kind::Str | Kind::Bytes => {
        // A null string (a failed read) stays one; others are copied with their NUL.
        let p = v.into_pointer_value();
        let (null, copy) = (
          context.append_basic_block(f, "null"),
          context.append_basic_block(f, "copy"),
        );
        let is_null = e(b.build_is_null(p, "is_null"))?;
        e(b.build_conditional_branch(is_null, null, copy))?;
        b.position_at_end(null);
        e(b.build_return(Some(&p)))?;
        b.position_at_end(copy);
        let len = self.header_field(&b, p, 1)?;
        let size = e(b.build_int_add(len, i64_t.const_int(1, false), "size"))?;
        let to = returned(e(b.build_call(
          alloc,
          &[size.into(), len.into(), len.into()],
          "to",
        ))?)?
        .into_pointer_value();
        e(b.build_memcpy(to, 1, p, 1, size))?;
        e(b.build_return(Some(&to)))?;
      }
      Kind::Object(_) | Kind::Func(_) => {
        let parts: Vec<Kind> = match kind {
          Kind::Object(id) => self
            .generator
            .shape(id)
            .fields
            .iter()
            .map(|(_, k)| *k)
            .collect(),
          Kind::Func(id) => self
            .generator
            .func_shape(id)
            .captures
            .iter()
            .map(|(_, k)| *k)
            .collect(),
          _ => Vec::new(),
        };
        let mut s = v.into_struct_value();
        for (i, part) in parts.iter().enumerate() {
          let Some(copy) = self.copy(*part)? else {
            continue;
          };
          let x = e(b.build_extract_value(s, i as u32, "x"))?;
          let y = returned(e(b.build_call(copy, &[x.into()], "y"))?)?;
          s = e(b.build_insert_value(s, y, i as u32, "s"))?.into_struct_value();
        }
        e(b.build_return(Some(&s)))?;
      }
      Kind::Union(_) => {
        // Only the member it holds is copied; the others are left as they are, unread.
        let u = v.into_struct_value();
        let tag = e(b.build_extract_value(u, 0, "tag"))?.into_int_value();
        for (i, member) in self.generator.members(kind).iter().enumerate() {
          let Some(copy) = self.copy(*member)? else {
            continue;
          };
          let (this, next) = (
            context.append_basic_block(f, "member"),
            context.append_basic_block(f, "next"),
          );
          let is_this = e(b.build_int_compare(
            IntPredicate::EQ,
            tag,
            i64_t.const_int(i as u64, false),
            "is_this",
          ))?;
          e(b.build_conditional_branch(is_this, this, next))?;
          b.position_at_end(this);
          let x = self.generator.take_member(&b, context, kind, i, u)?;
          let y = returned(e(b.build_call(copy, &[x.into()], "y"))?)?;
          let w = self.generator.put_member(&b, context, kind, i, y)?;
          e(b.build_return(Some(&w)))?;
          b.position_at_end(next);
        }
        e(b.build_return(Some(&u)))?;
      }
      Kind::Boxed(id) => {
        let inner = self.generator.box_inner(id);
        let inner_ty = self.generator.kind_type(inner, context);
        let size = inner_ty
          .size_of()
          .ok_or("LLVM backend: a box's value has no size")?;
        let zero = i64_t.const_zero();
        let x = e(b.build_load(inner_ty, v.into_pointer_value(), "x"))?;
        let y = match self.copy(inner)? {
          Some(copy) => returned(e(b.build_call(copy, &[x.into()], "y"))?)?,
          None => x,
        };
        let to = returned(e(b.build_call(
          alloc,
          &[size.into(), zero.into(), zero.into()],
          "to",
        ))?)?
        .into_pointer_value();
        e(b.build_store(to, y))?;
        e(b.build_return(Some(&to)))?;
      }
      Kind::Array(arr) => {
        let a = v.into_struct_value();
        let data = e(b.build_extract_value(a, 0, "data"))?.into_pointer_value();
        let len = e(b.build_extract_value(a, 1, "len"))?.into_int_value();
        let Some(elem) = self.generator.array_elem(arr) else {
          // `[]`, with no elements to copy: no buffer, as `[]` has none.
          let empty_a = e(b.build_insert_value(a, ptr_t.const_null(), 0, "empty"))?;
          e(b.build_return(Some(&empty_a)))?;
          return Ok(Some(f));
        };
        let elem_ty = self.generator.kind_type(elem, context);
        let (empty, copy) = (
          context.append_basic_block(f, "empty"),
          context.append_basic_block(f, "copy"),
        );
        let none = e(b.build_int_compare(IntPredicate::EQ, len, i64_t.const_zero(), "none"))?;
        e(b.build_conditional_branch(none, empty, copy))?;
        // No elements: no buffer, as `[]` has none.
        b.position_at_end(empty);
        let empty_a = e(b.build_insert_value(a, ptr_t.const_null(), 0, "empty"))?;
        e(b.build_return(Some(&empty_a)))?;
        b.position_at_end(copy);
        let elem_size = elem_ty
          .size_of()
          .ok_or("LLVM backend: an element has no size")?;
        let bytes = e(b.build_int_mul(len, elem_size, "bytes"))?;
        let to = returned(e(b.build_call(
          alloc,
          &[bytes.into(), len.into(), len.into()],
          "to",
        ))?)?
        .into_pointer_value();
        e(b.build_memcpy(to, 8, data, 8, bytes))?;
        if let Some(copy_elem) = self.copy(elem)? {
          let start = b.get_insert_block().expect("positioned");
          let (head, body, done) = (
            context.append_basic_block(f, "each"),
            context.append_basic_block(f, "each_body"),
            context.append_basic_block(f, "done"),
          );
          e(b.build_unconditional_branch(head))?;
          b.position_at_end(head);
          let i = e(b.build_phi(i64_t, "i"))?;
          i.add_incoming(&[(&i64_t.const_zero(), start)]);
          let iv = i.as_basic_value().into_int_value();
          let more = e(b.build_int_compare(IntPredicate::ULT, iv, len, "more"))?;
          e(b.build_conditional_branch(more, body, done))?;
          b.position_at_end(body);
          let at = unsafe { e(b.build_gep(elem_ty, to, &[iv], "at"))? };
          let x = e(b.build_load(elem_ty, at, "x"))?;
          let y = returned(e(b.build_call(copy_elem, &[x.into()], "y"))?)?;
          e(b.build_store(at, y))?;
          let next = e(b.build_int_add(iv, i64_t.const_int(1, false), "next"))?;
          i.add_incoming(&[(&next, b.get_insert_block().expect("positioned"))]);
          e(b.build_unconditional_branch(head))?;
          b.position_at_end(done);
        }
        let copied = e(b.build_insert_value(a, to, 0, "copied"))?;
        e(b.build_return(Some(&copied)))?;
      }
      Kind::Channel(_) => {
        // Shared, not copied: the same channel, from now on locked, and copying what's sent.
        let carried = self
          .generator
          .channel_carries(kind)
          .ok_or("LLVM backend: a channel whose values' kind isn't known")?;
        let types = self.channel_types(carried)?;
        let share = self.thread_runtime(
          SHARE,
          context
            .void_type()
            .fn_type(&[ptr_t.into(), ptr_t.into()], false),
        );
        e(b.build_call(share, &[v.into(), types.into()], ""))?;
        e(b.build_call(self.retain_atomic()?, &[v.into()], ""))?;
        e(b.build_return(Some(&v)))?;
      }
      Kind::Map(_) => {
        let (key, value) = self
          .generator
          .map_parts(kind)
          .ok_or("LLVM backend: a map with no key or value kind")?;
        let types = self.map_types(kind)?;
        let at = |k: Kind| -> Result<BasicValueEnum<'ctx>, String> {
          Ok(match self.copy_at(k)? {
            Some(f) => f.as_global_value().as_pointer_value().into(),
            None => ptr_t.const_null().into(),
          })
        };
        let (copy_key, copy_value) = (at(key)?, at(value)?);
        let map_copy = self.module.get_function(MAP_COPY).unwrap_or_else(|| {
          let ty = ptr_t.fn_type(
            &[ptr_t.into(), ptr_t.into(), ptr_t.into(), ptr_t.into()],
            false,
          );
          let f = self.module.add_function(MAP_COPY, ty, None);
          f.set_linkage(Linkage::External);
          f
        });
        let to = returned(e(b.build_call(
          map_copy,
          &[v.into(), types.into(), copy_key.into(), copy_value.into()],
          "to",
        ))?)?;
        e(b.build_return(Some(&to)))?;
      }
      other => return Err(format!("LLVM backend: a thread can't be given {}", other)),
    }
    Ok(Some(f))
  }

  /// `ds_thread_copy_at_<kind>(ptr)`: the value at an address replaced by its copy, for a map's keys
  /// and values. `None` when the kind isn't counted.
  fn copy_at(&self, kind: Kind) -> Result<Option<FunctionValue<'ctx>>, String> {
    let Some(copy) = self.copy(kind)? else {
      return Ok(None);
    };
    let name = format!("ds_thread_copy_at_{}", self.generator.code(kind));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(Some(f));
    }
    let ptr_t = self.context.ptr_type(AddressSpace::default());
    let f = self.module.add_function(
      &name,
      self.context.void_type().fn_type(&[ptr_t.into()], false),
      Some(Linkage::Private),
    );
    let b: Builder<'ctx> = self.context.create_builder();
    b.position_at_end(self.context.append_basic_block(f, "entry"));
    let at = f.get_nth_param(0).expect("address").into_pointer_value();
    let ty = self.generator.kind_type(kind, self.context);
    let x = e(b.build_load(ty, at, "x"))?;
    let y = returned(e(b.build_call(copy, &[x.into()], "y"))?)?;
    e(b.build_store(at, y))?;
    e(b.build_return(None))?;
    Ok(Some(f))
  }
}

impl<'ctx> Rc<'_, 'ctx> {
  /// `ds_thread_finish_<task>(ptr task, i64 stored)`, which `thread.c` calls on the main
  /// thread once a job is done: the task ends with what the job put in it, or cancelled if it
  /// put nothing; then the runtime's reference to it goes.
  pub(crate) fn thread_finish(&self, task_kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let name = format!("ds_thread_finish_{}", self.generator.code(task_kind));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let context = self.context;
    let (i64_t, ptr_t) = (
      context.i64_type(),
      context.ptr_type(AddressSpace::default()),
    );
    let f = self.module.add_function(
      &name,
      context
        .void_type()
        .fn_type(&[ptr_t.into(), i64_t.into()], false),
      Some(Linkage::Private),
    );
    let b = context.create_builder();
    b.position_at_end(context.append_basic_block(f, "entry"));
    let task = f.get_nth_param(0).expect("task").into_pointer_value();
    let stored = f.get_nth_param(1).expect("stored").into_int_value();
    let tasks = super::tasks::Tasks {
      context,
      module: self.module,
    };
    let (with_value, cancelled, after) = (
      context.append_basic_block(f, "with_value"),
      context.append_basic_block(f, "cancelled"),
      context.append_basic_block(f, "after"),
    );
    let is_stored =
      e(b.build_int_compare(IntPredicate::NE, stored, i64_t.const_zero(), "is_stored"))?;
    e(b.build_conditional_branch(is_stored, with_value, cancelled))?;
    b.position_at_end(with_value);
    e(b.build_call(tasks.task_finish()?, &[task.into()], ""))?;
    e(b.build_unconditional_branch(after))?;
    b.position_at_end(cancelled);
    e(b.build_call(tasks.task_stop()?, &[task.into()], ""))?;
    e(b.build_unconditional_branch(after))?;
    b.position_at_end(after);
    if let Some(drop) = self.drop(task_kind)? {
      e(b.build_call(drop, &[task.into()], ""))?;
    }
    e(b.build_return(None))?;
    Ok(f)
  }

  /// A function of `thread.c`'s.
  pub(crate) fn thread_runtime(
    &self,
    name: &str,
    ty: inkwell::types::FunctionType<'ctx>,
  ) -> FunctionValue<'ctx> {
    self.module.get_function(name).unwrap_or_else(|| {
      let f = self.module.add_function(name, ty, None);
      f.set_linkage(Linkage::External);
      f
    })
  }
}

impl<'ctx> Rc<'_, 'ctx> {
  /// `ds_thread_done_<kind>(i64 job, value)`, on a job's thread: `value` put in the job's task,
  /// or dropped if the task's been cancelled (`thread.c`'s `ds_thread_store` decides).
  pub(crate) fn thread_done(&self, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let name = format!("ds_thread_done_{}", self.generator.code(kind));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let context = self.context;
    let (i64_t, ptr_t) = (
      context.i64_type(),
      context.ptr_type(AddressSpace::default()),
    );
    let ty = self.generator.kind_type(kind, context);
    let f = self.module.add_function(
      &name,
      context
        .void_type()
        .fn_type(&[i64_t.into(), ty.into()], false),
      Some(Linkage::Private),
    );
    let b = context.create_builder();
    b.position_at_end(context.append_basic_block(f, "entry"));
    let job = f.get_nth_param(0).expect("job").into_int_value();
    let value = f.get_nth_param(1).expect("value");
    let store = self.thread_runtime(STORE, i64_t.fn_type(&[i64_t.into()], false));
    let task_of = self.thread_runtime(TASK, ptr_t.fn_type(&[i64_t.into()], false));
    let stored = returned(e(b.build_call(store, &[job.into()], "stored"))?)?.into_int_value();
    let (put, dropped) = (
      context.append_basic_block(f, "put"),
      context.append_basic_block(f, "dropped"),
    );
    let is_stored =
      e(b.build_int_compare(IntPredicate::NE, stored, i64_t.const_zero(), "is_stored"))?;
    e(b.build_conditional_branch(is_stored, put, dropped))?;
    b.position_at_end(put);
    let task = returned(e(b.build_call(task_of, &[job.into()], "task"))?)?.into_pointer_value();
    super::tasks::write_result(self.generator, context, &b, task, kind, value)?;
    e(b.build_return(None))?;
    b.position_at_end(dropped);
    if let Some(drop) = self.drop(kind)? {
      e(b.build_call(drop, &[value.into()], ""))?;
    }
    e(b.build_return(None))?;
    Ok(f)
  }
}

/// `ds_thread_store(i64 job) -> i64`: whether the job's value goes in its task.
const STORE: &str = "ds_thread_store";
/// `ds_thread_task(i64 job) -> ptr`: the job's task.
const TASK: &str = "ds_thread_task";
/// `ds_chan_share(ptr channel, ptr types)`, of `channel.c`: threads share the channel.
const SHARE: &str = "ds_chan_share";
