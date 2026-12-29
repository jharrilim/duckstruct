//! Threads, for the `thread` module (see docs/design/threads.md): a pool of them, kept by a C
//! runtime, `thread.c`, which a program that starts one is linked with.
//!
//! A thread and the tasks share values (docs/design/sharing.md): nothing changes one that something
//! else holds, and in a program that starts a thread every count is changed atomically (`rc.rs`).
//!
//! - What a thread's function captures is given to it as it would be to any function that's kept,
//!   and the thread lets go of it once it's done.
//! - What the function returns is moved into the task. A block freed on another thread than the one
//!   that made it goes from there to those that need one (`runtime::share_pool`).
//! - A channel is one block they all change, under a lock (`channel.c`).
//! - Each thread runs a loop of its own for the tasks its function starts, as the main thread does
//!   (docs/design/http-threads.md). A task stays on the thread that started it, and so does what
//!   the system keeps for one (a connection, a database): a thread can't be given either ([`unshareable`]).

use inkwell::module::Linkage;
use inkwell::values::{BasicValueEnum, FunctionValue, ValueKind};
use inkwell::{AddressSpace, IntPredicate};

use super::rc::Rc;
use super::Kind;

/// The C runtime, which a program that starts a thread is linked with.
pub const RUNTIME_C: &str = include_str!("thread.c");
/// How many processors there are.
pub const PROCESSORS_C: &str = include_str!("processors.c");

/// `ds_thread_start(ptr task, ptr entry, ptr work)`: runs `entry(work, id, task)` on a thread.
pub(crate) const START: &str = "ds_thread_start";
/// `ds_thread_stopping(double id) -> i1`: whether the running thread's task has been
/// cancelled.
pub(crate) const STOPPING: &str = "ds_thread_stopping";
/// `i64 ds_thread_processors()`: how many the program may use.
pub(crate) const PROCESSORS: &str = "ds_thread_processors";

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

/// The library's structs that name something kept for one thread's tasks, and what to say of each.
const KEPT: [(&str, &str); 14] = [
  ("net/Connection", "a connection"),
  ("net/Listener", "a listener"),
  ("net/Socket", "a UDP socket"),
  ("websocket/WebSocket", "a WebSocket"),
  ("sqlite/Db", "a database"),
  ("window/Window", "a window"),
  ("audio/Speakers", "speakers"),
  ("audio/Playing", "a sound that's playing"),
  ("audio/Microphone", "a microphone"),
  ("hid/Device", "a device"),
  ("usb/Device", "a device"),
  ("os/Child", "a program that was started"),
  ("os/Reader", "what a program writes"),
  ("os/Stdin", "stdin"),
];

/// What in a value of `kind` can't be given to another thread, if anything.
pub(crate) fn unshareable(generator: &super::LlvmGenerator<'_>, kind: Kind) -> Option<String> {
  let mut seen = Vec::new();
  unshareable_in(generator, kind, false, &mut seen)
}

/// What in a value of `kind` can't be used by a thread that's started where it is (by what the
/// thread's function captures, or the program's top level), if anything. A listener can (`net.c`), as
/// the thread that made it isn't done before those it started.
pub(crate) fn unlendable(generator: &super::LlvmGenerator<'_>, kind: Kind) -> Option<String> {
  let mut seen = Vec::new();
  unshareable_in(generator, kind, true, &mut seen)
}

fn unshareable_in(
  generator: &super::LlvmGenerator<'_>,
  kind: Kind,
  lent: bool,
  seen: &mut Vec<(Kind, bool)>,
) -> Option<String> {
  if seen.contains(&(kind, lent)) {
    return None;
  }
  seen.push((kind, lent));
  match kind {
    Kind::Task(_) => Some("a task".to_string()),
    Kind::Channel(_) => match generator.channel_carries(kind) {
      // (What's sent may be kept by a thread for longer than its maker is there.)
      Some(carried) => unshareable_in(generator, carried, false, seen),
      None => Some("a channel whose values' kind isn't known".to_string()),
    },
    Kind::Object(id) => {
      let shape = generator.shape(id);
      if lent && shape.name.as_deref() == Some("net/Listener") {
        return None;
      }
      let kept = KEPT
        .iter()
        .find(|(name, _)| shape.name.as_deref() == Some(name));
      match kept {
        Some((_, what)) => Some(what.to_string()),
        None => shape
          .fields
          .iter()
          .find_map(|(_, k)| unshareable_in(generator, *k, lent, seen)),
      }
    }
    Kind::Func(id) => generator
      .func_shape(id)
      .captures
      .iter()
      .find_map(|(_, k)| unshareable_in(generator, *k, lent, seen)),
    Kind::Union(_) => generator
      .members(kind)
      .into_iter()
      .find_map(|k| unshareable_in(generator, k, lent, seen)),
    Kind::Boxed(id) => unshareable_in(generator, generator.box_inner(id), lent, seen),
    Kind::Array(arr) => generator
      .array_elem(arr)
      .and_then(|k| unshareable_in(generator, k, lent, seen)),
    Kind::Map(_) => {
      let (key, value) = generator.map_parts(kind)?;
      unshareable_in(generator, key, lent, seen)
        .or_else(|| unshareable_in(generator, value, lent, seen))
    }
    _ => None,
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
