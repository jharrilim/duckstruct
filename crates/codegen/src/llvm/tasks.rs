//! Tasks and the scheduler that runs them (see docs/design/async.md), generated as LLVM IR
//! into modules that use them.
//!
//! A task is a counted block (`runtime::ALLOC_RC`) whose payload is `{ i64 done, ptr
//! waiters, <result> }`: whether it has finished, the suspended coroutines waiting on it (a
//! list of `{ ptr handle, ptr next }` nodes), and its result once done. `dup` and `drop` are
//! the usual count updates; at 0 the result is dropped too (`Rc::release_task_result`).
//!
//! An async function version is an LLVM coroutine (switched-resume lowering): calling it
//! creates its task and runs the body until its first `await`, then returns the task. The
//! coroutine holds a reference to its own task until it finishes, so a task nothing else
//! holds (fire-and-forget) still completes. `await` always gives other tasks a turn, as
//! JavaScript's does: the coroutine registers on the task (or, when it's already done,
//! queues itself) and suspends.
//!
//! The scheduler is a queue of coroutine handles ready to resume. `main` runs the top
//! level, then the queue until it's empty (`ds_run`); `sync` on a task that isn't done runs
//! the queue until it is (`ds_run_until`).
//!
//! Inkwell can't represent LLVM's `token` values, which the coroutine intrinsics pass
//! between each other, so those calls go through the C API (`inkwell::llvm_sys`).

use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::intrinsics::Intrinsic;
use inkwell::llvm_sys;
use inkwell::llvm_sys::prelude::LLVMValueRef;
use inkwell::module::{Linkage, Module};
use inkwell::types::StructType;
use inkwell::values::{AsValueRef, FunctionValue, IntValue, PointerValue};
use inkwell::{AddressSpace, IntPredicate};

use super::rc::Rc;
use super::runtime::{ALLOC, ALLOC_RC, FREE};
use super::{Kind, LlvmGenerator};

fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
  r.map_err(|err| err.to_string())
}

/// The C runtime that cancels tasks, for a program that can.
pub const CANCEL_C: &str = include_str!("cancel.c");

/// Creates a task: `ds_task_new(i64 payload_bytes) -> ptr`, not done, nothing waiting,
/// count 1.
pub(crate) const TASK_NEW: &str = "ds_task_new";
/// Marks a task done and queues what waits on it: `ds_task_finish(ptr task)`.
pub(crate) const TASK_FINISH: &str = "ds_task_finish";
/// Registers a suspending coroutine on a task, or queues it if the task is done:
/// `ds_task_await(ptr task, ptr handle)`.
pub(crate) const TASK_AWAIT: &str = "ds_task_await";
/// Runs ready coroutines until none are left: `ds_run()`.
pub(crate) const RUN: &str = "ds_run";
/// Runs ready coroutines until a task is done: `ds_run_until(ptr task)`. Aborts if nothing
/// is left to run first (it could never finish).
pub(crate) const RUN_UNTIL: &str = "ds_run_until";

/// Ends a task that's been cancelled, as `ds_task_finish` does one that's done:
/// `ds_task_stop(ptr task)`.
pub(crate) const TASK_STOP: &str = "ds_task_stop";

/// What `cancel.c` is told of, and asked, in a program that can cancel tasks: in no other
/// are they declared, which is how the code here knows.
mod hooks {
  pub const STARTED: &str = "ds_task_started";
  pub const ENDED: &str = "ds_task_ended";
  pub const ENTER: &str = "ds_task_enter";
  pub const LEAVE: &str = "ds_task_leave";
  pub const CURRENT: &str = "ds_task_current";
  pub const WAITS: &str = "ds_task_waits";
  pub const STOPPED: &str = "ds_task_stopped";
  pub const LET_GO: &str = "ds_task_let_go";
  pub const ADOPT: &str = "ds_task_adopt";
  pub const LOST: &str = "ds_task_lost";
  pub const WITHIN: &str = "ds_task_within";
  pub const RACE: &str = "ds_task_race";
  pub const RACE_ADD: &str = "ds_task_race_add";
}
/// The queue's own function, which `cancel.c` calls.
pub(crate) const READY_PUSH_NODE: &str = "ds_ready_push_node";
/// A program's object needs `cancel.c` if it uses this.
pub(crate) const CANCELS: &str = hooks::STARTED;

const READY_HEAD: &str = "ds_ready_head";
const READY_TAIL: &str = "ds_ready_tail";
const READY_PUSH: &str = "ds_ready_push";
const RUN_ONE: &str = "ds_run_one";

/// In a program that starts threads, each has its own list of what's ready: a task stays on the
/// thread that started it.
pub(crate) fn one_list_each_thread(module: &Module<'_>) {
  for name in [READY_HEAD, READY_TAIL] {
    if let Some(g) = module.get_global(name) {
      g.set_thread_local_mode(Some(inkwell::ThreadLocalMode::LocalExecTLSModel));
    }
  }
}

impl LlvmGenerator<'_> {
  /// A task's payload for a result of kind `result`: `{ i64 done, ptr waiters, result }`.
  pub(crate) fn task_payload_type<'ctx>(
    &self,
    result: Kind,
    context: &'ctx Context,
  ) -> StructType<'ctx> {
    context.struct_type(
      &[
        context.i64_type().into(),
        context.ptr_type(AddressSpace::default()).into(),
        self.kind_type(result, context),
      ],
      false,
    )
  }
}

impl<'ctx> Rc<'_, 'ctx> {
  /// The function that lets go of a finished task of `kind` whose result has been read to be kept (`Op::TakeResult`). If
  /// nothing else holds the task, only its block is freed, as its result is whoever's that read it.
  pub(crate) fn take_result(&self, kind: Kind) -> Result<FunctionValue<'ctx>, String> {
    let Kind::Task(id) = kind else {
      return Err(format!("LLVM backend: a result taken from {kind}"));
    };
    let result = self.generator.task_result(id);
    let name = format!("ds_take_{}", self.generator.code(kind));
    let f = self.defined(&name, kind, |rc, b, f| {
      let task = f.get_nth_param(0).expect("task").into_pointer_value();
      let (only, shared, end) = (
        rc.context.append_basic_block(f, "only"),
        rc.context.append_basic_block(f, "shared"),
        rc.context.append_basic_block(f, "end"),
      );
      e(b.build_conditional_branch(rc.is_unique(b, task)?, only, shared))?;
      b.position_at_end(only);
      rc.free(b, task)?;
      e(b.build_unconditional_branch(end))?;
      b.position_at_end(shared);
      if let Some(dup) = rc.dup(result)? {
        let v = read_result(rc.generator, rc.context, b, task, result)?;
        e(b.build_call(dup, &[v.into()], ""))?;
      }
      let drop = rc.drop(kind)?.expect("a task is counted");
      e(b.build_call(drop, &[task.into()], ""))?;
      e(b.build_unconditional_branch(end))?;
      b.position_at_end(end);
      Ok(())
    })?;
    f.ok_or_else(|| "LLVM backend: a task isn't counted".to_string())
  }

  /// When a task's count reaches 0: its result, if it has one, is released too.
  pub(crate) fn release_task_result(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    task: PointerValue<'ctx>,
    result: Kind,
  ) -> Result<(), String> {
    let Some(drop) = self.drop(result)? else {
      return Ok(());
    };
    let payload = self.generator.task_payload_type(result, self.context);
    let done_ptr = e(b.build_struct_gep(payload, task, 0, "done_ptr"))?;
    let done = e(b.build_load(self.context.i64_type(), done_ptr, "done"))?.into_int_value();
    // (2 is one that was cancelled, with no result.)
    let is_done = e(b.build_int_compare(
      IntPredicate::EQ,
      done,
      self.context.i64_type().const_int(1, false),
      "is_done",
    ))?;
    let (yes, after) = (
      self.context.append_basic_block(f, "result"),
      self.context.append_basic_block(f, "no_result"),
    );
    e(b.build_conditional_branch(is_done, yes, after))?;
    b.position_at_end(yes);
    let slot = e(b.build_struct_gep(payload, task, 2, "result_ptr"))?;
    let ty = self.generator.kind_type(result, self.context);
    let v = e(b.build_load(ty, slot, "result"))?;
    e(b.build_call(drop, &[v.into()], ""))?;
    e(b.build_unconditional_branch(after))?;
    b.position_at_end(after);
    Ok(())
  }
}

/// Generates the task runtime into one module.
pub(crate) struct Tasks<'a, 'ctx> {
  pub(crate) context: &'ctx Context,
  pub(crate) module: &'a Module<'ctx>,
}

impl<'ctx> Tasks<'_, 'ctx> {
  fn ptr_t(&self) -> inkwell::types::PointerType<'ctx> {
    self.context.ptr_type(AddressSpace::default())
  }

  /// Declares what `cancel.c` defines, before any of the task runtime is generated.
  pub(crate) fn declare_cancelling(&self) -> Result<(), String> {
    let (ptr, f64_t) = (self.ptr_t(), self.context.f64_type());
    let void = self.context.void_type();
    for (name, ty) in [
      (hooks::STARTED, void.fn_type(&[ptr.into()], false)),
      (hooks::ENDED, void.fn_type(&[ptr.into()], false)),
      (hooks::ENTER, ptr.fn_type(&[ptr.into()], false)),
      (hooks::LEAVE, void.fn_type(&[ptr.into()], false)),
      (hooks::CURRENT, ptr.fn_type(&[], false)),
      (hooks::WAITS, void.fn_type(&[ptr.into(), ptr.into()], false)),
      (
        hooks::STOPPED,
        self.context.i32_type().fn_type(&[ptr.into()], false),
      ),
      (hooks::LET_GO, void.fn_type(&[ptr.into()], false)),
      (hooks::ADOPT, void.fn_type(&[ptr.into()], false)),
      (hooks::LOST, void.fn_type(&[ptr.into()], false)),
      (
        hooks::WITHIN,
        void.fn_type(&[ptr.into(), f64_t.into(), ptr.into()], false),
      ),
      (hooks::RACE, void.fn_type(&[ptr.into()], false)),
      (
        hooks::RACE_ADD,
        void.fn_type(&[ptr.into(), ptr.into(), f64_t.into()], false),
      ),
    ] {
      self.module.add_function(name, ty, Some(Linkage::External));
    }
    self.ready_push_node()?.set_linkage(Linkage::External);
    Ok(())
  }

  /// Calls `cancel.c`'s `name`, in a program that can cancel tasks: what it gives, if
  /// anything.
  fn hook(
    &self,
    b: &Builder<'ctx>,
    name: &str,
    args: &[inkwell::values::BasicMetadataValueEnum<'ctx>],
  ) -> Result<Option<inkwell::values::BasicValueEnum<'ctx>>, String> {
    let Some(f) = self.module.get_function(name) else {
      return Ok(None);
    };
    Ok(match e(b.build_call(f, args, ""))?.try_as_basic_value() {
      inkwell::values::ValueKind::Basic(v) => Some(v),
      _ => None,
    })
  }

  /// `Op::Stopped`: whether the running coroutine, which has waited for `task`, is to leave.
  pub(crate) fn stopped(
    &self,
    b: &Builder<'ctx>,
    task: PointerValue<'ctx>,
  ) -> Result<IntValue<'ctx>, String> {
    let stopped = self
      .hook(b, hooks::STOPPED, &[task.into()])?
      .ok_or("MIR: `stopped` in a program that can't cancel")?
      .into_int_value();
    e(b.build_int_compare(
      IntPredicate::NE,
      stopped,
      self.context.i32_type().const_zero(),
      "stopped",
    ))
  }

  /// `Op::Adopt`: the running task takes `task` as one it started.
  pub(crate) fn adopt(&self, b: &Builder<'ctx>, task: PointerValue<'ctx>) -> Result<(), String> {
    self.hook(b, hooks::ADOPT, &[task.into()]).map(|_| ())
  }

  pub(crate) fn let_go(&self, b: &Builder<'ctx>, task: PointerValue<'ctx>) -> Result<(), String> {
    self.hook(b, hooks::LET_GO, &[task.into()]).map(|_| ())
  }

  /// After waiting for `task` outside a coroutine: ends the program if it was cancelled.
  pub(crate) fn lost(&self, b: &Builder<'ctx>, task: PointerValue<'ctx>) -> Result<(), String> {
    self.hook(b, hooks::LOST, &[task.into()]).map(|_| ())
  }

  /// `Op::Within`: has `leaf` end when `task` does, or after `ms` milliseconds.
  pub(crate) fn within(
    &self,
    b: &Builder<'ctx>,
    leaf: PointerValue<'ctx>,
    ms: inkwell::values::FloatValue<'ctx>,
    task: PointerValue<'ctx>,
  ) -> Result<(), String> {
    self
      .hook(b, hooks::WITHIN, &[leaf.into(), ms.into(), task.into()])
      .map(|_| ())
  }

  /// `Op::Race`: `leaf` is a race, which ends when the first task put in it does.
  pub(crate) fn race(&self, b: &Builder<'ctx>, leaf: PointerValue<'ctx>) -> Result<(), String> {
    self.hook(b, hooks::RACE, &[leaf.into()]).map(|_| ())
  }

  /// `Op::RaceAdd`: puts `task` in race `leaf`, as its `index`th.
  pub(crate) fn race_add(
    &self,
    b: &Builder<'ctx>,
    leaf: PointerValue<'ctx>,
    task: PointerValue<'ctx>,
    index: inkwell::values::FloatValue<'ctx>,
  ) -> Result<(), String> {
    self
      .hook(
        b,
        hooks::RACE_ADD,
        &[leaf.into(), task.into(), index.into()],
      )
      .map(|_| ())
  }

  fn runtime(&self, name: &str) -> Result<FunctionValue<'ctx>, String> {
    self
      .module
      .get_function(name)
      .ok_or_else(|| format!("the runtime's {} isn't defined", name))
  }

  /// The private function `name`, defined with `body` the first time.
  fn defined(
    &self,
    name: &str,
    ty: inkwell::types::FunctionType<'ctx>,
    body: impl FnOnce(&Self, &Builder<'ctx>, FunctionValue<'ctx>) -> Result<(), String>,
  ) -> Result<FunctionValue<'ctx>, String> {
    if let Some(f) = self.module.get_function(name) {
      return Ok(f);
    }
    let f = self.module.add_function(name, ty, None);
    f.set_linkage(Linkage::Private);
    let b = self.context.create_builder();
    b.position_at_end(self.context.append_basic_block(f, "entry"));
    body(self, &b, f)?;
    Ok(f)
  }

  fn global(&self, name: &str) -> PointerValue<'ctx> {
    let g = self.module.get_global(name).unwrap_or_else(|| {
      let g = self.module.add_global(self.ptr_t(), None, name);
      g.set_initializer(&self.ptr_t().const_null());
      g.set_linkage(Linkage::Private);
      g
    });
    g.as_pointer_value()
  }

  /// A `{ ptr handle, ptr next }` node holding `handle`, with no next.
  fn node(
    &self,
    b: &Builder<'ctx>,
    handle: PointerValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let i64_t = self.context.i64_type();
    let mem = e(b.build_call(
      self.runtime(ALLOC)?,
      &[i64_t.const_int(16, false).into()],
      "node",
    ))?;
    let node = returned_ptr(mem)?;
    let node_t = self.node_type();
    e(b.build_store(
      e(b.build_struct_gep(node_t, node, 0, "handle_ptr"))?,
      handle,
    ))?;
    e(b.build_store(
      e(b.build_struct_gep(node_t, node, 1, "next_ptr"))?,
      self.ptr_t().const_null(),
    ))?;
    Ok(node)
  }

  fn node_type(&self) -> StructType<'ctx> {
    self
      .context
      .struct_type(&[self.ptr_t().into(), self.ptr_t().into()], false)
  }

  /// `ds_ready_push(ptr handle)`: queue a coroutine to resume.
  fn ready_push(&self) -> Result<FunctionValue<'ctx>, String> {
    let ty = self
      .context
      .void_type()
      .fn_type(&[self.ptr_t().into()], false);
    let push_node = self.ready_push_node()?;
    self.defined(READY_PUSH, ty, |t, b, f| {
      let handle = f.get_nth_param(0).expect("handle").into_pointer_value();
      let node = t.node(b, handle)?;
      e(b.build_call(push_node, &[node.into()], ""))?;
      e(b.build_return(None)).map(|_| ())
    })
  }

  /// `ds_ready_push_node(ptr node)`: queue a `{ handle, next }` node (with no next) as it
  /// is, so a waiter's node moves to the queue without another allocation. Every `await`
  /// then takes one node, whether or not its task was already done, which keeps the
  /// memory report's counts the same from run to run.
  fn ready_push_node(&self) -> Result<FunctionValue<'ctx>, String> {
    let ty = self
      .context
      .void_type()
      .fn_type(&[self.ptr_t().into()], false);
    self.defined(READY_PUSH_NODE, ty, |t, b, f| {
      let node = f.get_nth_param(0).expect("node").into_pointer_value();
      let (head, tail) = (t.global(READY_HEAD), t.global(READY_TAIL));
      let last = e(b.build_load(t.ptr_t(), tail, "last"))?.into_pointer_value();
      let empty = e(b.build_is_null(last, "empty"))?;
      let (first_bb, after_bb, done_bb) = (
        t.context.append_basic_block(f, "first"),
        t.context.append_basic_block(f, "after"),
        t.context.append_basic_block(f, "done"),
      );
      e(b.build_conditional_branch(empty, first_bb, after_bb))?;
      b.position_at_end(first_bb);
      e(b.build_store(head, node))?;
      e(b.build_unconditional_branch(done_bb))?;
      b.position_at_end(after_bb);
      e(b.build_store(
        e(b.build_struct_gep(t.node_type(), last, 1, "next_ptr"))?,
        node,
      ))?;
      e(b.build_unconditional_branch(done_bb))?;
      b.position_at_end(done_bb);
      e(b.build_store(tail, node))?;
      e(b.build_return(None)).map(|_| ())
    })
  }

  /// `ds_run_one() -> i1`: resume the next ready coroutine; false if there was none.
  fn run_one(&self) -> Result<FunctionValue<'ctx>, String> {
    let ty = self.context.bool_type().fn_type(&[], false);
    self.defined(RUN_ONE, ty, |t, b, f| {
      let bool_t = t.context.bool_type();
      let (head, tail) = (t.global(READY_HEAD), t.global(READY_TAIL));
      let node = e(b.build_load(t.ptr_t(), head, "node"))?.into_pointer_value();
      let empty = e(b.build_is_null(node, "empty"))?;
      let (none_bb, some_bb) = (
        t.context.append_basic_block(f, "none"),
        t.context.append_basic_block(f, "some"),
      );
      e(b.build_conditional_branch(empty, none_bb, some_bb))?;
      b.position_at_end(none_bb);
      e(b.build_return(Some(&bool_t.const_zero())))?;
      b.position_at_end(some_bb);
      let node_t = t.node_type();
      let next = e(b.build_load(
        t.ptr_t(),
        e(b.build_struct_gep(node_t, node, 1, "next_ptr"))?,
        "next",
      ))?
      .into_pointer_value();
      e(b.build_store(head, next))?;
      let last = e(b.build_is_null(next, "last"))?;
      let cleared = e(b.build_select(
        last,
        t.ptr_t().const_null(),
        e(b.build_load(t.ptr_t(), tail, "tail"))?.into_pointer_value(),
        "tail",
      ))?;
      e(b.build_store(tail, cleared))?;
      let handle = e(b.build_load(
        t.ptr_t(),
        e(b.build_struct_gep(node_t, node, 0, "handle_ptr"))?,
        "handle",
      ))?
      .into_pointer_value();
      e(b.build_call(t.runtime(FREE)?, &[node.into()], ""))?;
      let resume = intrinsic(t.module, "llvm.coro.resume", &[])?;
      // (This may be inside a task that's running, at a `sync`.)
      let running = t.hook(b, hooks::CURRENT, &[])?;
      e(b.build_call(resume, &[handle.into()], ""))?;
      if let Some(running) = running {
        t.hook(b, hooks::LEAVE, &[running.into()])?;
      }
      e(b.build_return(Some(&bool_t.const_int(1, false)))).map(|_| ())
    })
  }

  /// `ds_run()`: resume ready coroutines until none are left.
  pub(crate) fn run(&self) -> Result<FunctionValue<'ctx>, String> {
    let ty = self.context.void_type().fn_type(&[], false);
    let run_one = self.run_one()?;
    self.defined(RUN, ty, |t, b, f| {
      let (again, done) = (
        t.context.append_basic_block(f, "again"),
        t.context.append_basic_block(f, "done"),
      );
      e(b.build_unconditional_branch(again))?;
      b.position_at_end(again);
      let ran = e(b.build_call(run_one, &[], "ran"))?;
      let ran = returned_int(ran)?;
      // Nothing ready: wait for file work still going, if any.
      let idle = t.context.append_basic_block(f, "idle");
      e(b.build_conditional_branch(ran, again, idle))?;
      b.position_at_end(idle);
      t.wait_for_io(b, again, done)?;
      b.position_at_end(done);
      e(b.build_return(None)).map(|_| ())
    })
  }

  /// `ds_run_until(ptr task)`: resume ready coroutines until `task` is done.
  pub(crate) fn run_until(&self) -> Result<FunctionValue<'ctx>, String> {
    let ty = self
      .context
      .void_type()
      .fn_type(&[self.ptr_t().into()], false);
    let run_one = self.run_one()?;
    self.defined(RUN_UNTIL, ty, |t, b, f| {
      let task = f.get_nth_param(0).expect("task").into_pointer_value();
      let i64_t = t.context.i64_type();
      let (check, step, stuck, done) = (
        t.context.append_basic_block(f, "check"),
        t.context.append_basic_block(f, "step"),
        t.context.append_basic_block(f, "stuck"),
        t.context.append_basic_block(f, "done"),
      );
      e(b.build_unconditional_branch(check))?;
      b.position_at_end(check);
      let finished = e(b.build_load(i64_t, task, "done"))?.into_int_value();
      let finished =
        e(b.build_int_compare(IntPredicate::NE, finished, i64_t.const_zero(), "finished"))?;
      e(b.build_conditional_branch(finished, done, step))?;
      b.position_at_end(step);
      let ran = returned_int(e(b.build_call(run_one, &[], "ran"))?)?;
      let idle = t.context.append_basic_block(f, "idle");
      e(b.build_conditional_branch(ran, check, idle))?;
      b.position_at_end(idle);
      t.wait_for_io(b, check, stuck)?;
      // Nothing left to run, so the task can never finish.
      b.position_at_end(stuck);
      let abort = t.module.get_function("abort").unwrap_or_else(|| {
        let a = t
          .module
          .add_function("abort", t.context.void_type().fn_type(&[], false), None);
        a.set_linkage(Linkage::External);
        a
      });
      e(b.build_call(abort, &[], ""))?;
      e(b.build_unreachable())?;
      b.position_at_end(done);
      e(b.build_return(None)).map(|_| ())
    })
  }

  /// With file work still going (`llvm::io`), wait for some of it to finish and go on to
  /// `more`; with none (or no file work in the program), go to `none`.
  fn wait_for_io(
    &self,
    b: &Builder<'ctx>,
    more: inkwell::basic_block::BasicBlock<'ctx>,
    none: inkwell::basic_block::BasicBlock<'ctx>,
  ) -> Result<(), String> {
    let Some(wait) = self.module.get_function(super::io::WAIT) else {
      return e(b.build_unconditional_branch(none)).map(|_| ());
    };
    let i64_t = self.context.i64_type();
    // Those the socket runtime holds (`llvm::net`) are all, in a program with it.
    let n = match (
      self.module.get_function(super::net::PENDING),
      self.module.get_global(super::io::PENDING),
    ) {
      (Some(net_pending), _) => returned_int(e(b.build_call(net_pending, &[], "pending"))?)?,
      (None, Some(pending)) => {
        e(b.build_load(i64_t, pending.as_pointer_value(), "pending"))?.into_int_value()
      }
      (None, None) => return e(b.build_unconditional_branch(none)).map(|_| ()),
    };
    let busy = e(b.build_int_compare(IntPredicate::NE, n, i64_t.const_zero(), "busy"))?;
    let f = b
      .get_insert_block()
      .and_then(|bb| bb.get_parent())
      .expect("positioned");
    let waiting = self.context.append_basic_block(f, "wait_io");
    e(b.build_conditional_branch(busy, waiting, none))?;
    b.position_at_end(waiting);
    e(b.build_call(wait, &[], ""))?;
    e(b.build_unconditional_branch(more)).map(|_| ())
  }

  /// A `defined` that's never inlined. An async function creates, waits for and ends tasks in
  /// many places, and there a call is nothing beside what's waited for.
  fn out_of_line(
    &self,
    name: &str,
    ty: inkwell::types::FunctionType<'ctx>,
    body: impl FnOnce(&Self, &Builder<'ctx>, FunctionValue<'ctx>) -> Result<(), String>,
  ) -> Result<FunctionValue<'ctx>, String> {
    let f = self.defined(name, ty, body)?;
    super::rc::never_inline(self.context, f);
    Ok(f)
  }

  /// `ds_task_new(i64 payload_bytes) -> ptr`.
  pub(crate) fn task_new(&self) -> Result<FunctionValue<'ctx>, String> {
    let i64_t = self.context.i64_type();
    let ty = self.ptr_t().fn_type(&[i64_t.into()], false);
    self.out_of_line(TASK_NEW, ty, |t, b, f| {
      let bytes = f.get_nth_param(0).expect("bytes").into_int_value();
      let zero = i64_t.const_zero();
      let task = returned_ptr(e(b.build_call(
        t.runtime(ALLOC_RC)?,
        &[bytes.into(), zero.into(), zero.into()],
        "task",
      ))?)?;
      e(b.build_store(task, zero))?;
      let waiters =
        unsafe { e(b.build_gep(i64_t, task, &[i64_t.const_int(1, false)], "waiters"))? };
      e(b.build_store(waiters, t.ptr_t().const_null()))?;
      t.hook(b, hooks::STARTED, &[task.into()])?;
      e(b.build_return(Some(&task))).map(|_| ())
    })
  }

  /// `ds_task_finish(ptr task)`: done, and everything waiting on it is queued.
  pub(crate) fn task_finish(&self) -> Result<FunctionValue<'ctx>, String> {
    self.task_end(TASK_FINISH, 1)
  }

  /// `ds_task_stop(ptr task)`: cancelled, and everything waiting on it is queued.
  pub(crate) fn task_stop(&self) -> Result<FunctionValue<'ctx>, String> {
    self.task_end(TASK_STOP, 2)
  }

  /// The function `name`, which ends a task with `state` in its `done`.
  fn task_end(&self, name: &str, state: u64) -> Result<FunctionValue<'ctx>, String> {
    let ty = self
      .context
      .void_type()
      .fn_type(&[self.ptr_t().into()], false);
    let push = self.ready_push_node()?;
    self.out_of_line(name, ty, |t, b, f| {
      let i64_t = t.context.i64_type();
      let task = f.get_nth_param(0).expect("task").into_pointer_value();
      t.hook(b, hooks::ENDED, &[task.into()])?;
      e(b.build_store(task, i64_t.const_int(state, false)))?;
      let waiters_ptr =
        unsafe { e(b.build_gep(i64_t, task, &[i64_t.const_int(1, false)], "waiters_ptr"))? };
      let last = e(b.build_load(t.ptr_t(), waiters_ptr, "last"))?;
      e(b.build_store(waiters_ptr, t.ptr_t().const_null()))?;
      // The one that came last is first in the list: turned around, they go on in the order they came.
      let node_t = t.node_type();
      let entry = b.get_insert_block().expect("positioned");
      let (turn, turning, turned) = (
        t.context.append_basic_block(f, "turn"),
        t.context.append_basic_block(f, "turning"),
        t.context.append_basic_block(f, "turned"),
      );
      e(b.build_unconditional_branch(turn))?;
      b.position_at_end(turn);
      let left = e(b.build_phi(t.ptr_t(), "left"))?;
      let first = e(b.build_phi(t.ptr_t(), "first"))?;
      left.add_incoming(&[(&last, entry)]);
      first.add_incoming(&[(&t.ptr_t().const_null(), entry)]);
      let node = left.as_basic_value().into_pointer_value();
      let none = e(b.build_is_null(node, "none"))?;
      e(b.build_conditional_branch(none, turned, turning))?;
      b.position_at_end(turning);
      let next_ptr = e(b.build_struct_gep(node_t, node, 1, "n"))?;
      let next = e(b.build_load(t.ptr_t(), next_ptr, "next"))?;
      e(b.build_store(next_ptr, first.as_basic_value()))?;
      left.add_incoming(&[(&next, turning)]);
      first.add_incoming(&[(&node, turning)]);
      e(b.build_unconditional_branch(turn))?;
      b.position_at_end(turned);
      let first = first.as_basic_value().into_pointer_value();
      let entry = turned;
      let (head, body, done) = (
        t.context.append_basic_block(f, "head"),
        t.context.append_basic_block(f, "wake"),
        t.context.append_basic_block(f, "done"),
      );
      e(b.build_unconditional_branch(head))?;
      b.position_at_end(head);
      let node = e(b.build_phi(t.ptr_t(), "node"))?;
      node.add_incoming(&[(&first, entry)]);
      let nv = node.as_basic_value().into_pointer_value();
      let end = e(b.build_is_null(nv, "end"))?;
      e(b.build_conditional_branch(end, done, body))?;
      b.position_at_end(body);
      let next_ptr = e(b.build_struct_gep(node_t, nv, 1, "n"))?;
      let next = e(b.build_load(t.ptr_t(), next_ptr, "next"))?;
      e(b.build_store(next_ptr, t.ptr_t().const_null()))?;
      e(b.build_call(push, &[nv.into()], ""))?;
      node.add_incoming(&[(&next, body)]);
      e(b.build_unconditional_branch(head))?;
      b.position_at_end(done);
      e(b.build_return(None)).map(|_| ())
    })
  }

  /// `ds_task_await(ptr task, ptr handle)`: the coroutine `handle`, about to suspend, waits
  /// on `task`: registered on it, or queued straight away if it's already done.
  pub(crate) fn task_await(&self) -> Result<FunctionValue<'ctx>, String> {
    let ty = self
      .context
      .void_type()
      .fn_type(&[self.ptr_t().into(), self.ptr_t().into()], false);
    let push = self.ready_push()?;
    self.out_of_line(TASK_AWAIT, ty, |t, b, f| {
      let i64_t = t.context.i64_type();
      let task = f.get_nth_param(0).expect("task").into_pointer_value();
      let handle = f.get_nth_param(1).expect("handle").into_pointer_value();
      let done = e(b.build_load(i64_t, task, "done"))?.into_int_value();
      let done = e(b.build_int_compare(IntPredicate::NE, done, i64_t.const_zero(), "is_done"))?;
      let (ready, wait) = (
        t.context.append_basic_block(f, "ready"),
        t.context.append_basic_block(f, "wait"),
      );
      e(b.build_conditional_branch(done, ready, wait))?;
      b.position_at_end(ready);
      e(b.build_call(push, &[handle.into()], ""))?;
      e(b.build_return(None))?;
      b.position_at_end(wait);
      t.hook(b, hooks::WAITS, &[task.into(), handle.into()])?;
      let node = t.node(b, handle)?;
      let waiters_ptr =
        unsafe { e(b.build_gep(i64_t, task, &[i64_t.const_int(1, false)], "waiters_ptr"))? };
      let first = e(b.build_load(t.ptr_t(), waiters_ptr, "first"))?;
      e(b.build_store(
        e(b.build_struct_gep(t.node_type(), node, 1, "next_ptr"))?,
        first,
      ))?;
      e(b.build_store(waiters_ptr, node))?;
      e(b.build_return(None)).map(|_| ())
    })
  }
}

fn returned_ptr(call: inkwell::values::CallSiteValue<'_>) -> Result<PointerValue<'_>, String> {
  match call.try_as_basic_value() {
    inkwell::values::ValueKind::Basic(v) => Ok(v.into_pointer_value()),
    _ => Err("a runtime call returned no value".to_string()),
  }
}

fn returned_int(call: inkwell::values::CallSiteValue<'_>) -> Result<IntValue<'_>, String> {
  match call.try_as_basic_value() {
    inkwell::values::ValueKind::Basic(v) => Ok(v.into_int_value()),
    _ => Err("a runtime call returned no value".to_string()),
  }
}

/// The declaration of LLVM intrinsic `name` (with overload types `types`).
pub(crate) fn intrinsic<'ctx>(
  module: &Module<'ctx>,
  name: &str,
  types: &[inkwell::types::BasicTypeEnum<'ctx>],
) -> Result<FunctionValue<'ctx>, String> {
  Intrinsic::find(name)
    .and_then(|i| i.get_declaration(module, types))
    .ok_or_else(|| format!("LLVM has no intrinsic {}", name))
}

/// A call to `f` through the C API, for intrinsics taking or giving `token`s.
fn raw_call(b: &Builder<'_>, f: FunctionValue<'_>, args: &[LLVMValueRef]) -> LLVMValueRef {
  let mut args = args.to_vec();
  unsafe {
    let ty = llvm_sys::core::LLVMGlobalGetValueType(f.as_value_ref());
    llvm_sys::core::LLVMBuildCall2(
      b.as_mut_ptr(),
      ty,
      f.as_value_ref(),
      args.as_mut_ptr(),
      args.len() as u32,
      c"".as_ptr(),
    )
  }
}

/// What a coroutine's code needs from its start: its handle, its task, and the
/// blocks that end it (freeing the frame) and that return to whoever resumed it.
#[derive(Clone, Copy)]
pub(crate) struct Coroutine<'ctx> {
  pub(crate) handle: PointerValue<'ctx>,
  pub(crate) task: PointerValue<'ctx>,
  pub(crate) result: Kind,
  pub(crate) cleanup: inkwell::basic_block::BasicBlock<'ctx>,
  pub(crate) suspend: inkwell::basic_block::BasicBlock<'ctx>,
}

/// Starts coroutine `f` in its (empty) entry block: marks it a coroutine, creates its task
/// (one reference for the caller, one the coroutine keeps until it finishes) and its frame,
/// and adds the blocks that end it. Leaves the builder at the end of the entry block.
///
/// `has_vectors` if anything in it is one, which LLVM may keep in the frame. It reads one there as one that's at a
/// multiple of its size, so the frame is put at one of the most that anything in it needs, somewhere in a block with
/// room for that. Where the block starts is in the word before it.
#[allow(clippy::too_many_arguments)]
pub(crate) fn begin_coroutine<'ctx>(
  generator: &LlvmGenerator<'_>,
  context: &'ctx Context,
  module: &Module<'ctx>,
  b: &Builder<'ctx>,
  f: FunctionValue<'ctx>,
  result: Kind,
  has_vectors: bool,
) -> Result<Coroutine<'ctx>, String> {
  let kind = inkwell::attributes::Attribute::get_named_enum_kind_id("presplitcoroutine");
  f.add_attribute(
    inkwell::attributes::AttributeLoc::Function,
    context.create_enum_attribute(kind, 0),
  );
  let tasks = Tasks { context, module };
  let ptr_t = context.ptr_type(AddressSpace::default());
  let i64_t = context.i64_type();
  let i32_t = context.i32_type();
  let payload = generator.task_payload_type(result, context);
  let bytes = payload.size_of().expect("sized payload");
  let task = returned_ptr(e(b.build_call(tasks.task_new()?, &[bytes.into()], "task"))?)?;
  let rc = Rc {
    generator,
    context,
    module,
  };
  e(b.build_call(rc.retain()?, &[task.into()], ""))?;
  // What was running goes on being, once this first waits or ends. (Gone on with later,
  // from the queue, it's the queue that puts that back, over what's put back here.)
  let before = tasks.hook(b, hooks::ENTER, &[task.into()])?;
  // The task is the coroutine's promise: a slot in its frame, which LLVM treats as
  // reachable from outside. Without that, the task would only escape on the path that
  // returns it, and on the path that resumes LLVM would assume nothing else changed it (and
  // never see the coroutines that started waiting on it).
  let promise = e(b.build_alloca(ptr_t, "promise"))?;
  e(b.build_store(promise, task))?;
  let null = ptr_t.const_null().as_value_ref();
  let id = raw_call(
    b,
    intrinsic(module, "llvm.coro.id", &[])?,
    &[
      i32_t.const_int(8, false).as_value_ref(),
      promise.as_value_ref(),
      null,
      null,
    ],
  );
  let size = raw_call(
    b,
    intrinsic(module, "llvm.coro.size", &[i64_t.into()])?,
    &[],
  );
  let size = unsafe { IntValue::new(size) };
  let multiple = has_vectors
    .then(|| {
      let align = intrinsic(module, "llvm.coro.align", &[i64_t.into()])?;
      Ok::<_, String>(unsafe { IntValue::new(raw_call(b, align, &[])) })
    })
    .transpose()?;
  let size = match multiple {
    Some(multiple) => e(b.build_int_add(size, multiple, "with_room"))?,
    None => size,
  };
  let mut mem = returned_ptr(e(b.build_call(
    tasks.runtime(ALLOC)?,
    &[size.into()],
    "frame",
  ))?)?;
  let word_before = [i64_t.const_int(8, false).const_neg()];
  if let Some(multiple) = multiple {
    // The next multiple after the block's start, which is a word further at least, as all it's a multiple of is.
    let start = e(b.build_ptr_to_int(mem, i64_t, "start"))?;
    let past = e(b.build_int_add(start, multiple, "past"))?;
    let down = e(b.build_int_neg(multiple, "down"))?;
    let frame = e(b.build_and(past, down, "aligned"))?;
    let by = e(b.build_int_sub(frame, start, "by"))?;
    let i8_t = context.i8_type();
    // SAFETY: the block has this many bytes more than the frame.
    let frame = e(unsafe { b.build_in_bounds_gep(i8_t, mem, &[by], "frame") })?;
    // SAFETY: the word before that is in the block too.
    let before = e(unsafe { b.build_in_bounds_gep(i8_t, frame, &word_before, "block") })?;
    e(b.build_store(before, mem))?;
    mem = frame;
  }
  let handle = raw_call(
    b,
    intrinsic(module, "llvm.coro.begin", &[])?,
    &[id, mem.as_value_ref()],
  );
  let handle = unsafe { PointerValue::new(handle) };
  let cleanup = context.append_basic_block(f, "coro_cleanup");
  let suspend = context.append_basic_block(f, "coro_suspend");
  let at = b.get_insert_block().expect("positioned");
  b.position_at_end(cleanup);
  let mem = raw_call(
    b,
    intrinsic(module, "llvm.coro.free", &[])?,
    &[id, handle.as_value_ref()],
  );
  let mut mem = unsafe { PointerValue::new(mem) };
  if has_vectors {
    // SAFETY: as where it was written.
    let before =
      e(unsafe { b.build_in_bounds_gep(context.i8_type(), mem, &word_before, "block") })?;
    mem = e(b.build_load(ptr_t, before, "block"))?.into_pointer_value();
  }
  e(b.build_call(tasks.runtime(FREE)?, &[mem.into()], ""))?;
  e(b.build_unconditional_branch(suspend))?;
  b.position_at_end(suspend);
  let none =
    unsafe { llvm_sys::core::LLVMConstNull(llvm_sys::core::LLVMTokenTypeInContext(context.raw())) };
  raw_call(
    b,
    intrinsic(module, "llvm.coro.end", &[])?,
    &[
      handle.as_value_ref(),
      context.bool_type().const_zero().as_value_ref(),
      none,
    ],
  );
  if let Some(before) = before {
    tasks.hook(b, hooks::LEAVE, &[before.into()])?;
  }
  e(b.build_return(Some(&task)))?;
  b.position_at_end(at);
  Ok(Coroutine {
    handle,
    task,
    result,
    cleanup,
    suspend,
  })
}

/// `await task` in coroutine `co`: register on `task` (or queue to resume at once if it's
/// done), suspend, and once resumed read its result (borrowed: the ownership pass `dup`s
/// it). Leaves the builder in the block after the resume.
pub(crate) fn emit_await<'ctx>(
  generator: &LlvmGenerator<'_>,
  context: &'ctx Context,
  module: &Module<'ctx>,
  b: &Builder<'ctx>,
  co: &Coroutine<'ctx>,
  task: PointerValue<'ctx>,
  result: Kind,
) -> Result<inkwell::values::BasicValueEnum<'ctx>, String> {
  emit_suspend(context, module, b, co, task)?;
  read_result(generator, context, b, task, result)
}

/// `await`'s first part: `co` waits for `task`, without reading its result.
pub(crate) fn emit_suspend<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  b: &Builder<'ctx>,
  co: &Coroutine<'ctx>,
  task: PointerValue<'ctx>,
) -> Result<(), String> {
  let f = b
    .get_insert_block()
    .and_then(|bb| bb.get_parent())
    .ok_or("`await` outside a function")?;
  let tasks = Tasks { context, module };
  e(b.build_call(tasks.task_await()?, &[task.into(), co.handle.into()], ""))?;
  let none =
    unsafe { llvm_sys::core::LLVMConstNull(llvm_sys::core::LLVMTokenTypeInContext(context.raw())) };
  let state = raw_call(
    b,
    intrinsic(module, "llvm.coro.suspend", &[])?,
    &[none, context.bool_type().const_zero().as_value_ref()],
  );
  let state = unsafe { IntValue::new(state) };
  let resumed = context.append_basic_block(f, "resumed");
  let i8_t = context.i8_type();
  e(b.build_switch(
    state,
    co.suspend,
    &[
      (i8_t.const_zero(), resumed),
      (i8_t.const_int(1, false), co.cleanup),
    ],
  ))?;
  b.position_at_end(resumed);
  tasks.hook(b, hooks::ENTER, &[co.task.into()]).map(|_| ())
}

/// `task`'s result (once it's done).
pub(crate) fn read_result<'ctx>(
  generator: &LlvmGenerator<'_>,
  context: &'ctx Context,
  b: &Builder<'ctx>,
  task: PointerValue<'ctx>,
  result: Kind,
) -> Result<inkwell::values::BasicValueEnum<'ctx>, String> {
  let payload = generator.task_payload_type(result, context);
  let slot = e(b.build_struct_gep(payload, task, 2, "result_ptr"))?;
  e(b.build_load(generator.kind_type(result, context), slot, "result"))
}

/// Stores `value` as `task`'s result.
pub(crate) fn write_result<'ctx>(
  generator: &LlvmGenerator<'_>,
  context: &'ctx Context,
  b: &Builder<'ctx>,
  task: PointerValue<'ctx>,
  result: Kind,
  value: inkwell::values::BasicValueEnum<'ctx>,
) -> Result<(), String> {
  let payload = generator.task_payload_type(result, context);
  let slot = e(b.build_struct_gep(payload, task, 2, "result_ptr"))?;
  e(b.build_store(slot, value)).map(|_| ())
}
