//! File reads and writes in the background (see docs/design/async.md): `file::read` and
//! `file::write` in async code hand a job to a helper thread and give a task that finishes
//! when the job does. Operating systems can't wait on regular files (`epoll` reports them
//! always ready), so, as libuv does, a thread makes the blocking call.
//!
//! - A job is `{ i64 kind, ptr path, ptr contents, ptr task, ptr text, double number, ptr
//!   next }` (`kind` 0 reads, 1 writes). The main thread takes a reference to the path,
//!   contents and task for it, and releases them when the job is done, so reference counts
//!   are only ever changed on the main thread.
//! - The helper thread (started by the first job) waits for jobs, runs the stdlib's
//!   blocking `f_file_read`/`f_file___write` (the read allocates its string; the memory report's
//!   counters are atomic for that), puts each finished job on the done list, and then
//!   writes a byte to a pipe.
//! - When nothing is ready to run, the scheduler waits for finished jobs (`ds_io_wait`):
//!   it `poll()`s the pipe's read end, empties it, and takes the done list. Each job's
//!   result goes into its task, which finishes, waking what waits on it. `poll()` is
//!   what sockets will be waited with too (docs/design/net.md), so one wait can cover
//!   both.
//!
//! In a program with the socket runtime (`net.c`), that does everything but the file work itself, as
//! it does for `files.c`: a job is given to one of its helper threads (`ds_loop_help`), and comes
//! back to the loop that asked for it. The rest of this is for a program without.
//!
//! One mutex guards both lists, and the helper waits for work on a condition variable.
//! A job is listed before its byte is written, and the main thread reads the pipe before
//! taking the list, so no finished job is missed. A byte read after its job was already
//! taken only makes one wait find an empty list and wait again.

use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::{Linkage, Module};
use inkwell::types::StructType;
use inkwell::values::{BasicMetadataValueEnum, FunctionValue, IntValue, PointerValue};
use inkwell::{AddressSpace, IntPredicate};

use super::rc::Rc;
use super::runtime::{ALLOC, FREE};
use super::tasks::Tasks;
use super::{Kind, LlvmGenerator};

fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
  r.map_err(|err| err.to_string())
}

/// Hands a job to the helper thread: `ds_io_submit(i64 kind, ptr path, ptr contents, ptr
/// task)`. The caller has already taken the references the job keeps.
pub(crate) const SUBMIT: &str = "ds_io_submit";
/// Waits for at least one job to finish and completes the finished ones: `ds_io_wait()`.
pub(crate) const WAIT: &str = "ds_io_wait";
/// Jobs handed over and not yet completed: an `i64` the scheduler checks. Only in a program without
/// `net.c`, which counts its own.
pub(crate) const PENDING: &str = "ds_io_pending";

/// `net.c`'s: has helper thread `which` do `run(job)`, and then the loop that asks for it
/// `open(job)`: `ds_loop_help(i64 which, ptr job, ptr run, ptr open)`. A job starts with a `letter`.
const HELP: &str = "ds_loop_help";
/// The helper these jobs are for: `net.c`'s `READS`.
const HELPER: u64 = 3;
const HOLD: &str = "ds_net_hold";
const RELEASE: &str = "ds_net_release";
const RUN: &str = "ds_io_run";
const OPEN: &str = "ds_io_open";

const WORKER: &str = "ds_io_worker";
const STARTED: &str = "ds_io_started";
const MUTEX: &str = "ds_io_mutex";
const WORK: &str = "ds_io_work";
/// The pipe the helper writes a byte to for each finished job: its ends' descriptors.
const PIPE_READ: &str = "ds_io_pipe_read";
const PIPE_WRITE: &str = "ds_io_pipe_write";
/// The byte written.
const BYTE: &str = "ds_io_byte";
const WORK_HEAD: &str = "ds_io_work_head";
const WORK_TAIL: &str = "ds_io_work_tail";
const DONE_HEAD: &str = "ds_io_done_head";
/// The done list one wait took, for its completing (only the main thread uses it).
const TAKEN: &str = "ds_io_taken";

/// Bytes for a `pthread_mutex_t` or `pthread_cond_t`: more than any platform uses (macOS's
/// mutex is 64).
const SYNC_BYTES: u64 = 128;

/// `fcntl()`'s command and flag for a descriptor that the programs this one starts don't get,
/// the same on Linux and macOS.
const F_SETFD: u64 = 2;
const FD_CLOEXEC: u64 = 1;
/// `poll()`'s "can read" event, the same on Linux and macOS.
const POLLIN: u64 = 1;
/// How many of the pipe's bytes one wait reads: any number empties it eventually.
const DRAIN_BYTES: u64 = 64;

const READ: u64 = 0;
const WRITE: u64 = 1;

/// Generates the I/O runtime into one module.
pub(crate) struct Io<'a, 'ctx> {
  pub(crate) generator: &'a LlvmGenerator<'a>,
  pub(crate) context: &'ctx Context,
  pub(crate) module: &'a Module<'ctx>,
}

impl<'ctx> Io<'_, 'ctx> {
  fn ptr_t(&self) -> inkwell::types::PointerType<'ctx> {
    self.context.ptr_type(AddressSpace::default())
  }

  /// Whether the program has `net.c`, which then does the waiting.
  fn has_net(&self) -> bool {
    self.module.get_function(super::net::WAIT).is_some()
  }

  fn job_type(&self) -> StructType<'ctx> {
    let (i64_t, ptr_t) = (self.context.i64_type(), self.ptr_t());
    let own: [inkwell::types::BasicTypeEnum<'ctx>; 6] = [
      i64_t.into(),
      ptr_t.into(),
      ptr_t.into(),
      ptr_t.into(),
      ptr_t.into(),
      self.context.f64_type().into(),
    ];
    if self.has_net() {
      // `net.c`'s `letter`: `{ next, run, open, to, awaited }`.
      let letter: [inkwell::types::BasicTypeEnum<'ctx>; 5] = [
        ptr_t.into(),
        ptr_t.into(),
        ptr_t.into(),
        ptr_t.into(),
        i64_t.into(),
      ];
      let letter = self.context.struct_type(&letter, false);
      return self
        .context
        .struct_type(&[&[letter.into()], &own[..]].concat(), false);
    }
    self
      .context
      .struct_type(&[&own[..], &[ptr_t.into()]].concat(), false)
  }

  fn libc(&self, name: &str, ty: inkwell::types::FunctionType<'ctx>) -> FunctionValue<'ctx> {
    self.module.get_function(name).unwrap_or_else(|| {
      let f = self.module.add_function(name, ty, None);
      f.set_linkage(Linkage::External);
      f
    })
  }

  fn global(&self, name: &str, ty: inkwell::types::BasicTypeEnum<'ctx>) -> PointerValue<'ctx> {
    let g = self.module.get_global(name).unwrap_or_else(|| {
      let g = self.module.add_global(ty, None, name);
      g.set_initializer(&ty.const_zero());
      g.set_linkage(Linkage::Private);
      g
    });
    g.as_pointer_value()
  }

  fn ptr_global(&self, name: &str) -> PointerValue<'ctx> {
    self.global(name, self.ptr_t().into())
  }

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

  fn call(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    args: &[BasicMetadataValueEnum<'ctx>],
  ) -> Result<Option<inkwell::values::BasicValueEnum<'ctx>>, String> {
    let site = e(b.build_call(f, args, ""))?;
    Ok(match site.try_as_basic_value() {
      inkwell::values::ValueKind::Basic(v) => Some(v),
      _ => None,
    })
  }

  fn lock(&self, b: &Builder<'ctx>) -> Result<PointerValue<'ctx>, String> {
    let i32_t = self.context.i32_type();
    let mutex =
      e(b.build_load(self.ptr_t(), self.ptr_global(MUTEX), "mutex"))?.into_pointer_value();
    let lock = self.libc(
      "pthread_mutex_lock",
      i32_t.fn_type(&[self.ptr_t().into()], false),
    );
    self.call(b, lock, &[mutex.into()])?;
    Ok(mutex)
  }

  fn unlock(&self, b: &Builder<'ctx>, mutex: PointerValue<'ctx>) -> Result<(), String> {
    let i32_t = self.context.i32_type();
    let unlock = self.libc(
      "pthread_mutex_unlock",
      i32_t.fn_type(&[self.ptr_t().into()], false),
    );
    self.call(b, unlock, &[mutex.into()]).map(|_| ())
  }

  /// `pthread_cond_wait(cond, mutex)` on the condition variable in global `cond`.
  fn wait_on(
    &self,
    b: &Builder<'ctx>,
    cond: &str,
    mutex: PointerValue<'ctx>,
  ) -> Result<(), String> {
    let i32_t = self.context.i32_type();
    let c = e(b.build_load(self.ptr_t(), self.ptr_global(cond), "cond"))?;
    let wait = self.libc(
      "pthread_cond_wait",
      i32_t.fn_type(&[self.ptr_t().into(), self.ptr_t().into()], false),
    );
    self.call(b, wait, &[c.into(), mutex.into()]).map(|_| ())
  }

  /// The `i32` descriptor in global `name`.
  fn fd(&self, b: &Builder<'ctx>, name: &str) -> Result<IntValue<'ctx>, String> {
    let i32_t = self.context.i32_type();
    let at = self.global(name, i32_t.into());
    Ok(e(b.build_load(i32_t, at, "fd"))?.into_int_value())
  }

  fn signal(&self, b: &Builder<'ctx>, cond: &str) -> Result<(), String> {
    let i32_t = self.context.i32_type();
    let c = e(b.build_load(self.ptr_t(), self.ptr_global(cond), "cond"))?;
    let signal = self.libc(
      "pthread_cond_signal",
      i32_t.fn_type(&[self.ptr_t().into()], false),
    );
    self.call(b, signal, &[c.into()]).map(|_| ())
  }

  fn field(
    &self,
    b: &Builder<'ctx>,
    job: PointerValue<'ctx>,
    i: u32,
  ) -> Result<PointerValue<'ctx>, String> {
    // (After the `letter`, if there's one.)
    let at = i + u32::from(self.has_net());
    e(b.build_struct_gep(self.job_type(), job, at, "job_field"))
  }

  /// `ds_io_run(ptr job)`: does a job, on the helper thread.
  fn run(&self) -> Result<FunctionValue<'ctx>, String> {
    let ty = self
      .context
      .void_type()
      .fn_type(&[self.ptr_t().into()], false);
    self.defined(RUN, ty, |io, b, f| {
      let (ctx, ptr_t) = (io.context, io.ptr_t());
      let job = f.get_nth_param(0).expect("job").into_pointer_value();
      let kind = e(b.build_load(ctx.i64_type(), io.field(b, job, 0)?, "kind"))?.into_int_value();
      let path = e(b.build_load(ptr_t, io.field(b, job, 1)?, "path"))?;
      let is_read = e(b.build_int_compare(
        IntPredicate::EQ,
        kind,
        ctx.i64_type().const_int(READ, false),
        "is_read",
      ))?;
      let [read, write, ran] = ["read", "write", "ran"].map(|n| ctx.append_basic_block(f, n));
      e(b.build_conditional_branch(is_read, read, write))?;
      b.position_at_end(read);
      let f_read = io
        .module
        .get_function("f_file_read")
        .ok_or("the stdlib's f_file_read isn't defined")?;
      let text = io
        .call(b, f_read, &[path.into()])?
        .ok_or("f_file_read gave no value")?;
      e(b.build_store(io.field(b, job, 4)?, text))?;
      e(b.build_unconditional_branch(ran))?;
      b.position_at_end(write);
      let f_write = io
        .module
        .get_function("f_file___write")
        .ok_or("the stdlib's f_file___write isn't defined")?;
      let contents = e(b.build_load(ptr_t, io.field(b, job, 2)?, "contents"))?;
      let n = io
        .call(b, f_write, &[path.into(), contents.into()])?
        .ok_or("f_write gave no value")?;
      e(b.build_store(io.field(b, job, 5)?, n))?;
      e(b.build_unconditional_branch(ran))?;
      b.position_at_end(ran);
      e(b.build_return(None)).map(|_| ())
    })
  }

  /// `ds_io_open(ptr job)`: a job is done, back on the loop that asked for it (`net.c`).
  fn open(&self) -> Result<FunctionValue<'ctx>, String> {
    let ty = self
      .context
      .void_type()
      .fn_type(&[self.ptr_t().into()], false);
    self.defined(OPEN, ty, |io, b, f| {
      let job = f.get_nth_param(0).expect("job").into_pointer_value();
      io.complete(b, f, job)?;
      let free = io
        .module
        .get_function(FREE)
        .ok_or("ds_free isn't defined")?;
      io.call(b, free, &[job.into()])?;
      let release = io.libc(RELEASE, io.context.void_type().fn_type(&[], false));
      io.call(b, release, &[])?;
      e(b.build_return(None)).map(|_| ())
    })
  }

  /// `ds_io_worker(ptr) -> ptr`: the helper thread. Forever: take the next job (waiting
  /// for one), run it, and put it on the done list.
  fn worker(&self) -> Result<FunctionValue<'ctx>, String> {
    let ty = self.ptr_t().fn_type(&[self.ptr_t().into()], false);
    let run = self.run()?;
    self.defined(WORKER, ty, |io, b, f| {
      let ptr_t = io.ptr_t();
      let ctx = io.context;
      let [take, wait, got] = ["take", "wait", "got"].map(|n| ctx.append_basic_block(f, n));
      e(b.build_unconditional_branch(take))?;
      // Take a job, waiting while there's none.
      b.position_at_end(take);
      let mutex = io.lock(b)?;
      let head = io.ptr_global(WORK_HEAD);
      let job = e(b.build_load(ptr_t, head, "job"))?.into_pointer_value();
      let none = e(b.build_is_null(job, "none"))?;
      e(b.build_conditional_branch(none, wait, got))?;
      b.position_at_end(wait);
      io.wait_on(b, WORK, mutex)?;
      io.unlock(b, mutex)?;
      e(b.build_unconditional_branch(take))?;
      b.position_at_end(got);
      let next_ptr = io.field(b, job, 6)?;
      let next = e(b.build_load(ptr_t, next_ptr, "next"))?.into_pointer_value();
      e(b.build_store(head, next))?;
      let last = e(b.build_is_null(next, "last"))?;
      let tail = io.ptr_global(WORK_TAIL);
      let old_tail = e(b.build_load(ptr_t, tail, "tail"))?.into_pointer_value();
      let new_tail = e(b.build_select(last, ptr_t.const_null(), old_tail, "new_tail"))?;
      e(b.build_store(tail, new_tail))?;
      io.unlock(b, mutex)?;
      io.call(b, run, &[job.into()])?;
      // Done: onto the done list (in any order), and then a byte down the pipe to tell
      // the main thread.
      let mutex = io.lock(b)?;
      let done_head = io.ptr_global(DONE_HEAD);
      let first = e(b.build_load(ptr_t, done_head, "first"))?;
      e(b.build_store(io.field(b, job, 6)?, first))?;
      e(b.build_store(done_head, job))?;
      io.unlock(b, mutex)?;
      let i64_t = ctx.i64_type();
      let write = io.libc(
        "write",
        i64_t.fn_type(&[ctx.i32_type().into(), ptr_t.into(), i64_t.into()], false),
      );
      let fd = io.fd(b, PIPE_WRITE)?;
      let byte = io.global(BYTE, ctx.i8_type().into());
      io.call(
        b,
        write,
        &[fd.into(), byte.into(), i64_t.const_int(1, false).into()],
      )?;
      e(b.build_unconditional_branch(take)).map(|_| ())
    })
  }

  /// `ds_io_start()`: the first time, set up the lists' mutex, the helper's condition
  /// variable and the pipe, and start the helper thread.
  fn start(&self) -> Result<FunctionValue<'ctx>, String> {
    let ty = self.context.void_type().fn_type(&[], false);
    let worker = self.worker()?;
    self.defined("ds_io_start", ty, |io, b, f| {
      let ctx = io.context;
      let (i64_t, i32_t, ptr_t) = (ctx.i64_type(), ctx.i32_type(), io.ptr_t());
      let started = io.global(STARTED, i64_t.into());
      let was = e(b.build_load(i64_t, started, "was"))?.into_int_value();
      let fresh = e(b.build_int_compare(IntPredicate::EQ, was, i64_t.const_zero(), "fresh"))?;
      let [go, done] = ["go", "done"].map(|n| ctx.append_basic_block(f, n));
      e(b.build_conditional_branch(fresh, go, done))?;
      b.position_at_end(go);
      e(b.build_store(started, i64_t.const_int(1, false)))?;
      // Plain `malloc`: these last for the whole run, outside the memory report.
      let malloc = io.libc("malloc", ptr_t.fn_type(&[i64_t.into()], false));
      let sync = |name: &str, init: &str| -> Result<(), String> {
        let mem = io
          .call(b, malloc, &[i64_t.const_int(SYNC_BYTES, false).into()])?
          .ok_or("malloc gave no value")?;
        e(b.build_store(io.ptr_global(name), mem))?;
        let init = io.libc(init, i32_t.fn_type(&[ptr_t.into(), ptr_t.into()], false));
        io.call(b, init, &[mem.into(), ptr_t.const_null().into()])
          .map(|_| ())
      };
      sync(MUTEX, "pthread_mutex_init")?;
      sync(WORK, "pthread_cond_init")?;
      let fds = e(b.build_array_alloca(i32_t, i32_t.const_int(2, false), "fds"))?;
      let pipe = io.libc("pipe", i32_t.fn_type(&[ptr_t.into()], false));
      let fcntl = io.libc("fcntl", i32_t.fn_type(&[i32_t.into(), i32_t.into()], true));
      io.call(b, pipe, &[fds.into()])?;
      for (i, name) in [PIPE_READ, PIPE_WRITE].into_iter().enumerate() {
        let at = unsafe { e(b.build_gep(i32_t, fds, &[i32_t.const_int(i as u64, false)], "end"))? };
        let fd = e(b.build_load(i32_t, at, "fd"))?;
        e(b.build_store(io.global(name, i32_t.into()), fd))?;
        // Not for a program this one starts (`os::run`).
        let [set_flags, keep] = [F_SETFD, FD_CLOEXEC].map(|n| i32_t.const_int(n, false));
        io.call(b, fcntl, &[fd.into(), set_flags.into(), keep.into()])?;
      }
      let thread = e(b.build_alloca(i64_t, "thread"))?;
      let create = io.libc(
        "pthread_create",
        i32_t.fn_type(
          &[ptr_t.into(), ptr_t.into(), ptr_t.into(), ptr_t.into()],
          false,
        ),
      );
      io.call(
        b,
        create,
        &[
          thread.into(),
          ptr_t.const_null().into(),
          worker.as_global_value().as_pointer_value().into(),
          ptr_t.const_null().into(),
        ],
      )?;
      let id = e(b.build_load(i64_t, thread, "id"))?;
      let detach = io.libc("pthread_detach", i32_t.fn_type(&[i64_t.into()], false));
      io.call(b, detach, &[id.into()])?;
      e(b.build_unconditional_branch(done))?;
      b.position_at_end(done);
      e(b.build_return(None)).map(|_| ())
    })
  }

  /// `ds_io_submit(i64 kind, ptr path, ptr contents, ptr task)`.
  pub(crate) fn submit(&self) -> Result<FunctionValue<'ctx>, String> {
    let (i64_t, ptr_t) = (self.context.i64_type(), self.ptr_t());
    let ty = self.context.void_type().fn_type(
      &[i64_t.into(), ptr_t.into(), ptr_t.into(), ptr_t.into()],
      false,
    );
    self.defined(SUBMIT, ty, |io, b, f| {
      let ctx = io.context;
      if !io.has_net() {
        io.call(b, io.start()?, &[])?;
      }
      let alloc = io
        .module
        .get_function(ALLOC)
        .ok_or("ds_alloc isn't defined")?;
      let size = io.job_type().size_of().expect("sized job");
      let job = io
        .call(b, alloc, &[size.into()])?
        .ok_or("ds_alloc gave no value")?
        .into_pointer_value();
      for i in 0..4u32 {
        let v = f.get_nth_param(i).expect("parameter");
        e(b.build_store(io.field(b, job, i)?, v))?;
      }
      e(b.build_store(io.field(b, job, 4)?, ptr_t.const_null()))?;
      if io.has_net() {
        let void = ctx.void_type();
        io.call(b, io.libc(HOLD, void.fn_type(&[], false)), &[])?;
        let help = io.libc(
          HELP,
          void.fn_type(
            &[i64_t.into(), ptr_t.into(), ptr_t.into(), ptr_t.into()],
            false,
          ),
        );
        let [run, open] = [io.run()?, io.open()?].map(|f| f.as_global_value().as_pointer_value());
        let which = i64_t.const_int(HELPER, false);
        io.call(
          b,
          help,
          &[which.into(), job.into(), run.into(), open.into()],
        )?;
        return e(b.build_return(None)).map(|_| ());
      }
      e(b.build_store(io.field(b, job, 6)?, ptr_t.const_null()))?;
      let pending = io.global(PENDING, i64_t.into());
      let n = e(b.build_load(i64_t, pending, "pending"))?.into_int_value();
      let n = e(b.build_int_add(n, i64_t.const_int(1, false), "pending"))?;
      e(b.build_store(pending, n))?;
      // Onto the end of the work list.
      let mutex = io.lock(b)?;
      let tail = io.ptr_global(WORK_TAIL);
      let last = e(b.build_load(ptr_t, tail, "last"))?.into_pointer_value();
      let empty = e(b.build_is_null(last, "empty"))?;
      let [first_bb, after_bb, linked] =
        ["first", "after", "linked"].map(|n| ctx.append_basic_block(f, n));
      e(b.build_conditional_branch(empty, first_bb, after_bb))?;
      b.position_at_end(first_bb);
      e(b.build_store(io.ptr_global(WORK_HEAD), job))?;
      e(b.build_unconditional_branch(linked))?;
      b.position_at_end(after_bb);
      e(b.build_store(io.field(b, last, 6)?, job))?;
      e(b.build_unconditional_branch(linked))?;
      b.position_at_end(linked);
      e(b.build_store(tail, job))?;
      io.signal(b, WORK)?;
      io.unlock(b, mutex)?;
      e(b.build_return(None)).map(|_| ())
    })
  }

  /// `ds_io_wait()`: wait until a job has finished, then complete every finished one:
  /// its result into its task, which finishes, and the job's references released.
  ///
  /// The wait is `poll()` on the pipe's read end. Once it can be read, the bytes in it
  /// are read (at most `DRAIN_BYTES`, without blocking, as it holds some), and then the
  /// done list taken. An empty list (its jobs taken by an earlier wait), or a `poll()`
  /// cut short by a signal, waits again.
  ///
  /// With `net.c`, that does the waiting and finishes the tasks: again and again, until it may have
  /// finished one.
  pub(crate) fn wait(&self) -> Result<FunctionValue<'ctx>, String> {
    let ty = self.context.void_type().fn_type(&[], false);
    self.defined(WAIT, ty, |io, b, f| {
      let ctx = io.context;
      let (i64_t, i32_t, i16_t, ptr_t) =
        (ctx.i64_type(), ctx.i32_type(), ctx.i16_type(), io.ptr_t());
      if let Some(net_wait) = io.module.get_function(super::net::WAIT) {
        let [sleep, returned] = ["sleep", "returned"].map(|n| ctx.append_basic_block(f, n));
        e(b.build_unconditional_branch(sleep))?;
        b.position_at_end(sleep);
        let any = io
          .call(b, net_wait, &[])?
          .ok_or("ds_net_wait gave no value")?
          .into_int_value();
        let any = e(b.build_int_compare(IntPredicate::NE, any, i32_t.const_zero(), "any"))?;
        e(b.build_conditional_branch(any, returned, sleep))?;
        b.position_at_end(returned);
        return e(b.build_return(None)).map(|_| ());
      }
      // `struct pollfd { int fd; short events; short revents; }`, and room to drain into.
      let pollfd_t = ctx.struct_type(&[i32_t.into(), i16_t.into(), i16_t.into()], false);
      let pollfd = e(b.build_alloca(pollfd_t, "pollfd"))?;
      let drained = e(b.build_array_alloca(
        ctx.i8_type(),
        i64_t.const_int(DRAIN_BYTES, false),
        "drained",
      ))?;
      let [sleep, drain, take] = ["sleep", "drain", "take"].map(|n| ctx.append_basic_block(f, n));
      e(b.build_unconditional_branch(sleep))?;
      b.position_at_end(sleep);
      let fd = io.fd(b, PIPE_READ)?;
      e(b.build_store(e(b.build_struct_gep(pollfd_t, pollfd, 0, "fd"))?, fd))?;
      let events = e(b.build_struct_gep(pollfd_t, pollfd, 1, "events"))?;
      e(b.build_store(events, i16_t.const_int(POLLIN, false)))?;
      let revents = e(b.build_struct_gep(pollfd_t, pollfd, 2, "revents"))?;
      e(b.build_store(revents, i16_t.const_zero()))?;
      let poll = io.libc(
        "poll",
        i32_t.fn_type(&[ptr_t.into(), i64_t.into(), i32_t.into()], false),
      );
      let ready = io
        .call(
          b,
          poll,
          &[
            pollfd.into(),
            i64_t.const_int(1, false).into(),
            i32_t.const_all_ones().into(),
          ],
        )?
        .ok_or("poll gave no value")?
        .into_int_value();
      let ready = e(b.build_int_compare(IntPredicate::SGT, ready, i32_t.const_zero(), "ready"))?;
      e(b.build_conditional_branch(ready, drain, sleep))?;
      b.position_at_end(drain);
      io.drain_and_take(b, fd, drained, take, sleep)?;
      io.complete_all(b, f, take)
    })
  }

  /// In `ds_io_wait`, at the end of the block that found the pipe readable: reads what's
  /// in it, and takes the done list. Goes on to `take` with the list's first job (the
  /// phi there), or, if the list was empty, to `empty`.
  fn drain_and_take(
    &self,
    b: &Builder<'ctx>,
    fd: IntValue<'ctx>,
    drained: PointerValue<'ctx>,
    take: inkwell::basic_block::BasicBlock<'ctx>,
    empty: inkwell::basic_block::BasicBlock<'ctx>,
  ) -> Result<(), String> {
    let io = self;
    let ctx = io.context;
    let (i64_t, i32_t, ptr_t) = (ctx.i64_type(), ctx.i32_type(), io.ptr_t());
    let read = io.libc(
      "read",
      i64_t.fn_type(&[i32_t.into(), ptr_t.into(), i64_t.into()], false),
    );
    io.call(
      b,
      read,
      &[
        fd.into(),
        drained.into(),
        i64_t.const_int(DRAIN_BYTES, false).into(),
      ],
    )?;
    let mutex = io.lock(b)?;
    let done_head = io.ptr_global(DONE_HEAD);
    let first = e(b.build_load(ptr_t, done_head, "first"))?.into_pointer_value();
    e(b.build_store(done_head, ptr_t.const_null()))?;
    io.unlock(b, mutex)?;
    e(b.build_store(io.ptr_global(TAKEN), first))?;
    let none = e(b.build_is_null(first, "none"))?;
    e(b.build_conditional_branch(none, empty, take)).map(|_| ())
  }

  /// In `ds_io_wait`, from `take`: completes each job on the list taken (in `TAKEN`), and
  /// returns.
  fn complete_all(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    take: inkwell::basic_block::BasicBlock<'ctx>,
  ) -> Result<(), String> {
    let io = self;
    let ctx = io.context;
    let (i64_t, ptr_t) = (ctx.i64_type(), io.ptr_t());
    {
      b.position_at_end(take);
      let first = e(b.build_load(ptr_t, io.ptr_global(TAKEN), "first"))?.into_pointer_value();
      // Each finished job.
      let [head, body, end] = ["each", "complete", "end"].map(|n| ctx.append_basic_block(f, n));
      e(b.build_unconditional_branch(head))?;
      b.position_at_end(head);
      let job = e(b.build_phi(ptr_t, "job"))?;
      job.add_incoming(&[(&first, take)]);
      let jv = job.as_basic_value().into_pointer_value();
      let finished = e(b.build_is_null(jv, "finished"))?;
      e(b.build_conditional_branch(finished, end, body))?;
      b.position_at_end(body);
      let next = e(b.build_load(ptr_t, io.field(b, jv, 6)?, "next"))?;
      io.complete(b, f, jv)?;
      let free = io
        .module
        .get_function(FREE)
        .ok_or("ds_free isn't defined")?;
      io.call(b, free, &[jv.into()])?;
      let pending = io.global(PENDING, i64_t.into());
      let n = e(b.build_load(i64_t, pending, "pending"))?.into_int_value();
      let n = e(b.build_int_sub(n, i64_t.const_int(1, false), "pending"))?;
      e(b.build_store(pending, n))?;
      let at = b.get_insert_block().expect("positioned");
      job.add_incoming(&[(&next, at)]);
      e(b.build_unconditional_branch(head))?;
      b.position_at_end(end);
      e(b.build_return(None)).map(|_| ())
    }
  }

  /// A finished job's result into its task, which finishes; then the references the job
  /// held are released.
  fn complete(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    job: PointerValue<'ctx>,
  ) -> Result<(), String> {
    let ctx = self.context;
    let (i64_t, ptr_t) = (ctx.i64_type(), self.ptr_t());
    let rc = Rc {
      generator: self.generator,
      context: ctx,
      module: self.module,
    };
    let tasks = Tasks {
      context: ctx,
      module: self.module,
    };
    let kind = e(b.build_load(i64_t, self.field(b, job, 0)?, "kind"))?.into_int_value();
    let task = e(b.build_load(ptr_t, self.field(b, job, 3)?, "task"))?.into_pointer_value();
    let path = e(b.build_load(ptr_t, self.field(b, job, 1)?, "path"))?;
    let is_read = e(b.build_int_compare(
      IntPredicate::EQ,
      kind,
      i64_t.const_int(READ, false),
      "is_read",
    ))?;
    let [read, write, after] =
      ["read_done", "write_done", "released"].map(|n| ctx.append_basic_block(f, n));
    e(b.build_conditional_branch(is_read, read, write))?;
    let drop_str = rc.drop(Kind::Str)?.ok_or("strings are counted")?;
    for (bb, result, slot) in [(read, Kind::Str, 4), (write, Kind::Number, 5)] {
      b.position_at_end(bb);
      let ty = self.generator.kind_type(result, ctx);
      let value = e(b.build_load(ty, self.field(b, job, slot)?, "result"))?;
      super::tasks::write_result(self.generator, ctx, b, task, result, value)?;
      self.call(b, tasks.task_finish()?, &[task.into()])?;
      let task_kind = Kind::Task(self.generator.intern_task(result));
      if let Some(drop) = rc.drop(task_kind)? {
        self.call(b, drop, &[task.into()])?;
      }
      if result == Kind::Number {
        let contents = e(b.build_load(ptr_t, self.field(b, job, 2)?, "contents"))?;
        self.call(b, drop_str, &[contents.into()])?;
      }
      e(b.build_unconditional_branch(after))?;
    }
    b.position_at_end(after);
    self.call(b, drop_str, &[path.into()]).map(|_| ())
  }
}

/// `file::read(path)` or `file::write(path, contents)` in the background: a new task
/// (one reference for the caller, one the job keeps), handed to the helper thread with
/// references to the path and contents. `contents` is `None` for a read.
pub(crate) fn submit_job<'ctx>(
  generator: &LlvmGenerator<'_>,
  context: &'ctx Context,
  module: &Module<'ctx>,
  b: &Builder<'ctx>,
  path: PointerValue<'ctx>,
  contents: Option<PointerValue<'ctx>>,
) -> Result<PointerValue<'ctx>, String> {
  let io = Io {
    generator,
    context,
    module,
  };
  let rc = Rc {
    generator,
    context,
    module,
  };
  let tasks = Tasks { context, module };
  let result = if contents.is_some() {
    Kind::Number
  } else {
    Kind::Str
  };
  let payload = generator.task_payload_type(result, context);
  let bytes = payload.size_of().expect("sized payload");
  let task = io
    .call(b, tasks.task_new()?, &[bytes.into()])?
    .ok_or("ds_task_new gave no value")?
    .into_pointer_value();
  let retain = rc.retain()?;
  io.call(b, retain, &[task.into()])?;
  io.call(b, retain, &[path.into()])?;
  if let Some(c) = contents {
    io.call(b, retain, &[c.into()])?;
  }
  let kind: IntValue = context
    .i64_type()
    .const_int(if contents.is_some() { WRITE } else { READ }, false);
  let null = context.ptr_type(AddressSpace::default()).const_null();
  io.call(
    b,
    io.submit()?,
    &[
      kind.into(),
      path.into(),
      contents.unwrap_or(null).into(),
      task.into(),
    ],
  )?;
  Ok(task)
}
