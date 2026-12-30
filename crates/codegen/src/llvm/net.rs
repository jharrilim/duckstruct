//! TCP sockets for the `net` module (see docs/design/net.md). The sockets themselves are a
//! C runtime, `net.c`, compiled and linked in with a program that uses `net`: it keeps the
//! table of open sockets, waits on them with `poll()`, and calls back into the program to
//! finish tasks. This file is the program's side of that boundary.
//!
//! - Each leaf is a call of the C function `ds_net_<op>`. One that waits (`connect`,
//!   `read`, ...) makes a task first, takes a reference to it for the runtime, and passes
//!   it as the first argument. Numbers are passed as doubles, strings and bytes as their
//!   counted blocks, which the runtime copies (it holds no reference to them).
//! - The runtime finishes a task by calling `ds_net_finish(task, ok, n, data, text)`, which
//!   is defined here: it makes the `{ ok, n, data, text }` object, puts it in the task,
//!   finishes the task and releases the runtime's reference. `data` and `text` are blocks
//!   the runtime made with `ds_net_block(text, length)`, also defined here, and the task
//!   takes them over.
//! - Neither callback is called while a leaf's call is running: the runtime keeps results
//!   it has at once, and hands them over the next time the scheduler waits
//!   (`ds_net_wait`, from `ds_io_wait`). So the scheduler, and only it, sees tasks finish,
//!   and everything here runs on the thread whose tasks they are.
//! - `ds_net_pending()` is how many tasks the runtime holds: while there are some, a
//!   scheduler with nothing to run waits rather than ending.

use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::{Linkage, Module};
use inkwell::values::{BasicMetadataValueEnum, BasicValueEnum, FunctionValue, PointerValue};
use inkwell::AddressSpace;

use super::mir::NetOp;
use super::rc::Rc;
use super::runtime::ALLOC_RC;
use super::tasks::Tasks;
use super::{Kind, LlvmGenerator};

/// The C runtime, which a program using `net` is linked with.
pub const RUNTIME_C: &str = include_str!("net.c");

/// The `testing` module's C runtime, which a program with tests is linked with too.
pub const TESTING_C: &str = include_str!("testing.c");

/// Running other programs, for the `os` module: linked too into a program that can start one.
pub const PROCESS_C: &str = include_str!("process.c");

/// Signals, for the `os` module: linked too into a program that catches, ignores or sends
/// one, whose `net.c`, `cancel.c` and `process.c` are compiled with `DS_SIGNALS`.
pub const SIGNALS_C: &str = include_str!("signals.c");

/// The `os` module's questions about the system and the user (`__os_info`, `__os_can_run`):
/// linked too into a program that asks one.
pub const SYSTEM_C: &str = include_str!("system.c");

/// The `term` module's terminal control: raw mode and the terminal's size.
pub const TERM_C: &str = include_str!("term.c");

/// The `file` module's folders and paths: linked too into a program that uses them, whose
/// `net.c` is compiled with `DS_FILES`.
pub const FILES_C: &str = include_str!("files.c");

/// Input devices, for the `hid` module: linked too into a program that uses one, whose `net.c` is
/// compiled with `DS_HID`.
pub const HID_C: &str = concat!(
  "#define RUNTIME \"hid\"\n",
  include_str!("devices.c"),
  include_str!("hid.c")
);

/// USB devices, for the `usb` module: as `HID_C`, with `DS_USB`.
pub const USB_C: &str = concat!(
  "#define RUNTIME \"usb\"\n",
  include_str!("devices.c"),
  include_str!("usb.c")
);

/// WebSocket frames, for the `websocket` module: linked too into a program that can open one,
/// whose `net.c` is compiled with `DS_WEBSOCKET`.
pub const WEBSOCKET_C: &str = include_str!("websocket.c");

/// Waits for sockets, and all else a task may be waiting for: `int ds_net_wait(void)`. Gives
/// whether it may have finished one.
pub(crate) const WAIT: &str = "ds_net_wait";
/// How many tasks the runtime holds: `int64_t ds_net_pending(void)`.
pub(crate) const PENDING: &str = "ds_net_pending";
pub(super) const FINISH: &str = "ds_net_finish";
pub(super) const BLOCK: &str = "ds_net_block";
/// Defined here, for `net.c`: counts the block of a mapped file (see `runtime::MAPPED`) as one of the
/// program's, which `ds_free` counts as gone.
pub(super) const MAPPED: &str = "ds_net_mapped";

fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
  r.map_err(|err| err.to_string())
}

/// The program's side of the socket runtime, generated into one module.
pub(crate) struct Net<'a, 'ctx> {
  pub(crate) generator: &'a LlvmGenerator<'a>,
  pub(crate) context: &'ctx Context,
  pub(crate) module: &'a Module<'ctx>,
}

impl<'a, 'ctx> Net<'a, 'ctx> {
  pub(super) fn ptr_t(&self) -> inkwell::types::PointerType<'ctx> {
    self.context.ptr_type(AddressSpace::default())
  }

  /// A function of the C runtime's.
  pub(super) fn external(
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

  pub(super) fn call(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    args: &[BasicMetadataValueEnum<'ctx>],
  ) -> Result<Option<BasicValueEnum<'ctx>>, String> {
    let site = e(b.build_call(f, args, ""))?;
    Ok(match site.try_as_basic_value() {
      inkwell::values::ValueKind::Basic(v) => Some(v),
      _ => None,
    })
  }

  /// `ds_net_<op>`: its C declaration.
  fn function(&self, op: NetOp) -> FunctionValue<'ctx> {
    let (f64_t, ptr_t) = (self.context.f64_type(), self.ptr_t());
    let mut params: Vec<inkwell::types::BasicMetadataTypeEnum<'ctx>> = Vec::new();
    if op.is_async() {
      params.push(ptr_t.into());
    }
    for k in op.params() {
      params.push(match k {
        Kind::Number => f64_t.into(),
        _ => ptr_t.into(),
      });
    }
    let ty = match op {
      op if op.gives_number() => f64_t.fn_type(&params, false),
      op if op.gives_text() => ptr_t.fn_type(&params, false),
      _ => self.context.void_type().fn_type(&params, false),
    };
    self.external(&format!("ds_net_{}", op.name()), ty)
  }

  /// The declarations the scheduler uses (`ds_net_wait`, `ds_net_pending`), and the
  /// callbacks for tasks of kind `task` (the leaves' `Task<{ ok, n, data, text }>`).
  pub(crate) fn define(&self, task: Kind) -> Result<(), String> {
    let (i64_t, i32_t) = (self.context.i64_type(), self.context.i32_type());
    self.external(WAIT, i32_t.fn_type(&[], false));
    self.external(PENDING, i64_t.fn_type(&[], false));
    self.block(BLOCK)?;
    let ty = self
      .context
      .void_type()
      .fn_type(&[self.ptr_t().into()], false);
    self.exported(MAPPED, ty, |b, _| {
      super::runtime::count_one(self.context, self.module, b)?;
      e(b.build_return(None)).map(|_| ())
    })?;
    self.finish(task)
  }

  /// Defines a function C calls: external, so the linker finds it.
  fn exported(
    &self,
    name: &str,
    ty: inkwell::types::FunctionType<'ctx>,
    body: impl FnOnce(&Builder<'ctx>, FunctionValue<'ctx>) -> Result<(), String>,
  ) -> Result<(), String> {
    if self.module.get_function(name).is_some() {
      return Ok(());
    }
    let f = self.module.add_function(name, ty, None);
    f.set_linkage(Linkage::External);
    let b = self.context.create_builder();
    b.position_at_end(self.context.append_basic_block(f, "entry"));
    body(&b, f)
  }

  /// `name(const char *text, int64_t length) -> ptr`, for a C runtime: a counted block (a string's
  /// or bytes') holding a copy of `text`, then a NUL, with its count at 1.
  pub(super) fn block(&self, name: &str) -> Result<(), String> {
    let (i64_t, ptr_t) = (self.context.i64_type(), self.ptr_t());
    let ty = ptr_t.fn_type(&[ptr_t.into(), i64_t.into()], false);
    self.exported(name, ty, |b, f| {
      let text = f.get_nth_param(0).expect("text").into_pointer_value();
      let len = f.get_nth_param(1).expect("length").into_int_value();
      let alloc = self
        .module
        .get_function(ALLOC_RC)
        .ok_or("ds_alloc_rc isn't defined")?;
      let size = e(b.build_int_add(len, i64_t.const_int(1, false), "size"))?;
      let block = self
        .call(b, alloc, &[size.into(), len.into(), len.into()])?
        .ok_or("ds_alloc_rc gave no value")?
        .into_pointer_value();
      e(b.build_memcpy(block, 1, text, 1, len))?;
      let end = unsafe { e(b.build_gep(self.context.i8_type(), block, &[len], "end"))? };
      e(b.build_store(end, self.context.i8_type().const_zero()))?;
      e(b.build_return(Some(&block))).map(|_| ())
    })
  }

  /// `ds_net_finish(ptr task, int64_t ok, double n, ptr data, ptr text)`: the outcome
  /// into the task, which finishes; then the runtime's reference to it is released.
  fn finish(&self, task_kind: Kind) -> Result<(), String> {
    let ctx = self.context;
    let (i64_t, f64_t, ptr_t) = (ctx.i64_type(), ctx.f64_type(), self.ptr_t());
    let Kind::Task(id) = task_kind else {
      return Err(format!("LLVM backend: a net leaf gives a {}", task_kind));
    };
    let outcome = self.generator.task_result(id);
    let Kind::Object(shape) = outcome else {
      return Err(format!(
        "LLVM backend: a net leaf's task gives a {}",
        outcome
      ));
    };
    let fields = self.generator.shape(shape).fields;
    let ty = ctx.void_type().fn_type(
      &[
        ptr_t.into(),
        i64_t.into(),
        f64_t.into(),
        ptr_t.into(),
        ptr_t.into(),
      ],
      false,
    );
    self.exported(FINISH, ty, |b, f| {
      let param = |i: u32| f.get_nth_param(i).expect("parameter");
      let task = param(0).into_pointer_value();
      let ok = e(b.build_int_compare(
        inkwell::IntPredicate::NE,
        param(1).into_int_value(),
        i64_t.const_zero(),
        "ok",
      ))?;
      let object_t = self.generator.kind_type(outcome, ctx).into_struct_type();
      let mut object = object_t.get_undef();
      for (i, (name, kind)) in fields.iter().enumerate() {
        let (value, want): (BasicValueEnum<'ctx>, Kind) = match name.as_str() {
          "ok" => (ok.into(), Kind::Bool),
          "n" => (param(2), Kind::Number),
          "data" => (param(3), Kind::Bytes),
          "text" => (param(4), Kind::Str),
          other => {
            return Err(format!(
              "LLVM backend: a net leaf's outcome has a field `{}`",
              other
            ))
          }
        };
        if *kind != want {
          return Err(format!(
            "LLVM backend: a net leaf's `{}` is a {}, not a {}",
            name, kind, want
          ));
        }
        object = e(b.build_insert_value(object, value, i as u32, name))?.into_struct_value();
      }
      super::tasks::write_result(self.generator, ctx, b, task, outcome, object.into())?;
      let tasks = Tasks {
        context: ctx,
        module: self.module,
      };
      self.call(b, tasks.task_finish()?, &[task.into()])?;
      let rc = Rc {
        generator: self.generator,
        context: ctx,
        module: self.module,
      };
      if let Some(drop) = rc.drop(task_kind)? {
        self.call(b, drop, &[task.into()])?;
      }
      e(b.build_return(None)).map(|_| ())
    })
  }

  /// A leaf's call, with its arguments' values. One that waits gives its new task (one
  /// reference for the caller, one for the runtime); `close`,
  /// `log` and `limit` a number; `address` a string.
  pub(crate) fn emit(
    &self,
    b: &Builder<'ctx>,
    op: NetOp,
    result: Kind,
    args: &[BasicValueEnum<'ctx>],
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let function = self.function(op);
    // `crypto.c`, which this one is in, makes bytes for its other leaves with this.
    if op == NetOp::Kdf {
      self.block(super::crypto::BLOCK)?;
    }
    let mut call_args: Vec<BasicMetadataValueEnum<'ctx>> = args.iter().map(|&a| a.into()).collect();
    if !op.is_async() {
      return self
        .call(b, function, &call_args)?
        .ok_or_else(|| format!("ds_net_{} gave no value", op.name()));
    }
    let task = self.new_task(b, result)?;
    call_args.insert(0, task.into());
    self.call(b, function, &call_args)?;
    Ok(task.into())
  }

  /// A new task of the leaves' kind: one reference for the caller, one for the runtime, which
  /// will end it (`ds_net_finish`).
  pub(crate) fn new_task(
    &self,
    b: &Builder<'ctx>,
    kind: Kind,
  ) -> Result<PointerValue<'ctx>, String> {
    let Kind::Task(id) = kind else {
      return Err(format!("LLVM backend: a net leaf gives a {}", kind));
    };
    let tasks = Tasks {
      context: self.context,
      module: self.module,
    };
    let payload = self
      .generator
      .task_payload_type(self.generator.task_result(id), self.context);
    let bytes = payload.size_of().expect("sized payload");
    let task: PointerValue<'ctx> = self
      .call(b, tasks.task_new()?, &[bytes.into()])?
      .ok_or("ds_task_new gave no value")?
      .into_pointer_value();
    let rc = Rc {
      generator: self.generator,
      context: self.context,
      module: self.module,
    };
    self.call(b, rc.retain()?, &[task.into()])?;
    Ok(task)
  }
}
