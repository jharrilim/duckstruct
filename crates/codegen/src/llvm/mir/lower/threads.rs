//! Lowering `thread::thread` (docs/design/threads.md): its function run on a thread.
//!
//! At the call, what the function captured is given to the thread with the function's entry
//! (`ThreadOp::Start`), which gives the task. The entry is a
//! function of its own, run on the thread: it takes that, makes the `Stop`, calls the
//! function's version, and puts what it returns in the task (`ThreadOp::Done`). It skips the
//! call if the task's been cancelled before it starts.
//!
//! The function is lowered as a blocking version (`Lowerer::on_thread`): one that waits, as
//! `recv` and `time::sleep` do, blocks the thread instead.

use tycheck::typed_hir::{Ty, TypedExpr};

use super::super::{ChannelOp, FunctionBuilder, Kind, Op, ThreadOp, Var};
use super::Lowerer;
use crate::llvm::Shape;

impl Lowerer<'_, '_> {
  /// `__thread_run(work)`: a task for what `work` returns, run on a thread.
  pub(super) fn start_thread(&mut self, b: &mut FunctionBuilder, work: Var) -> Result<Var, String> {
    let work_kind = b.kind(work);
    let Kind::Func(shape_id) = work_kind else {
      return Err(
        "LLVM backend: a thread runs one function: `thread(f(stop) = ...)`, not a choice of them"
          .to_string(),
      );
    };
    if let Some(why) = crate::llvm::threads::unshareable(self.generator, work_kind) {
      return Err(format!(
        "LLVM backend: a thread's function can't capture {}, which is only for the tasks: \
         pass what it needs from it instead",
        why
      ));
    }
    let shape = self.generator.func_shape(shape_id);
    let tycheck = self.generator.tycheck();
    let TypedExpr::FunctionDef(def) = tycheck.ty_db.expr(&shape.def) else {
      return Err("LLVM backend: function value without a definition".to_string());
    };
    let stop = def
      .params
      .values()
      .next()
      .and_then(|p| self.generator.kind_from_ty(&tycheck.ty_db.expr(p).ty()))
      .filter(|k| matches!(k, Kind::Object(_)))
      .unwrap_or_else(|| {
        Kind::Object(self.generator.intern_shape(Shape {
          name: Some("Stop".to_string()),
          fields: vec![("id".to_string(), Kind::Number)],
        }))
      });
    let Kind::Object(stop_shape) = stop else {
      return Err("LLVM backend: a thread's `Stop` isn't a struct".to_string());
    };
    let name = shape.name.as_deref().unwrap_or("lambda");
    let outer = (
      std::mem::replace(&mut self.blocking, true),
      std::mem::replace(&mut self.on_thread, true),
    );
    let made = self.version(name, def, Some(shape_id), &[stop], &Ty::Generic);
    (self.blocking, self.on_thread) = outer;
    let (version, ret, assumed) = made?;
    if assumed {
      return Err("LLVM backend: a thread's function can't start its own thread".to_string());
    }
    if let Some(why) = crate::llvm::threads::unshareable(self.generator, ret) {
      return Err(format!(
        "LLVM backend: a thread's function can't return {}, which is only for the tasks",
        why
      ));
    }
    let entry = format!("{}__thread", version);
    if !self.functions.iter().any(|f| f.name == entry) {
      let mut e = FunctionBuilder::new(entry.clone(), Kind::Number);
      let boxed = e.param(Kind::Int, Some("work"));
      let id = e.param(Kind::Number, Some("id"));
      let job = e.param(Kind::Int, Some("job"));
      let taken = e.emit(work_kind, Op::Thread(ThreadOp::Take, vec![boxed]));
      let stopping = e.emit(Kind::Bool, Op::Thread(ThreadOp::Stopping, vec![id]));
      let (skip, run) = (e.block(), e.block());
      e.branch(stopping, (skip, vec![]), (run, vec![]));
      e.switch_to(skip);
      let zero = e.emit(Kind::Number, Op::Number(0.0));
      e.ret(zero);
      e.switch_to(run);
      let stop_value = e.emit(
        stop,
        Op::MakeObject {
          shape: stop_shape,
          fields: vec![id],
        },
      );
      let mut args = vec![stop_value];
      if !self.generator.func_shape(shape_id).captures.is_empty() {
        args.insert(0, taken);
      }
      let value = e.emit(
        ret,
        Op::Call {
          func: version,
          args,
        },
      );
      e.emit_void(Op::Thread(ThreadOp::Done, vec![job, value]));
      let zero = e.emit(Kind::Number, Op::Number(0.0));
      e.ret(zero);
      self
        .source_names
        .insert(entry.clone(), "a thread".to_string());
      self.functions.push(e.finish());
    }
    let task = Kind::Task(self.generator.intern_task(ret));
    Ok(b.emit(task, Op::Thread(ThreadOp::Start(entry), vec![work])))
  }
}

impl Lowerer<'_, '_> {
  /// On a thread, a leaf's outcome (`{ data, n, ok, text }`, as the `net` runtime ends a
  /// leaf's task) with only `ok`: what a blocking wait gives in place of the task, which
  /// `await` gives as it is.
  pub(super) fn leaf_outcome(&self, b: &mut FunctionBuilder, ok: Var) -> Result<Var, String> {
    let Kind::Task(id) = super::super::emit::outcome_task(self.generator) else {
      return Err("LLVM backend: a leaf's outcome isn't a task".to_string());
    };
    let outcome = self.generator.task_result(id);
    let Kind::Object(shape) = outcome else {
      return Err("LLVM backend: a leaf's outcome isn't an object".to_string());
    };
    let data = b.emit(Kind::Bytes, Op::Zero);
    let n = b.emit(Kind::Number, Op::Number(0.0));
    let text = b.emit(Kind::Str, Op::Zero);
    Ok(b.emit(
      outcome,
      Op::MakeObject {
        shape,
        fields: vec![data, n, ok, text],
      },
    ))
  }
}

/// What a thread's function can't use, and why: what it can reach (its own code, and every
/// function it calls) is checked once the program is lowered. A method of an `impl` in a block
/// is made when the block runs, which may be while the thread does; and the scheduler and the runtimes
/// waiting for the system are the main thread's.
pub(super) fn check_threads(
  generator: &crate::llvm::LlvmGenerator<'_>,
  functions: &[super::super::Function],
  source_names: &std::collections::HashMap<String, String>,
) -> Result<(), String> {
  use std::collections::{HashMap, HashSet};
  let by_name: HashMap<&str, &super::super::Function> =
    functions.iter().map(|f| (f.name.as_str(), f)).collect();
  let source = |name: &str| {
    source_names
      .get(name)
      .cloned()
      .unwrap_or_else(|| name.to_string())
  };
  for entry in functions.iter().filter(|f| f.name.ends_with("__thread")) {
    let mut seen: HashSet<&str> = HashSet::new();
    // From the thread's function, which the entry calls.
    let mut todo: Vec<(&str, Option<&str>)> = entry
      .blocks
      .iter()
      .flat_map(|b| &b.insts)
      .filter_map(|i| match &i.op {
        Op::Call { func, .. } => Some((func.as_str(), None)),
        _ => None,
      })
      .collect();
    while let Some((name, from)) = todo.pop() {
      if !seen.insert(name) {
        continue;
      }
      let Some(f) = by_name.get(name) else {
        continue;
      };
      // Where it's used, for the message: the thread's function itself, or one it calls.
      let place = match from {
        Some(_) => format!(" (in `{}`, which it calls)", source(name)),
        None => String::new(),
      };
      if f.coroutine {
        return Err(format!(
          "LLVM backend: a thread's function can't wait{}: it runs beside the tasks, not as \
           one. `await` before `thread`, and give it what was waited for",
          place
        ));
      }
      for inst in f.blocks.iter().flat_map(|b| &b.insts) {
        let refused = match &inst.op {
          Op::LoadGlobal(global) | Op::StoreGlobal(global, _) | Op::ReplaceGlobal(global, _) => {
            let kind = match &inst.op {
              Op::LoadGlobal(_) => inst.dest.map(|d| f.kind(d)),
              Op::StoreGlobal(_, v) | Op::ReplaceGlobal(_, v) => Some(f.kind(*v)),
              _ => None,
            };
            // A method of an `impl` in a block (`make_method`): it's set whenever the block runs, and can
            // be called before that.
            if !matches!(inst.op, Op::LoadGlobal(_)) || global.contains('$') {
              return Err(format!(
                "LLVM backend: a thread's function can't use the method `{}`{}, which is made \
                 each time the block its `impl` is in runs. Move the `impl` out of the block",
                global.split('$').next().unwrap_or_default(),
                place
              ));
            }
            // The others are set once, and there before the thread is: a function can only be called once
            // all it names is, and can't name what's set further down. (A name that's defined again
            // is another.)
            let what = kind.and_then(|k| crate::llvm::threads::unshareable(generator, k));
            if let Some(what) = what {
              return Err(format!(
                "LLVM backend: a thread's function can't use `{}`{}, which has {}, and that's \
                 only for the tasks",
                global, place, what
              ));
            }
            continue;
          }
          Op::Net(..) | Op::ReadFileAsync(_) | Op::WriteFileAsync(..) => {
            Some("sockets, other programs or stdin, which it would wait for")
          }
          Op::Within { .. } | Op::Race | Op::RaceAdd { .. } => Some("`within` or `race`"),
          Op::AwaitBlocking(_) => Some("tasks (only a channel's `recv` can wait on a thread)"),
          Op::Await(_) | Op::Suspend(_) | Op::Stopped(_) | Op::LetGo(_) | Op::Adopt(_) => {
            Some("tasks")
          }
          Op::Channel(ChannelOp::Wait, _) => Some("a channel's waiting for tasks"),
          Op::Sqlite(..) => Some("a database"),
          Op::Thread(ThreadOp::Start(_), _) => Some("another thread"),
          _ => None,
        };
        if let Some(what) = refused {
          return Err(format!(
            "LLVM backend: a thread's function can't use {}{}: they're the tasks', on the \
             program's main thread",
            what, place
          ));
        }
        if let Op::Call { func, .. } = &inst.op {
          todo.push((func.as_str(), Some(name)));
        }
      }
    }
  }
  Ok(())
}
