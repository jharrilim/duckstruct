//! Lowering `thread::thread` (docs/design/threads.md): its function run on a thread.
//!
//! At the call, what the function captured is given to the thread with the function's entry
//! (`ThreadOp::Start`), which gives the task. The entry is a
//! function of its own, run on the thread: it takes that, makes the `Stop`, calls the
//! function's version, runs the thread's tasks until there are none left (`ThreadOp::Loop`), and puts
//! what the function returned in the task (`ThreadOp::Done`). It skips the call if the task's been
//! cancelled before it starts.
//!
//! The function is what it'd be anywhere: one that waits is a coroutine, whose call gives a task, of the
//! thread's own.

use tycheck::typed_hir::{Ty, TypedExpr};

use super::super::{FunctionBuilder, Kind, Op, ThreadOp, Var};
use super::Lowerer;
use crate::llvm::Shape;

impl Lowerer<'_, '_> {
  /// `__thread_run(work)`: a task for what `work` returns, run on a thread: one of the pool's, or one
  /// `apart` from it (`__thread_run_apart`).
  pub(super) fn start_thread(
    &mut self,
    b: &mut FunctionBuilder,
    work: Var,
    apart: bool,
  ) -> Result<Var, String> {
    let work_kind = b.kind(work);
    let Kind::Func(shape_id) = work_kind else {
      return Err(
        "LLVM backend: a thread runs one function: `thread(f(stop) = ...)`, not a choice of them"
          .to_string(),
      );
    };
    for (name, kind) in &self.generator.func_shape(shape_id).captures {
      if let Some(why) = crate::llvm::threads::unlendable(self.generator, *kind) {
        if apart {
          return Err(format!(
            "LLVM backend: the threads of a server (`threads`) share what its handlers capture, which has \
             {}, and that stays on the thread it was made on: start each thread yourself, with a server and \
             {} of its own, and give them all one listener (`listen_on`)",
            why, why
          ));
        }
        return Err(format!(
          "LLVM backend: a thread's function can't capture `{}`, which has {}, and that stays on the \
           thread it was made on: make it in the function, or give it what it needs from it",
          name, why
        ));
      }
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
    // (Where it's started may be a blocking version.)
    let outer = std::mem::replace(&mut self.blocking, false);
    let made = self.version(name, def, Some(shape_id), &[stop], &Ty::Generic);
    self.blocking = outer;
    let (version, given, assumed) = made?;
    // What it returns, or what the task it returns gives.
    let mut ret = given;
    while let Kind::Task(id) = ret {
      ret = self.generator.task_result(id);
    }
    if assumed {
      return Err("LLVM backend: a thread's function can't start its own thread".to_string());
    }
    if let Some(why) = crate::llvm::threads::unshareable(self.generator, ret) {
      return Err(format!(
        "LLVM backend: a thread's function can't return {}, which stays on the thread it was made on",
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
      let mut value = e.emit(
        given,
        Op::Call {
          func: version,
          args,
        },
      );
      // A task's value, once it's there: with none, as it was cancelled, there's nothing to give.
      while let Kind::Task(id) = e.kind(value) {
        e.emit_void(Op::Thread(ThreadOp::Loop, vec![value]));
        let ended = e.emit(Kind::Bool, Op::Thread(ThreadOp::Ended, vec![value]));
        let go_on = e.block();
        e.branch(ended, (go_on, vec![]), (skip, vec![]));
        e.switch_to(go_on);
        value = e.emit(self.generator.task_result(id), Op::TaskResult(value));
      }
      if !matches!(given, Kind::Task(_)) {
        e.emit_void(Op::Thread(ThreadOp::Loop, vec![]));
      }
      e.emit_void(Op::Thread(ThreadOp::Done, vec![job, value]));
      let zero = e.emit(Kind::Number, Op::Number(0.0));
      e.ret(zero);
      self
        .source_names
        .insert(entry.clone(), "a thread".to_string());
      self.functions.push(e.finish());
    }
    let task = Kind::Task(self.generator.intern_task(ret));
    Ok(b.emit(task, Op::Thread(ThreadOp::Start(entry, apart), vec![work])))
  }
}

/// What a thread's function can't use, and why: what it can reach (its own code, and every
/// function it calls) is checked once the program is lowered. A method of an `impl` in a block
/// is made when the block runs, which may be while the thread does; and signals, other programs and
/// stdin are the main thread's.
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
        Some(_) => format!(
          " (in `{}`, which it calls)",
          source(name).replace('/', "::")
        ),
        None => String::new(),
      };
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
            let what = kind.and_then(|k| crate::llvm::threads::unlendable(generator, k));
            if let Some(what) = what {
              return Err(format!(
                "LLVM backend: a thread's function can't use `{}`{}, which has {}, and that stays \
                 on the thread it was made on",
                global, place, what
              ));
            }
            continue;
          }
          Op::Net(op, _) => op.main_threads(),
          _ => None,
        };
        if let Some(what) = refused {
          return Err(format!(
            "LLVM backend: a thread's function can't use {}{}: only the program's main thread can",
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
