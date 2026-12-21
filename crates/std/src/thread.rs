//! Standard library `thread` module (`use thread::{ thread, Stop }`): running a function on
//! another thread, beside the tasks (see docs/design/threads.md). Native only.
//!
//! - `__thread_run(work)` copies what `work` captures, gives the copy to a pool of threads,
//!   one for each CPU (`thread.c`), and returns a task for what `work` returns.
//! - `__thread_stop_requested(id)`: whether the thread's task, `id`, has been cancelled.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/thread.ds");

/// `__thread_run(work)`: a task for what `work` returns, run on a thread.
fn run_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic],
    ret: Some(Box::new(Ty::Task(Box::new(Ty::Generic)))),
  }
}

/// `__thread_stop_requested(id)`: whether the thread's task has been cancelled.
fn stop_requested_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(Ty::Boolean(None))),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "thread",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__thread_run",
      backends: BackendSet::LLVM,
      signature: run_ty,
    },
    ExternalDescriptor {
      name: "__thread_stop_requested",
      backends: BackendSet::LLVM,
      signature: stop_requested_ty,
    },
  ],
};
