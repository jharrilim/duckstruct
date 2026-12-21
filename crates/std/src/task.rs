//! Standard library `task` module: waiting on tasks together (see docs/design/cancelling.md).
//!
//! On both backends. `race` is over one leaf, `__task_race(tasks)`: a task that ends when the
//! first of `tasks` does, with the others cancelled, and gives which one that was (`n`).
//! Natively that's `cancel.c`, and in JavaScript `js/tasks.js`.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/task.ds");

/// `__task_race(tasks)`: a task that ends when the first of `tasks` does, its index as `n`,
/// with the others cancelled.
fn race_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

/// `__task_channel()`: a new channel, of what's said where it's kept.
fn channel_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::Channel(Box::new(Ty::Generic)))),
  }
}

/// `__task_errors(body)`: a new channel of what `body`'s first parameter's type is a group of.
fn errors_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic],
    ret: Some(Box::new(Ty::Channel(Box::new(Ty::Generic)))),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "task",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__task_race",
      backends: BackendSet::ALL,
      signature: race_ty,
    },
    // `time`'s `__time_within`, for `cancel` (with no time).
    ExternalDescriptor {
      name: "__task_stop",
      backends: BackendSet::ALL,
      signature: crate::time::within_ty,
    },
    // A channel of the first type argument of `body`'s first parameter's type: a group's
    // errors, which `body` says (`f(g: Group<FetchError>) ...`).
    ExternalDescriptor {
      name: "__task_errors",
      backends: BackendSet::ALL,
      signature: errors_ty,
    },
    ExternalDescriptor {
      name: "__task_channel",
      backends: BackendSet::ALL,
      signature: channel_ty,
    },
  ],
};
