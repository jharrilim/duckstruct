//! Standard library `task` module: waiting on tasks together (see docs/design/cancelling.md).
//!
//! On both backends. `race` is over one leaf, `__task_race(tasks)`: a task that ends when the
//! first of `tasks` does, with the others cancelled, and gives which one that was (`n`).
//! Natively that's `cancel.c`, and in JavaScript `js/tasks.js`.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
// Waits for whichever of `tasks` ends first, and gives what it gives. The others are
// cancelled, and those they started with them (docs/design/cancelling.md). There must be at
// least one.
pub f race<T>(tasks: [Task<T>]): Task<T> = {
  if tasks.length() == 0 { __stop("race needs at least one task") }
  let winner = await __task_race(tasks)
  tasks[winner.n].await
}
"#;

/// `__task_race(tasks)`: a task that ends when the first of `tasks` does, its index as `n`,
/// with the others cancelled.
fn race_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "task",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[ExternalDescriptor {
    name: "__task_race",
    backends: BackendSet::ALL,
    signature: race_ty,
  }],
};
