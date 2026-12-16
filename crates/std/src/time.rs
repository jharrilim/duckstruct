//! Standard library `time` module: waiting (see docs/design/cancelling.md).
//!
//! On both backends. `sleep` is over one leaf: natively the `net` runtime's, which already
//! waits for the nearest of many deadlines (`NetOp::Sleep`), and in JavaScript a timer
//! (`js/time.js`).

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
// A task that finishes `ms` milliseconds from now, or on its next turn if that's not more
// than 0. It gives nothing.
pub f sleep(ms: number) = {
  let _ = await __time_sleep(ms)
}
"#;

/// `__time_sleep(ms)`: a task, of what `net`'s leaves give, though none of it means
/// anything.
fn sleep_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Number(None)],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "time",
  backends: BackendSet::ALL,
  source: SOURCE,
  globals: &[],
  externals: &[ExternalDescriptor {
    name: "__time_sleep",
    backends: BackendSet::ALL,
    signature: sleep_ty,
  }],
};
