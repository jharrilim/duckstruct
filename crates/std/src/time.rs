//! Standard library `time` module: waiting (see docs/design/cancelling.md), and what time it is.
//!
//! On both backends. `within` cancels: natively that's `cancel.c`, and in JavaScript
//! `js/tasks.js`. `sleep` is over one leaf: natively the `net` runtime's, which already
//! waits for the nearest of many deadlines (`NetOp::Sleep`), and in JavaScript a timer
//! (`js/time.js`). `now` is another: the system's clock, natively `clock_gettime` and in
//! JavaScript `Date.now()`.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
// A task that finishes `ms` milliseconds from now, or on its next turn if that's not more
// than 0. It gives nothing.
pub f sleep(ms: number) = {
  let _ = await __time_sleep(ms)
}

// What time it is: how many milliseconds since 1970 began (UTC), a whole number.
pub f now(): number = __time_now()

// Why `within` gave up.
pub struct TookTooLong { ms: number }
impl Error for TookTooLong { f message(self) = "took longer than " + self.ms + " ms" }

// Waits for `task`, but no longer than `ms` milliseconds: it's cancelled then, and those it
// started with it (docs/design/cancelling.md).
pub f within<T>(ms: number, task: Task<T>): Task<Result<T, TookTooLong>> = {
  let outcome = await __time_within(ms, task)
  if outcome.ok { Result::Ok { value: task.await } } else { Result::Err { error: TookTooLong { ms } } }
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

/// `__time_now()`: whole milliseconds since 1970 began.
fn now_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::Number(None))),
  }
}

/// `__time_within(ms, task)`: a task that ends when `task` does (`ok`), or after `ms`
/// milliseconds with `task` cancelled.
fn within_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Number(None), Ty::Generic],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "time",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__time_sleep",
      backends: BackendSet::ALL,
      signature: sleep_ty,
    },
    ExternalDescriptor {
      name: "__time_now",
      backends: BackendSet::ALL,
      signature: now_ty,
    },
    ExternalDescriptor {
      name: "__time_within",
      backends: BackendSet::ALL,
      signature: within_ty,
    },
  ],
};
