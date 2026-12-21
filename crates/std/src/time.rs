//! Standard library `time` module: waiting (see docs/design/cancelling.md), and what time it is.
//!
//! On both backends. `within` cancels: natively that's `cancel.c`, and in JavaScript
//! `js/tasks.js`. `sleep` is over one leaf: natively the `net` runtime's, which already
//! waits for the nearest of many deadlines (`NetOp::Sleep`), and in JavaScript a timer
//! (`js/time.js`). `now` is another: the system's clock, natively `clock_gettime` and in
//! JavaScript `Date.now()`. `monotonic` is `CLOCK_MONOTONIC`, and `performance.now()`.
//!
//! Dates (`DateTime`) are written in Duckstruct, over one more leaf, `__time_offset(ms)`:
//! the system's offset from UTC at an instant, natively `localtime_r`'s `tm_gmtoff` and in
//! JavaScript `getTimezoneOffset()`, both cut toward 0 to whole minutes. Everything else,
//! the calendar, formatting and parsing, is the module's own, so both backends agree.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/time.ds");

/// `__time_sleep(ms)`: a task, of what `net`'s leaves give, though none of it means
/// anything.
fn sleep_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

/// `__time_now()`: whole milliseconds since 1970 began.
fn now_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::number())),
  }
}

/// `__time_within(ms, task)`: a task that ends when `task` does (`ok`), or after `ms`
/// milliseconds with `task` cancelled.
pub(crate) fn within_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number(), Ty::Generic],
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
    ExternalDescriptor {
      name: "__time_offset",
      backends: BackendSet::ALL,
      signature: offset_ty,
    },
    ExternalDescriptor {
      name: "__time_monotonic",
      backends: BackendSet::ALL,
      signature: monotonic_ty,
    },
  ],
};

/// `__time_offset(ms)`: the system's offset from UTC at the instant `ms`, in minutes east of
/// it, cut toward 0 to whole minutes.
fn offset_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::f64()],
    ret: Some(Box::new(Ty::f64())),
  }
}

/// `__time_monotonic()`: milliseconds, with a fraction, on a clock that never goes back.
fn monotonic_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::f64())),
  }
}
