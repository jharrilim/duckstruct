//! Standard library `testing` module: what tests, and testing libraries, are made with (see
//! docs/design/run-and-test.md).
//!
//! On both backends. A test is a task that waits for its turn, as nothing in the language
//! holds functions to call later. Whose turn it is is kept by a small runtime (`testing.c`
//! natively, `js/testing.js` in JavaScript), which also tells `ds test` what happens.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/testing.ds");

/// `__test_turn(name, what)`: a task that ends when it's the turn of the test (0), group (1)
/// or cleaning up (2), or benchmark (3), it adds: `ok` if it should run. It's of what `net`'s leaves give.
fn turn_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None), Ty::number()],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

/// `__test_ended()`: what had its turn is done, or a file's tests have all been added.
fn ended_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::number())),
  }
}

/// `__test_within(change)`: a `with let` has started (1) or ended (-1).
fn within_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(Ty::number())),
  }
}

/// `__test_sample(rounds, ms)`: how long some rounds of a benchmark took.
fn sample_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number(), Ty::number()],
    ret: Some(Box::new(Ty::number())),
  }
}

/// `__test_paired()`: 1 when a benchmark takes turns with another build of it. And
/// `__test_await_turn()`, which then waits for its turn: 1 to take a sample, and 0 when it's done.
fn turns_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::number())),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "testing",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__test_turn",
      backends: BackendSet::ALL,
      signature: turn_ty,
    },
    ExternalDescriptor {
      name: "__test_ended",
      backends: BackendSet::ALL,
      signature: ended_ty,
    },
    ExternalDescriptor {
      name: "__test_within",
      backends: BackendSet::ALL,
      signature: within_ty,
    },
    ExternalDescriptor {
      name: "__test_sample",
      backends: BackendSet::ALL,
      signature: sample_ty,
    },
    ExternalDescriptor {
      name: "__test_paired",
      backends: BackendSet::ALL,
      signature: turns_ty,
    },
    ExternalDescriptor {
      name: "__test_await_turn",
      backends: BackendSet::ALL,
      signature: turns_ty,
    },
  ],
};
