//! Standard library `testing` module: what tests, and testing libraries, are made with (see
//! docs/design/run-and-test.md).
//!
//! On both backends. A test is a task that waits for its turn, as nothing in the language
//! holds functions to call later. Whose turn it is is kept by a small runtime (`testing.c`
//! natively, `js/testing.js` in JavaScript), which also tells `ds test` what happens.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
// Adds a test to the group being collected: `body` is called when its turn comes.
pub f case(name: string, body: f(): _) {
  let waiting = __run_case(name, body)
}

// Adds a group: when its turn comes `body` is called, which adds its tests, and then they
// run.
pub f group(name: string, body: f(): _) {
  let waiting = __run_group(name, body)
}

// Runs `body` once the group's tests are done. The last one added runs first.
pub f after(body: f(): _) {
  let waiting = __run_after(body)
}

// Stops the test, which has failed, saying why and where.
pub f fail(message: string, at: string = here()) {
  __stop("${message}\n  at ${at}")
}

// Where it's called, such as "src/main.ds:3:5". As a parameter's default, it's where the
// call that leaves the argument out is.
pub f here(): string = __here()

f __run_case(name: string, body: f(): _) {
  if __test_turn(name, 0).await.ok {
    let given = body().await
    __check(given)
    let next = __test_ended()
  }
}

f __run_group(name: string, body: f(): _) {
  if __test_turn(name, 1).await.ok {
    let given = body().await
    __check(given)
    let next = __test_ended()
  }
}

f __run_after(body: f(): _) {
  if __test_turn("", 2).await.ok {
    let given = body().await
    __check(given)
    let next = __test_ended()
  }
}

// What a test's `?` gave up with.
f __check(given) = match given {
  Result::Err { error } => match error {
    string text => __stop(text),
    _ => __stop(error.message()),
  },
  Option::None => __stop("the test gave `Option::None`, as a `?` does that finds nothing"),
  _ => {},
}

// What a file's tests are lowered to: `test "name" { ... }`, the end of them, and going into
// and out of a `with let`, whose value a test added inside it would find closed.
pub f __case(name: string, body: f(): _) { case(name, body) }
pub f __begin() { let first = __test_ended() }
pub f __with(change: number) { let depth = __test_within(change) }
"#;

/// `__test_turn(name, what)`: a task that ends when it's the turn of the test (0), group (1)
/// or cleaning up (2) it adds: `ok` if it should run. It's of what `net`'s leaves give.
fn turn_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None), Ty::Number(None)],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

/// `__test_ended()`: what had its turn is done, or a file's tests have all been added.
fn ended_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::Number(None))),
  }
}

/// `__test_within(change)`: a `with let` has started (1) or ended (-1).
fn within_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Number(None)],
    ret: Some(Box::new(Ty::Number(None))),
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
  ],
};
