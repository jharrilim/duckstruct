//! Standard library `bench` module: what benchmarks are made with (see docs/design/bench.md).
//!
//! On both backends, so that a file with a benchmark in it still compiles for a page.
//! `hidden` is over one leaf, `__bench_hidden(value)`, which gives what it's given. The checker
//! forgets its value (`TyCheck::hide`), and a native program has an operation that LLVM can't see
//! through (`Op::Hidden`). In JavaScript it's the value itself. The rest is written over the
//! `testing` module, which gives each benchmark its turn.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/bench.ds");

/// `__bench_hidden(value)`: `value`, of a type the checker works out.
fn hidden_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic],
    ret: Some(Box::new(Ty::Generic)),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "bench",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[ExternalDescriptor {
    name: tycheck::BENCH_HIDDEN,
    backends: BackendSet::ALL,
    signature: hidden_ty,
  }],
};
