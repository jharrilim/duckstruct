//! Standard library `http` module: HTTP/1.1 servers and clients (see docs/design/http.md).
//!
//! Native only, as `net` is (docs/design/targets.md). Written in duckstruct over `net`,
//! with no built-ins of its own: a request is read from
//! a `Connection` line by line (`read_line`) and its body with `read_exact`, and a response
//! is written as one `bytes`. A handler is a function of a `Request` that gives a
//! `Response`, or a task of one, or a `Result` of one (or a task of that): `?` works in
//! it, and an `Err` is a 500. A `Client` gives the same `Response`, or an `HttpError`, which
//! programs using the module get in their prelude.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/http.ds");

/// `__erased(f)`: the function `f`, called through its address.
fn erased_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic],
    ret: Some(Box::new(Ty::Generic)),
  }
}

/// `__erased_either(f, direct, waiting)`: `waiting` erased if `f` gives a task, or else `direct`.
fn either_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic, Ty::Generic, Ty::Generic],
    ret: Some(Box::new(Ty::Generic)),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "http",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[ExternalDescriptor {
    name: "__erased",
    backends: BackendSet::LLVM,
    signature: erased_ty,
  }, ExternalDescriptor {
    name: "__not_a_task",
    backends: BackendSet::LLVM,
    signature: erased_ty,
  }, ExternalDescriptor {
    name: "__erased_either",
    backends: BackendSet::LLVM,
    signature: either_ty,
  }],
};
