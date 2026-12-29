//! Standard library `http` module: HTTP/1.1 servers and clients (see docs/design/http.md).
//!
//! Native only, as `net` is (docs/design/targets.md). Written in duckstruct over `net`,
//! with no built-ins of its own but reading the environment: a request is read from
//! a `Connection` line by line (`read_line`) and its body with `read_exact`, and a response
//! is written as one `bytes`. A handler is a function of a `Request` that gives a
//! `Response`, or a task of one, or a `Result` of one (or a task of that): `?` works in
//! it, and an `Err` is a 500. A `Client` gives the same `Response`, or an `HttpError`, which
//! programs using the module get in their prelude.

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/http.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "http",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  // What says which proxy to use (`Proxy::Environment`).
  externals: &[ExternalDescriptor {
    name: "__env_get",
    backends: BackendSet::ALL,
    signature: crate::file::env_get_ty,
  }],
};
