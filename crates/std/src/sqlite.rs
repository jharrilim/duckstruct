//! Standard library `sqlite` module: a database in a file (see docs/design/sqlite.md).
//!
//! Native only (docs/design/targets.md). Every call is an ordinary one that returns when
//! it's done, giving a `Result` with a `SqliteError` (which programs using the module get in
//! their prelude). A `Db` is opaque: a handle into the runtime's table of open databases,
//! which only this module's code reads.
//!
//! The leaves are steps of running a statement, which the LLVM backend implements by name
//! in `sqlite.c`, over SQLite itself, bundled. A database runs one statement at a time,
//! so they take its handle: `prepare` starts one, `bind_*` sets its parameters, `step`
//! moves to its next row, whose columns the rest read, and `finish` frees it. Nothing
//! here waits, so no other code runs between them.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/sqlite.ds");

/// A leaf's signature, written with a letter for each type: `n`umber, `s`tring, `b`ytes.
fn signature(params: &str, ret: char) -> Ty {
  let ty = |c| match c {
    's' => Ty::String(None),
    'b' => Ty::Bytes(None),
    _ => Ty::number(),
  };
  Ty::Function {
    params: params.chars().map(ty).collect(),
    ret: Some(Box::new(ty(ret))),
  }
}

const fn leaf(name: &'static str, signature: fn() -> Ty) -> ExternalDescriptor {
  ExternalDescriptor {
    name,
    backends: BackendSet::LLVM,
    signature,
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "sqlite",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    leaf("__sqlite_open", || signature("s", 'n')),
    leaf("__sqlite_close", || signature("n", 'n')),
    leaf("__sqlite_code", || signature("n", 'n')),
    leaf("__sqlite_message", || signature("n", 's')),
    leaf("__sqlite_exec", || signature("ns", 'n')),
    leaf("__sqlite_prepare", || signature("ns", 'n')),
    leaf("__sqlite_bind_null", || signature("nn", 'n')),
    leaf("__sqlite_bind_number", || signature("nnn", 'n')),
    leaf("__sqlite_bind_text", || signature("nns", 'n')),
    leaf("__sqlite_bind_bytes", || signature("nnb", 'n')),
    leaf("__sqlite_step", || signature("n", 'n')),
    leaf("__sqlite_columns", || signature("n", 'n')),
    leaf("__sqlite_name", || signature("nn", 's')),
    leaf("__sqlite_too_large", || signature("n", 'n')),
    leaf("__sqlite_kind", || signature("nn", 'n')),
    leaf("__sqlite_number", || signature("nn", 'n')),
    leaf("__sqlite_text", || signature("nn", 's')),
    leaf("__sqlite_bytes", || signature("nn", 'b')),
    leaf("__sqlite_changes", || signature("n", 'n')),
    leaf("__sqlite_last_id", || signature("n", 'n')),
    leaf("__sqlite_finish", || signature("n", 'n')),
  ],
};
