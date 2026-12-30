//! Standard library `file` module (use file::{ read, write, list, info, make_folder, open, ... }).
//!
//! Each is async and gives a `Result`: the text or bytes read, the number of bytes
//! written, what's in a folder or at a path, or a `FileError` (which programs using the
//! module get in their prelude). A `read` of a file that isn't UTF-8 is
//! `FileError::NotText`. Native only (docs/design/targets.md).
//!
//! - `read`, `read_bytes`, and `write` and `write_bytes` without a mode, of a path that's a string
//!   (`__read`, `__write` and so on): the LLVM backend implements these itself, with its file helper thread.
//!   The leaves their source calls (`__io_read`, `__io_write`) give `{ ok, data | bytes, code }`:
//!   `data` is the file's bytes, and `code` the system's name for what went wrong (`ENOENT`).
//! - The rest are compiled: they call `__fs(what, path, arg, data)`, a job for `files.c`
//!   (docs/design/files.md), which gives `net`'s `{ ok, n, data, text }`, with the system's
//!   name for what went wrong in `text`. The path and `arg` (another path, or a mode) are bytes, as
//!   the system has paths: a name that isn't UTF-8 is one a program can only have as `bytes`.
//! - `open` is `__fs(9, path, mode, permissions)`, whose `n` is the open file's number. What's
//!   done with one is `__fh(what, file, a, b, data)`, from 100 (`files.c` has the list), in the
//!   order asked for; and `__fh_close(file)`, 1 or 0 if it was closed already, which doesn't
//!   wait (docs/design/open-files.md).

use tycheck::typed_hir::Ty;
use tycheck::FxIndexMap;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/file.ds");

/// `{ ok: boolean, <value>: ..., code: string }`: what a leaf's task gives.
fn outcome(value: &str, ty: Ty) -> Ty {
  let mut fields = FxIndexMap::default();
  fields.insert("ok".to_string(), Ty::Boolean(None));
  fields.insert(value.to_string(), ty);
  fields.insert("code".to_string(), Ty::String(None));
  Ty::Task(Box::new(Ty::Object(Some(fields))))
}

fn io_read_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(outcome("data", Ty::Bytes(None)))),
  }
}

fn io_write_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None), Ty::Bytes(None)],
    ret: Some(Box::new(outcome("bytes", Ty::number()))),
  }
}

/// `__fs(what, path, arg, data)`: a job for `files.c`, which gives `net`'s outcome.
fn fs_ty() -> Ty {
  Ty::Function {
    params: vec![
      Ty::number(),
      Ty::Bytes(None),
      Ty::Bytes(None),
      Ty::Bytes(None),
    ],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

/// `__fh(what, file, a, b, data)`: something done with an open file, after what was asked
/// before; `net`'s outcome.
fn fh_ty() -> Ty {
  let n = Ty::number();
  Ty::Function {
    params: vec![n.clone(), n.clone(), n.clone(), n, Ty::Bytes(None)],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

/// `__file_blocking()`: whether this is called by `sync`, where `__read` and the like do their work at
/// once, and no other task goes on meanwhile.
fn blocking_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::Boolean(None))),
  }
}

/// `__fh_close(file)`: 1, or 0 if it was closed already.
fn fh_close_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(Ty::number())),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "file",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__io_read",
      backends: BackendSet::ALL,
      signature: io_read_ty,
    },
    ExternalDescriptor {
      name: "__io_write",
      backends: BackendSet::ALL,
      signature: io_write_ty,
    },
    ExternalDescriptor {
      name: "__file_blocking",
      backends: BackendSet::ALL,
      signature: blocking_ty,
    },
    ExternalDescriptor {
      name: "__fs",
      backends: BackendSet::ALL,
      signature: fs_ty,
    },
    ExternalDescriptor {
      name: "__fh",
      backends: BackendSet::ALL,
      signature: fh_ty,
    },
    ExternalDescriptor {
      name: "__fh_close",
      backends: BackendSet::ALL,
      signature: fh_close_ty,
    },
    ExternalDescriptor {
      name: "__env_get",
      backends: BackendSet::ALL,
      signature: env_get_ty,
    },
  ],
};

/// `__env_get(name)`: the environment variable's value, or "" (as `os` has it), for `$TMPDIR`.
pub(crate) fn env_get_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}
