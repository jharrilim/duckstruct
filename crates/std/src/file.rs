//! Standard library `file` module (use file::{ read, write }).
//!
//! `read` and `write` are async and give `Result`s: the text read, or the number of bytes
//! written, or a `FileError` (which programs using the module get in their prelude). Each
//! awaits a built-in leaf the backends implement by name, in a waiting form and a blocking
//! one (for `sync`), giving `{ ok, text | bytes, code }`: `code` is the system's name for
//! what went wrong (`ENOENT`, ...). The LLVM backend implements `read` and `write`
//! themselves, with the same results.

use tycheck::typed_hir::Ty;
use tycheck::FxIndexMap;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
pub f read(path: string): Task<Result<string, FileError>> = {
  let r = await __io_read(path)
  if r.ok { Result::Ok { value: r.text } } else { Result::Err { error: __file_error(r.code, path) } }
}
pub f write(path: string, content: string): Task<Result<number, FileError>> = {
  let r = await __io_write(path, content)
  if r.ok { Result::Ok { value: r.bytes } } else { Result::Err { error: __file_error(r.code, path) } }
}
f __file_error(code: string, path: string): FileError =
  if code == "ENOENT" { FileError::NotFound { path } }
  else if code == "EACCES" || code == "EPERM" { FileError::Denied { path } }
  else { FileError::Failed { path } }
"#;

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
    ret: Some(Box::new(outcome("text", Ty::String(None)))),
  }
}

fn io_write_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None), Ty::String(None)],
    ret: Some(Box::new(outcome("bytes", Ty::Number(None)))),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "file",
  source: SOURCE,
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
  ],
};
