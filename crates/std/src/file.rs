//! Standard library `file` module (use file::{ read, write }).
//!
//! `read` and `write` are async: each awaits a built-in leaf the backends implement by
//! name, in a waiting form and a blocking one (for `sync`). A failed read gives `""`, and
//! `write` gives `0`.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
pub f read(path: string) = await __io_read(path);
pub f write(path: string, content: string) = await __io_write(path, content);
"#;

fn io_read_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::Task(Box::new(Ty::String(None))))),
  }
}

fn io_write_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None), Ty::String(None)],
    ret: Some(Box::new(Ty::Task(Box::new(Ty::Number(None))))),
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
