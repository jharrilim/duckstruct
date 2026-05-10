//! Standard library `file` module (use file::{ read, write }).

use crate::registry::ModuleDescriptor;

/// Embedded source for the file module. Stub bodies so that typecheck succeeds;
/// LLVM codegen emits `f_read` / `f_write` (libc-backed) in the module.
const SOURCE: &str = r#"
pub f read(path) = "";
pub f write(path, content) = 0;
"#;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "file",
  source: SOURCE,
  globals: &[],
  externals: &[],
};
