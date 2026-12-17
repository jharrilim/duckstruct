//! Standard library `file` module (use file::{ read, write, list, info, make_folder, ... }).
//!
//! Each is async and gives a `Result`: the text or bytes read, the number of bytes
//! written, what's in a folder or at a path, or a `FileError` (which programs using the
//! module get in their prelude). A `read` of a file that isn't UTF-8 is
//! `FileError::NotText`. Native only (docs/design/targets.md).
//!
//! - `read`, `read_bytes`, and `write` and `write_bytes` without a mode (`__write`,
//!   `__write_bytes`): the LLVM backend implements these itself, with its file helper thread.
//!   The leaves their source calls (`__io_read`, `__io_write`) give `{ ok, data | bytes, code }`:
//!   `data` is the file's bytes, and `code` the system's name for what went wrong (`ENOENT`).
//! - The rest are compiled: they call `__fs(what, path, arg, data)`, a job for `files.c`
//!   (docs/design/files.md), which gives `net`'s `{ ok, n, data, text }`, with the system's
//!   name for what went wrong in `text`.

use tycheck::typed_hir::Ty;
use tycheck::FxIndexMap;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
pub f read(path: string): Task<Result<string, FileError>> = {
  let r = await __io_read(path)
  if !r.ok { Result::Err { error: __file_error(r.code, path) } }
  else {
    let at = r.data.__text_error_at()
    if at < 0 { Result::Ok { value: r.data.to_text_lossy() } }
    else { Result::Err { error: FileError::NotText { path, at } } }
  }
}
pub f read_bytes(path: string): Task<Result<bytes, FileError>> = {
  let r = await __io_read(path)
  if r.ok { Result::Ok { value: r.data } } else { Result::Err { error: __file_error(r.code, path) } }
}
// With a `mode`, a file that isn't there is made with it, and one that is is given it, before
// anything is written: so a secret is never there for others to read.
pub f write(path: string, content: string, mode: string = ""): Task<Result<number, FileError>> =
  if mode.length() == 0 { __write(path, content) } else { __write_with_mode(path, content.to_bytes(), mode) }
pub f write_bytes(path: string, data: bytes, mode: string = ""): Task<Result<number, FileError>> =
  if mode.length() == 0 { __write_bytes(path, data) } else { __write_with_mode(path, data, mode) }
f __write(path: string, content: string): Task<Result<number, FileError>> = {
  let r = await __io_write(path, content.to_bytes())
  if r.ok { Result::Ok { value: r.bytes } } else { Result::Err { error: __file_error(r.code, path) } }
}
f __write_bytes(path: string, data: bytes): Task<Result<number, FileError>> = {
  let r = await __io_write(path, data)
  if r.ok { Result::Ok { value: r.bytes } } else { Result::Err { error: __file_error(r.code, path) } }
}
f __write_with_mode(path: string, data: bytes, mode: string): Task<Result<number, FileError>> = {
  let r = await __fs(8, path, mode, data)
  if r.ok { Result::Ok { value: r.n } } else { Result::Err { error: __file_error(r.text, path) } }
}
// `data` after what's in the file at `path`, which is made if it isn't there. For modules
// that write a file a piece at a time (`http`'s `download`).
pub f __append_bytes(path: string, data: bytes): Task<Result<number, FileError>> = {
  let r = await __fs(9, path, "", data)
  if r.ok { Result::Ok { value: r.n } } else { Result::Err { error: __file_error(r.text, path) } }
}

// What's at a path.
pub enum FileKind { File, Folder, Other }

// What `info` says of a path: its kind, its size in bytes, when it was last modified (whole
// milliseconds since 1970 began, as `time::now()` gives), and its permissions as octal digits,
// as `set_mode` takes them (`"644"`).
pub struct Info { kind: FileKind, size: number, modified: number, mode: string }

// The names in a folder, as `ls -a` gives them without `.` and `..`: hidden ones too, in
// order of their bytes. What isn't UTF-8 in one is replaced.
pub f list(path: string): Task<Result<[string], FileError>> = {
  let r = await __fs(0, path, "", b"")
  if !r.ok { Result::Err { error: __file_error(r.text, path) }? }
  else if r.n == 0 { [] }
  else { r.data.to_text_lossy().split("/") }
}

// What's at a path, following links.
pub f info(path: string): Task<Result<Info, FileError>> = {
  let r = await __fs(1, path, "", b"")
  if !r.ok { Result::Err { error: __file_error(r.text, path) }? }
  else {
    let [kind, size, modified, mode] = r.data.to_text_lossy().split(" ")
    Info {
      kind: if kind == "file" { FileKind::File } else if kind == "folder" { FileKind::Folder } else { FileKind::Other },
      size: __number(size),
      modified: __number(modified),
      mode,
    }
  }
}

// Whether there's something at a path (following links).
pub f exists(path: string): Task<boolean> = {
  let r = await __fs(1, path, "", b"")
  r.ok
}

// Makes a folder, and with `parents`, the folders it's in that aren't there: then one that's
// there already is fine. Whether it was made.
pub f make_folder(path: string, parents: boolean = true): Task<Result<boolean, FileError>> = {
  let r = await __fs(if parents { 3 } else { 2 }, path, "", b"")
  if r.ok { Result::Ok { value: r.n == 1 } } else { Result::Err { error: __file_error(r.text, path) } }
}

// Removes a file, a link (not what it links to) or an empty folder.
pub f remove(path: string): Task<Result<boolean, FileError>> = {
  let r = await __fs(4, path, "", b"")
  __done(r.ok, r.text, path)
}

// Removes a file, a link, or a folder and all that's in it, without following links.
pub f remove_all(path: string): Task<Result<boolean, FileError>> = {
  let r = await __fs(5, path, "", b"")
  __done(r.ok, r.text, path)
}

// Moves `from` to `to`, in one step: whatever was at `to` is replaced, and nothing ever sees
// neither. Both must be on the same file system.
pub f rename(from: string, to: string): Task<Result<boolean, FileError>> = {
  let r = await __fs(6, from, to, b"")
  let about = r.text == "ENOTEMPTY" || r.text == "EEXIST" || r.text == "EISDIR"
  __done(r.ok, r.text, if about { to } else { from })
}

// Sets a path's permissions, written as octal digits, as `chmod` takes them: `"600"`.
pub f set_mode(path: string, mode: string): Task<Result<boolean, FileError>> = {
  let r = await __fs(7, path, mode, b"")
  __done(r.ok, r.text, path)
}

f __number(text: string): number = match text.to_number() {
  Option::Some { value } => value,
  Option::None => 0,
}

f __done(ok: boolean, code: string, path: string): Result<boolean, FileError> =
  if ok { Result::Ok { value: true } } else { Result::Err { error: __file_error(code, path) } }

pub f __file_error(code: string, path: string): FileError =
  if code == "ENOENT" { FileError::NotFound { path } }
  else if code == "EACCES" || code == "EPERM" { FileError::Denied { path } }
  else if code == "EEXIST" { FileError::Exists { path } }
  else if code == "ENOTEMPTY" { FileError::NotEmpty { path } }
  else if code == "ENOTDIR" { FileError::NotFolder { path } }
  else if code == "EISDIR" { FileError::IsFolder { path } }
  else { FileError::Failed { path, code } }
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
      Ty::String(None),
      Ty::String(None),
      Ty::Bytes(None),
    ],
    ret: Some(Box::new(crate::net::outcome())),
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
      name: "__fs",
      backends: BackendSet::ALL,
      signature: fs_ty,
    },
  ],
};
