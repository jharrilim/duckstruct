//! Standard library `file` module (use file::{ read, write, list, info, make_folder, open, ... }).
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
//! - `open` is `__fs(9, path, mode, permissions)`, whose `n` is the open file's number. What's
//!   done with one is `__fh(what, file, a, b, data)`, from 100 (`files.c` has the list), in the
//!   order asked for; and `__fh_close(file)`, 1 or 0 if it was closed already, which doesn't
//!   wait (docs/design/open-files.md).

use tycheck::typed_hir::Ty;
use tycheck::FxIndexMap;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
use time::{ sleep }
use path::{ join, normalize, matches }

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

// The paths that fit the wildcard `pattern`, as `path::matches` has wildcards, sorted: written
// as the pattern writes them, so relative ones are from the current folder. Folders are
// looked in only as far as the pattern needs, and `**` goes into neither hidden folders nor
// links to folders. One that can't be read is passed over, as shells do.
pub f glob(pattern: string): Task<[string]> = {
  let parts = pattern.split("/")
  let fixed = for part in parts |0| |n| if __wild(part) { break n } else { n + 1 }
  if fixed == parts.length() { if await exists(pattern) { [pattern] } else { [] } }
  else {
    let start = parts.slice(0, fixed).join("/")
    let written = if fixed == 0 { "" } else { start + "/" }
    let dir = if fixed == 0 { "." } else if start.length() == 0 { "/" } else { start }
    (await __glob_in(dir, written, parts.slice(fixed))).sort()
  }
}

f __wild(part: string): boolean =
  part.contains("*") || part.contains("?") || part.contains("[") || part.contains("\\")

// What fits the pattern's parts `rest` in the folder `dir`, which the results are written in as
// `written`.
f __glob_in(dir: string, written: string, rest: [string]): Task<[string]> = {
  let part = rest[0]
  let more = rest.slice(1)
  let r = await __fs(0, dir, "", b"")
  let names = if !r.ok || r.n == 0 { [] } else { r.data.to_text_lossy().split("/") }
  // `**` as no parts at all.
  let here = if part == "**" && more.length() > 0 { await __glob_in(dir, written, more) } else { [] }
  for name in names |here| |found| {
    let at = join(dir, name)
    let shown = written + name
    if part == "**" {
      if name.starts_with(".") { found }
      else {
        let with_it = if more.length() == 0 { found.push(shown) } else { found }
        if await __is_folder(12, at) { __both(with_it, await __glob_in(at, shown + "/", rest)) } else { with_it }
      }
    }
    else if !matches(name, part) { found }
    else if more.length() == 0 { found.push(shown) }
    else if await __is_folder(1, at) { __both(found, await __glob_in(at, shown + "/", more)) }
    else { found }
  }
}

// Whether `at` is a folder: following links (`info`'s job, 1), or not (12).
f __is_folder(job: number, at: string): Task<boolean> = {
  let r = await __fs(job, at, "", b"")
  r.ok && r.data.to_text_lossy().starts_with("folder ")
}

f __both(xs: [string], ys: [string]): [string] = for y in ys |xs| |all| all.push(y)

f __number(text: string): number = match text.to_number() {
  Option::Some { value } => value,
  Option::None => 0,
}

// How a file is opened.
pub enum OpenMode {
  // To read. It must be there.
  Read,
  // To write: made if it isn't there, and emptied if it is.
  Write,
  // To write at its end, whatever else writes to it too: made if it isn't there.
  Append,
  // To read and write: made if it isn't there, and never emptied.
  Update,
  // To read and write a file that isn't there yet: `FileError::Exists` if it is.
  New,
}

// Where `seek` counts from.
pub enum SeekFrom { Start, Current, End }

// A file that's open, to read and write a part at a time (docs/design/open-files.md). What's
// done with one happens in the order it was asked for. `close` it, or open it in a `with let`.
pub opaque struct File { handle: number, path: string }

// Opens a file. With `permissions` (octal digits, as `write`'s `mode`), a file it can make
// has them, whether it made it or not: not one opened to read.
pub f open(path: string, mode: OpenMode = OpenMode::Read, permissions: string = ""): Task<Result<File, FileError>> = {
  let letter = match mode {
    OpenMode::Read => "r", OpenMode::Write => "w", OpenMode::Append => "a",
    OpenMode::Update => "u", OpenMode::New => "n",
  }
  let r = await __fs(9, path, letter, permissions.to_bytes())
  if r.ok { Result::Ok { value: File { handle: r.n, path } } }
  else { Result::Err { error: __file_error(r.text, path) } }
}

trait OpenFile {
  f read(self, max: number = 65536);
  f read_line(self);
  f read_to_end(self);
  f write(self, data: bytes);
  f write_text(self, text: string);
  f read_at(self, offset: number, n: number);
  f write_at(self, offset: number, data: bytes);
  f seek(self, offset: number, from: SeekFrom = SeekFrom::Start);
  f position(self);
  f size(self);
  f truncate(self, length: number);
  f sync_to_disk(self);
  f lock(self, shared: boolean = false);
  f try_lock(self, shared: boolean = false);
  f unlock(self);
  f close(self);
}

impl OpenFile for File {
  // Some of what's after the cursor, at most `max` bytes, or `None` at the end.
  f read(self, max: number): Task<Result<Option<bytes>, FileError>> = {
    let r = await __fh(100, self.handle, max, 0, b"")
    if !r.ok { Result::Err { error: __file_error(r.text, self.path) } }
    else if r.n == 0 { Result::Ok { value: Option::None } }
    else { Result::Ok { value: Option::Some { value: r.data } } }
  }
  // The next line, without its `\n` or `\r\n`, or `None` at the end.
  f read_line(self): Task<Result<Option<string>, FileError>> = {
    let r = await __fh(101, self.handle, 0, 0, b"")
    let at = r.data.__text_error_at()
    if !r.ok { Result::Err { error: __file_error(r.text, self.path) } }
    else if at >= 0 { Result::Err { error: FileError::NotText { path: self.path, at } } }
    else if r.n == 0 { Result::Ok { value: Option::None } }
    else { Result::Ok { value: Option::Some { value: r.data.to_text_lossy() } } }
  }
  // All that's after the cursor.
  f read_to_end(self): Task<Result<bytes, FileError>> = {
    let r = await __fh(102, self.handle, 0, 0, b"")
    if r.ok { Result::Ok { value: r.data } } else { Result::Err { error: __file_error(r.text, self.path) } }
  }
  // Writes at the cursor (at the end, opened to append): how many bytes.
  f write(self, data: bytes): Task<Result<number, FileError>> = {
    let r = await __fh(103, self.handle, 0, 0, data)
    __number_of(r.ok, r.n, r.text, self.path)
  }
  f write_text(self, text: string): Task<Result<number, FileError>> = {
    let r = await __fh(103, self.handle, 0, 0, text.to_bytes())
    __number_of(r.ok, r.n, r.text, self.path)
  }
  // `n` bytes from `offset`, fewer only at the end, without moving the cursor.
  f read_at(self, offset: number, n: number): Task<Result<bytes, FileError>> = {
    let r = await __fh(104, self.handle, offset, n, b"")
    if r.ok { Result::Ok { value: r.data } } else { Result::Err { error: __file_error(r.text, self.path) } }
  }
  // Writes at `offset`, without moving the cursor: how many bytes. Not to a file opened to
  // append, which writes only at its end.
  f write_at(self, offset: number, data: bytes): Task<Result<number, FileError>> = {
    let r = await __fh(105, self.handle, offset, 0, data)
    __number_of(r.ok, r.n, r.text, self.path)
  }
  // Moves the cursor: where it is then, from the start.
  f seek(self, offset: number, from: SeekFrom): Task<Result<number, FileError>> = {
    let whence = match from { SeekFrom::Start => 0, SeekFrom::Current => 1, SeekFrom::End => 2 }
    let r = await __fh(106, self.handle, offset, whence, b"")
    __number_of(r.ok, r.n, r.text, self.path)
  }
  // Where the cursor is, from the start.
  f position(self): Task<Result<number, FileError>> = {
    let r = await __fh(106, self.handle, 0, 1, b"")
    __number_of(r.ok, r.n, r.text, self.path)
  }
  // How many bytes it has.
  f size(self): Task<Result<number, FileError>> = {
    let r = await __fh(107, self.handle, 0, 0, b"")
    __number_of(r.ok, r.n, r.text, self.path)
  }
  // Cuts it to `length` bytes, or makes it that long with zeros. The cursor stays.
  f truncate(self, length: number): Task<Result<boolean, FileError>> = {
    let r = await __fh(108, self.handle, length, 0, b"")
    __done(r.ok, r.text, self.path)
  }
  // Waits until what's been written is on the disk (`fsync`).
  f sync_to_disk(self): Task<Result<boolean, FileError>> = {
    let r = await __fh(109, self.handle, 0, 0, b"")
    __done(r.ok, r.text, self.path)
  }
  // Waits until the file is locked for this handle: alone, or `shared` with other shared
  // ones. A lock is advisory: only those that ask for one wait for it.
  f lock(self, shared: boolean): Task<Result<boolean, FileError>> = {
    // Tried again and again, waiting longer each time up to 50 ms, so `within` can give up on
    // it and nothing waits on a thread that can't be stopped.
    let code = while true |1| |wait| {
      let r = await __fh(110, self.handle, 0, if shared { 1 } else { 0 }, b"")
      if !r.ok || r.n == 1 { break r.text }
      await sleep(wait)
      if wait < 32 { wait * 2 } else { 50 }
    }
    if code == "" { Result::Ok { value: true } } else { Result::Err { error: __file_error(code, self.path) } }
  }
  // Locks it if nobody else has: whether it's locked now.
  f try_lock(self, shared: boolean): Task<Result<boolean, FileError>> = {
    let r = await __fh(110, self.handle, 0, if shared { 1 } else { 0 }, b"")
    if r.ok { Result::Ok { value: r.n == 1 } } else { Result::Err { error: __file_error(r.text, self.path) } }
  }
  f unlock(self): Task<Result<boolean, FileError>> = {
    let r = await __fh(111, self.handle, 0, 0, b"")
    __done(r.ok, r.text, self.path)
  }
  // Closes it, after what was asked before, and lets go of its lock. Whether it was open.
  f close(self): boolean = __fh_close(self.handle) > 0
}

// A file made for the program alone, empty and open to read and write as `file`. Closing it,
// which a `with let` does, closes the file and removes it.
pub struct TempFile { path: string, file: File }

// A folder made for the program alone, empty. Closing it, which a `with let` does, removes it
// and all that's in it.
pub struct TempFolder { path: string }

// Where temporary files go: `$TMPDIR`, or `/tmp`, as `os::temp_dir()` has it.
f __temp_dir(): string = {
  let set = __env_get("TMPDIR")
  if set.length() > 0 { normalize(set) } else { "/tmp" }
}

// A new file in the temporary folder, named `prefix` and six characters no other file there
// has. Only its owner can read and write it.
pub f temp_file(prefix: string = ""): Task<Result<TempFile, FileError>> = {
  let template = join(__temp_dir(), prefix + "XXXXXX")
  if prefix.contains("/") { Result::Err { error: __file_error("EINVAL", template) } }
  else {
    let r = await __fs(10, template, "", b"")
    if !r.ok { Result::Err { error: __file_error(r.text, template) } }
    else {
      let made = r.data.to_text_lossy()
      Result::Ok { value: TempFile { path: made, file: File { handle: r.n, path: made } } }
    }
  }
}

// A new folder in the temporary folder, named as `temp_file`'s files are. Only its owner can
// use it.
pub f temp_folder(prefix: string = ""): Task<Result<TempFolder, FileError>> = {
  let template = join(__temp_dir(), prefix + "XXXXXX")
  if prefix.contains("/") { Result::Err { error: __file_error("EINVAL", template) } }
  else {
    let r = await __fs(11, template, "", b"")
    if r.ok { Result::Ok { value: TempFolder { path: r.data.to_text_lossy() } } }
    else { Result::Err { error: __file_error(r.text, template) } }
  }
}

trait Temporary { f close(self); }

impl Temporary for TempFile {
  // Closes the file, and removes it after what was asked of it before. Closing it again does
  // nothing.
  f close(self): boolean = {
    let closed = self.file.close()
    let _ = __fs(4, self.path, "", b"")
    closed
  }
}

impl Temporary for TempFolder {
  // Removes it, and all that's in it, after what was asked before.
  f close(self): boolean = {
    let _ = __fs(5, self.path, "", b"")
    true
  }
}


f __number_of(ok: boolean, n: number, code: string, path: string): Result<number, FileError> =
  if ok { Result::Ok { value: n } } else { Result::Err { error: __file_error(code, path) } }

f __done(ok: boolean, code: string, path: string): Result<boolean, FileError> =
  if ok { Result::Ok { value: true } } else { Result::Err { error: __file_error(code, path) } }

pub f __file_error(code: string, path: string): FileError =
  if code == "ENOENT" { FileError::NotFound { path } }
  else if code == "EACCES" || code == "EPERM" { FileError::Denied { path } }
  else if code == "EEXIST" { FileError::Exists { path } }
  else if code == "ENOTEMPTY" { FileError::NotEmpty { path } }
  else if code == "ENOTDIR" { FileError::NotFolder { path } }
  else if code == "EISDIR" { FileError::IsFolder { path } }
  else if code == "ECLOSED" { FileError::Closed { path } }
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

/// `__fh(what, file, a, b, data)`: something done with an open file, after what was asked
/// before; `net`'s outcome.
fn fh_ty() -> Ty {
  let n = Ty::number();
  Ty::Function {
    params: vec![n.clone(), n.clone(), n.clone(), n, Ty::Bytes(None)],
    ret: Some(Box::new(crate::net::outcome())),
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
fn env_get_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}
