//! Standard library `os` module (`use os::{ env, args, exit, run, spawn, stdin, eprint }`):
//! the program and the system it runs on: its environment variables, its arguments, its exit
//! status, its stdin, stdout and stderr, and running other programs (see docs/design/process.md), which gives a
//! `ProcessError` (which programs using the module get in their prelude) when one can't be.
//!
//! - `__env_has(name)`: whether the variable is set (to anything, `""` included).
//! - `__env_get(name)`: its value, or `""` when it isn't set.
//! - `__os_arg_count()`, and `__os_arg(i)`: the arguments, from 0, without the program's name.
//! - `__os_exit(status)`: ends the program. `exit` has checked that it's a status.
//! - `__os_spawn(program, args, count, env, count, cwd, in, out, err)`: starts a program, and
//!   gives a handle, or 0, and then `__os_problem()` says why. `args` and `env` hold each
//!   argument or `name=value` followed by a NUL, and how many there should be: one that has a
//!   NUL of its own makes more. The last three say what its streams are: 0 for a pipe, 1 for
//!   the program's own, and 2 for nothing.
//! - `__os_stream(handle, i)`: the handle of its stdin, stdout or stderr, if it's a pipe, which
//!   `net`'s leaves then read and write.
//! - `__os_ended(handle)`: a task that gives how it ended: `n`, its status, or `text`, the
//!   signal that ended it.
//! - `__os_stop(handle)`: asks it to end (SIGTERM). 1, or 0 if it already has.
//! - `__os_end(handle)`: kills it if it's still running, and closes it.
//!
//! These are in `process.c`, with `net.c`.
//!
//! - `__os_stdin()`: the handle of the program's own stdin, which `net`'s leaves then read. The
//!   same each time, so what one read has taken in and not given is there for the next. In
//!   `net.c`, as it's read as a child's stdout is.
//! - `__os_is_tty()`: whether stdin is a terminal (`isatty`).
//! - `__os_write(x, fd, line)`: writes `x` to stdout (1) or stderr (2) as `print` does, and
//!   then a newline if `line`. It takes what `print` takes, and is lowered as it is.
//!
//! Native only (docs/design/targets.md). Nothing here is worked out when compiling: the
//! environment and the arguments are those the program runs with. The module refuses an empty
//! name, and one with `=`, which no variable can have, before asking either leaf.

use tycheck::typed_hir::Ty;

use crate::net::external;
use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
// The environment variable `name`'s value, or `None` when it isn't set. A name that's
// empty or holds `=` is never set.
pub f env(name: string): Option<string> =
  if name.length() == 0 || name.contains("=") { Option::None }
  else if __env_has(name) { Option::Some { value: __env_get(name) } }
  else { Option::None }

// The arguments the program was started with, without its own name. What isn't UTF-8 in one
// is replaced, as a string has to be.
pub f args(): [string] = for i in 0..__os_arg_count() { __os_arg(i).to_bytes().to_text_lossy() }

// Ends the program with `status`. The system keeps only its low 8 bits, so 256 would look
// like success: anything but a whole number from 0 to 255 is a mistake, and stops the program.
pub f exit(status: number) = {
  if !(status >= 0 && status <= 255 && status % 1 == 0) {
    __stop("an exit status is a whole number from 0 to 255, not " + status)
  }
  __os_exit(status)
}

// How a program ended.
pub enum Exit {
  // With 0.
  Success,
  // With another status, from 1 to 255: what it means is up to the program.
  Code { code: number },
  // By a signal, such as "SIGKILL".
  Signal { name: string },
}

// What a program that's been run left: how it ended, and what it wrote.
pub struct Output { exit: Exit, stdout: bytes, stderr: bytes }

trait Outcome {
  f ok(self);
  f text(self);
}

impl Outcome for Output {
  // Whether it ended with 0.
  f ok(self): boolean = self.exit == Exit::Success
  // What it wrote to stdout, as text. What isn't UTF-8 in it is replaced.
  f text(self): string = self.stdout.to_text_lossy()
}

// What a program's stdin, stdout or stderr is.
pub enum Stdio {
  // Written or read through its `Child`.
  Pipe,
  // The same as our own.
  Inherit,
  // Nothing to read, and what's written goes nowhere.
  Null,
}

// A program that's been started: its handle, and those of its pipes (0 for what isn't one).
pub opaque struct Child { handle: number, program: string, input: number, output: number, errors: number }

// What a program writes to stderr.
pub opaque struct Reader { handle: number, program: string }

trait Running {
  f read(self);
  f read_line(self);
  f read_to_end(self);
  f stderr(self);
  f write(self, data: bytes);
  f write_text(self, text: string);
  f close_write(self);
  f wait(self);
  f stop(self);
  f close(self);
}

impl Running for Child {
  // Its stdout: some of it, a line, or all the rest.
  f read(self): Task<Result<Option<bytes>, ProcessError>> = {
    let r = await __net_read(self.output, 0, 0)
    __some(r.ok, r.n == 1, r.data, r.text, self.program)
  }
  f read_line(self): Task<Result<Option<string>, ProcessError>> = {
    let r = await __net_read(self.output, 2, 0)
    __line(r.ok, r.n == 1, r.data, r.text, self.program)
  }
  f read_to_end(self): Task<Result<bytes, ProcessError>> = {
    let r = await __net_read(self.output, 3, 0)
    if r.ok { Result::Ok { value: r.data } }
    else { Result::Err { error: __process_error(r.text, self.program, "", 0) } }
  }
  f stderr(self): Reader = Reader { handle: self.errors, program: self.program }
  f write(self, data: bytes): Task<Result<number, ProcessError>> = {
    let r = await __net_write(self.input, data)
    __count(r.ok, r.n, r.text, self.program)
  }
  f write_text(self, text: string): Task<Result<number, ProcessError>> = {
    let r = await __net_write(self.input, text.to_bytes())
    __count(r.ok, r.n, r.text, self.program)
  }
  f close_write(self): Task<Result<boolean, ProcessError>> = {
    let r = await __net_close_write(self.input)
    if r.ok { Result::Ok { value: true } }
    else { Result::Err { error: __process_error(r.text, self.program, "", 0) } }
  }
  // How it ended, once it has.
  f wait(self): Task<Result<Exit, ProcessError>> = {
    let r = await __os_ended(self.handle)
    if r.ok { Result::Ok { value: __exit(r.n, r.text) } }
    else { Result::Err { error: __process_error(r.text, self.program, "", 0) } }
  }
  // Asks it to end. Whether it was still running.
  f stop(self): boolean = __os_stop(self.handle) > 0
  // Kills it if it's still running. Whether it was open.
  f close(self): boolean = __os_end(self.handle) > 0
}

trait Reads {
  f read(self);
  f read_line(self);
  f read_to_end(self);
}

impl Reads for Reader {
  f read(self): Task<Result<Option<bytes>, ProcessError>> = {
    let r = await __net_read(self.handle, 0, 0)
    __some(r.ok, r.n == 1, r.data, r.text, self.program)
  }
  f read_line(self): Task<Result<Option<string>, ProcessError>> = {
    let r = await __net_read(self.handle, 2, 0)
    __line(r.ok, r.n == 1, r.data, r.text, self.program)
  }
  f read_to_end(self): Task<Result<bytes, ProcessError>> = {
    let r = await __net_read(self.handle, 3, 0)
    if r.ok { Result::Ok { value: r.data } }
    else { Result::Err { error: __process_error(r.text, self.program, "", 0) } }
  }
}

// The program's own stdin, read as a child's stdout is. There's one: every `Stdin` reads the
// same, and nothing closes it, so it has no `close()`, and isn't for a `with let`.
pub opaque struct Stdin { handle: number }

// The program's stdin.
pub f stdin(): Stdin = Stdin { handle: __os_stdin() }

// Whether the program's stdin is a terminal, rather than a pipe, a file or nothing.
pub f is_tty(): boolean = __os_is_tty()

// The program's stdout or stderr, to write to as `print` does: straight away, with nothing
// kept back, so a prompt without a newline is on the screen before what's typed after it.
pub opaque struct Writer { fd: number }

// The program's stdout, where `print` writes.
pub f stdout(): Writer = Writer { fd: 1 }

// The program's stderr, for what isn't its output: messages, progress, warnings.
pub f stderr(): Writer = Writer { fd: 2 }

// `print`, to stderr.
pub f eprint(x) = __os_write(x, 2, true)

trait Writes {
  f print(self, x);
  f write(self, x);
}

impl Writes for Writer {
  // `x` and a newline, as `print` writes them.
  f print(self, x) = __os_write(x, self.fd, true)
  // `x` alone, without a newline.
  f write(self, x) = __os_write(x, self.fd, false)
}

impl Reads for Stdin {
  f read(self): Task<Result<Option<bytes>, ProcessError>> = {
    let r = await __net_read(self.handle, 0, 0)
    __some(r.ok, r.n == 1, r.data, r.text, "stdin")
  }
  f read_line(self): Task<Result<Option<string>, ProcessError>> = {
    let r = await __net_read(self.handle, 2, 0)
    __line(r.ok, r.n == 1, r.data, r.text, "stdin")
  }
  f read_to_end(self): Task<Result<bytes, ProcessError>> = {
    let r = await __net_read(self.handle, 3, 0)
    if r.ok { Result::Ok { value: r.data } }
    else { Result::Err { error: __process_error(r.text, "stdin", "", 0) } }
  }
}

f __some(ok: boolean, end: boolean, data: bytes, code: string, program: string): Result<Option<bytes>, ProcessError> =
  if !ok { Result::Err { error: __process_error(code, program, "", 0) } }
  else if end { Result::Ok { value: Option::None } }
  else { Result::Ok { value: Option::Some { value: data } } }

f __line(ok: boolean, end: boolean, data: bytes, code: string, program: string): Result<Option<string>, ProcessError> = {
  let at = data.__text_error_at()
  if !ok || at >= 0 { Result::Err { error: __process_error(if ok { "TEXT" } else { code }, program, "", at) } }
  else if end { Result::Ok { value: Option::None } }
  else { Result::Ok { value: Option::Some { value: data.to_text_lossy() } } }
}

f __count(ok: boolean, n: number, code: string, program: string): Result<number, ProcessError> =
  if ok { Result::Ok { value: n } }
  else { Result::Err { error: __process_error(code, program, "", 0) } }

// Starts `program`, as `run` does, without waiting for it: what it gives is to read from,
// write to, wait for and stop. Unless it's told otherwise, its stdout is to read, its stderr
// is our own, and there's nothing in its stdin.
pub f spawn(
  program: string,
  args: [string] = [],
  cwd: string = "",
  env: Map<string, string> = [:],
  stdin: Stdio = Stdio::Null,
  stdout: Stdio = Stdio::Pipe,
  stderr: Stdio = Stdio::Inherit,
): Result<Child, ProcessError> = __start(program, args, cwd, env, __stdio(stdin), __stdio(stdout), __stdio(stderr))

f __stdio(s: Stdio): number = match s {
  Stdio::Pipe => 0,
  Stdio::Inherit => 1,
  Stdio::Null => 2,
}

// Runs `program` to its end, in the folder `cwd` (or our own), with `env` on top of our own
// environment, and `input` to read from stdin. No shell is involved: `args` reach it as they
// are. Cancelled (`time::within`), it's killed.
pub f run(
  program: string,
  args: [string] = [],
  cwd: string = "",
  env: Map<string, string> = [:],
  input: bytes = b"",
): Task<Result<Output, ProcessError>> =
  with let child = __start(program, args, cwd, env, 0, 0, 0)? {
    // All at once: a child waiting for us to read one stream never ends the other. These are
    // the leaves themselves, which give tasks even in a `sync` call, where a function that
    // waits would run to its end first.
    let sent = __net_write(child.input, input)
    let closed = __net_close_write(child.input)
    let out = __net_read(child.output, 3, 0)
    let err = __net_read(child.errors, 3, 0)
    let ended = __os_ended(child.handle)
    // One that ends without reading all its input (`head`) has still done its work, so how
    // `sent` went doesn't matter.
    let _ = await [sent, closed]
    let stdout = out.await
    let stderr = err.await
    let end = ended.await
    if !stdout.ok || !stderr.ok {
      Result::Err { error: __process_error(stdout.text + stderr.text, program, cwd, 0) }?
    } else { Output { exit: __exit(end.n, end.text), stdout: stdout.data, stderr: stderr.data } }
  }

f __exit(status: number, signal: string): Exit =
  if signal != "" { Exit::Signal { name: signal } }
  else if status == 0 { Exit::Success }
  else { Exit::Code { code: status } }

f __start(
  program: string,
  args: [string],
  cwd: string,
  env: Map<string, string>,
  stdin: number,
  stdout: number,
  stderr: number,
): Result<Child, ProcessError> = {
  let nul = [0].to_bytes().to_text_lossy()
  let given = for a in args |""| |acc| acc + a + nul
  let set = for { key, value } in env |""| |acc| acc + key + "=" + value + nul
  let named = !env.keys().any(f(name) = name == "" || name.contains("="))
  let handle = if named {
    __os_spawn(program, given.to_bytes(), args.length(), set.to_bytes(), env.length(), cwd, stdin, stdout, stderr)
  } else { 0 }
  if handle > 0 {
    Result::Ok { value: Child {
      handle,
      program,
      input: __os_stream(handle, 0),
      output: __os_stream(handle, 1),
      errors: __os_stream(handle, 2),
    } }
  } else {
    let code = if named { __os_problem() } else { "EINVAL" }
    Result::Err { error: __process_error(code, program, cwd, 0) }
  }
}

// Every `ProcessError` is made here, so that natively they all have one layout. `at` is where
// what isn't UTF-8 starts. A child that has ended, or closed its stdin, can't be written to.
f __process_error(code: string, program: string, cwd: string, at: number): ProcessError =
  if code == "CLOSED" || code == "EPIPE" { ProcessError::Closed { program } } else
  if code == "ENOENT" { ProcessError::NotFound { program } }
  else if code == "EACCES" || code == "EPERM" { ProcessError::Denied { program } }
  else if code == "FOLDER" { ProcessError::NoFolder { path: cwd } }
  else if code == "TEXT" { ProcessError::NotText { program, at } }
  else { ProcessError::Failed { program, code } }
"#;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "os",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__env_has",
      backends: BackendSet::ALL,
      signature: string_to_boolean,
    },
    ExternalDescriptor {
      name: "__env_get",
      backends: BackendSet::ALL,
      signature: string_to_string,
    },
    ExternalDescriptor {
      name: "__os_arg_count",
      backends: BackendSet::ALL,
      signature: arg_count_ty,
    },
    ExternalDescriptor {
      name: "__os_arg",
      backends: BackendSet::ALL,
      signature: arg_ty,
    },
    ExternalDescriptor {
      name: "__os_exit",
      backends: BackendSet::ALL,
      signature: exit_ty,
    },
    external("__os_spawn", spawn_ty),
    external("__os_problem", problem_ty),
    external("__os_stream", stream_ty),
    external("__os_ended", crate::net::handle_ty),
    external("__os_stop", crate::net::close_ty),
    external("__os_end", crate::net::close_ty),
    external("__os_stdin", arg_count_ty),
    external("__os_is_tty", is_tty_ty),
    external("__os_write", os_write_ty),
    external("__net_read", crate::net::read_ty),
    external("__net_write", crate::net::write_ty),
    external("__net_close_write", crate::net::handle_ty),
  ],
};

fn string_to_boolean() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::Boolean(None))),
  }
}

fn spawn_ty() -> Ty {
  let (text, bytes, number) = (Ty::String(None), Ty::Bytes(None), Ty::Number(None));
  Ty::Function {
    params: vec![
      text.clone(),
      bytes.clone(),
      number.clone(),
      bytes,
      number.clone(),
      text,
      number.clone(),
      number.clone(),
      number.clone(),
    ],
    ret: Some(Box::new(number)),
  }
}

fn problem_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::String(None))),
  }
}

fn stream_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Number(None), Ty::Number(None)],
    ret: Some(Box::new(Ty::Number(None))),
  }
}

fn arg_count_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::Number(None))),
  }
}

fn arg_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Number(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}

fn os_write_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic, Ty::Number(None), Ty::Boolean(None)],
    ret: None,
  }
}

fn is_tty_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::Boolean(None))),
  }
}

fn exit_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Number(None)],
    ret: Some(Box::new(Ty::Never)),
  }
}

fn string_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}
