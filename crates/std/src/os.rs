//! Standard library `os` module (`use os::{ env, args, exit, run }`): the program and the
//! system it runs on: its environment variables, its arguments, its exit status, and running
//! other programs (see docs/design/process.md), which gives a `ProcessError` (which programs
//! using the module get in their prelude) when one can't be.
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
//! - `__os_end(handle)`: kills it if it's still running, and closes it.
//!
//! These are in `process.c`, with `net.c`.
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

// A program that's been started: its handle, and those of its pipes.
struct Child { handle: number, stdin: number, stdout: number, stderr: number }

trait Running { f close(self); }
impl Running for Child { f close(self): boolean = __os_end(self.handle) > 0 }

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
  with let child = __start(program, args, cwd, env)? {
    // All at once: a child waiting for us to read one stream never ends the other. These are
    // the leaves themselves, which give tasks even in a `sync` call, where a function that
    // waits would run to its end first.
    let sent = __net_write(child.stdin, input)
    let closed = __net_close_write(child.stdin)
    let out = __net_read(child.stdout, 3, 0)
    let err = __net_read(child.stderr, 3, 0)
    let ended = __os_ended(child.handle)
    // One that ends without reading all its input (`head`) has still done its work, so how
    // `sent` went doesn't matter.
    let _ = await [sent, closed]
    let stdout = out.await
    let stderr = err.await
    let end = ended.await
    if !stdout.ok || !stderr.ok {
      Result::Err { error: __process_error(stdout.text + stderr.text, program, cwd) }?
    } else { Output { exit: __exit(end.n, end.text), stdout: stdout.data, stderr: stderr.data } }
  }

f __exit(status: number, signal: string): Exit =
  if signal != "" { Exit::Signal { name: signal } }
  else if status == 0 { Exit::Success }
  else { Exit::Code { code: status } }

f __start(program: string, args: [string], cwd: string, env: Map<string, string>): Result<Child, ProcessError> = {
  let nul = [0].to_bytes().to_text_lossy()
  let given = for a in args |""| |acc| acc + a + nul
  let set = for { key, value } in env |""| |acc| acc + key + "=" + value + nul
  let named = !env.keys().any(f(name) = name == "" || name.contains("="))
  let handle = if named {
    __os_spawn(program, given.to_bytes(), args.length(), set.to_bytes(), env.length(), cwd, 0, 0, 0)
  } else { 0 }
  if handle > 0 {
    Result::Ok { value: Child {
      handle,
      stdin: __os_stream(handle, 0),
      stdout: __os_stream(handle, 1),
      stderr: __os_stream(handle, 2),
    } }
  } else {
    let code = if named { __os_problem() } else { "EINVAL" }
    Result::Err { error: __process_error(code, program, cwd) }
  }
}

// Every `ProcessError` is made here, so that natively they all have one layout.
f __process_error(code: string, program: string, cwd: string): ProcessError =
  if code == "ENOENT" { ProcessError::NotFound { program } }
  else if code == "EACCES" || code == "EPERM" { ProcessError::Denied { program } }
  else if code == "FOLDER" { ProcessError::NoFolder { path: cwd } }
  else { ProcessError::Failed { program, code } }
"#;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "os",
  backends: BackendSet::LLVM,
  source: SOURCE,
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
    external("__os_end", crate::net::close_ty),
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
