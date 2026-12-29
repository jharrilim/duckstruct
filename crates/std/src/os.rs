//! Standard library `os` module (`use os::{ env, args, exit, run, spawn, stdin, eprint }`):
//! the program and the system it runs on: its environment variables, its arguments, its exit
//! status, its stdin, stdout and stderr, signals, and running other programs (see docs/design/process.md), which gives a
//! `ProcessError` (which programs using the module get in their prelude) when one can't be.
//!
//! - `__env_has(name)`: whether the variable is set (to anything, `""` included).
//! - `__env_get(name)`: its value, or `""` when it isn't set.
//! - `__os_arg_count()`, and `__os_arg(i)`: the arguments, from 0, without the program's name.
//! - `__os_cwd()`: the folder the program is in, or `""` if it has been removed.
//! - `__os_chdir(path)`: moves the program to `path`; 0, or `errno` if it can't. With `file`'s
//!   `__file_error`, which brings `FileError` (`file`'s part of the prelude) with it.
//! - `__os_exit(status)`: ends the program. `exit` has checked that it's a status.
//! - `__os_spawn(program, args, count, env, count, cwd, in, out, err, cpu, memory)`: starts a program, and
//!   gives a handle, or 0, and then `__os_problem()` says why. `args` and `env` hold each
//!   argument or `name=value` followed by a NUL, and how many there should be: one that has a
//!   NUL of its own makes more. The last three say what its streams are: 0 for a pipe, 1 for
//!   the program's own, and 2 for nothing. Then its limits on CPU seconds and bytes of
//!   memory, or -1 for none.
//! - `__os_stream(handle, i)`: the handle of its stdin, stdout or stderr, if it's a pipe, which
//!   `net`'s leaves then read and write.
//! - `__os_ended(handle)`: a task that gives how it ended: `n`, its status, or `text`, the
//!   signal that ended it.
//! - `__os_stop(handle)`: asks it to end (SIGTERM). 1, or 0 if it already has.
//! - `__os_end(handle)`: kills it if it's still running, and closes it.
//!
//! These are in `process.c`, with `net.c`.
//!
//! - `__os_signal_set(code, mode)`: what to do with a signal (`Signal`'s codes, from 1): 0 as
//!   the program was started, 2 ignore it, 3 catch it for a handler. 0 for `Kill` or `Stop`
//!   with 2 or 3, which can't be.
//! - `__os_signal_next(code)`: a task that ends with `n`, the code, when its signal comes, or
//!   0 when the handler is no longer wanted or nothing else is left to wait for.
//! - `__os_signal_done(code)`: its handler has run, so the next one is caught.
//! - `__os_until_signal(-mask, task)`: `time`'s `__time_within`, with a bit for each code in
//!   place of the time. A task that ends when `task` does (`ok`), or with `n`, the code of the
//!   signal that came first, and `task` cancelled.
//! - `__os_exit_by(code)`: ends the program by the signal.
//! - `__os_signal_child(handle, code)`: sends a program the signal. 1, or 0 if it's ended.
//!
//! These are in `signals.c` (docs/design/signals.md).
//!
//! - `__os_stdin()`: the handle of the program's own stdin, which `net`'s leaves then read. The
//!   same each time, so what one read has taken in and not given is there for the next. In
//!   `net.c`, as it's read as a child's stdout is.
//! - `__os_is_tty(fd)`: whether stdin (0), stdout (1) or stderr (2) is a terminal (`isatty`).
//! - `__os_write_bytes(fd, data)`: writes bytes to stdout or stderr as they are: 0, or `errno`.
//! - `__os_write(x, fd, line)`: writes `x` to stdout (1) or stderr (2) as `print` does, and
//!   then a newline if `line`. It takes what `print` takes, and is lowered as it is.
//!
//! Native only (docs/design/targets.md). Nothing here is worked out when compiling: the
//! environment and the arguments are those the program runs with. The module refuses an empty
//! name, and one with `=`, which no variable can have, before asking either leaf.

use tycheck::typed_hir::Ty;

use crate::net::external;
use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/os.ds");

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
    external("__os_write_bytes", os_write_bytes_ty),
    external("__os_cwd", problem_ty),
    external("__os_chdir", chdir_ty),
    external("__os_info", arg_ty),
    external("__os_can_run", chdir_ty),
    external("__os_pid", arg_count_ty),
    external("__os_signal_set", two_numbers_ty),
    external("__os_signal_next", crate::net::handle_ty),
    external("__os_signal_done", crate::net::close_ty),
    external("__os_signal_child", two_numbers_ty),
    external("__os_exit_by", crate::net::close_ty),
    external("__os_until_signal", until_signal_ty),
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
  let (text, bytes, number) = (Ty::String(None), Ty::Bytes(None), Ty::number());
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
      number.clone(),
      number.clone(),
    ],
    ret: Some(Box::new(number)),
  }
}

/// `__os_chdir(path)`: 0, or `errno`.
fn chdir_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::number())),
  }
}

/// `__os_signal_set(code, mode)`, `__os_signal_child(handle, code)`: give a number.
fn two_numbers_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number(), Ty::number()],
    ret: Some(Box::new(Ty::number())),
  }
}

/// `__os_until_signal(-mask, task)`: `time`'s `__time_within`, with the signals to wait for
/// in place of a time.
fn until_signal_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number(), Ty::Generic],
    ret: Some(Box::new(crate::net::outcome())),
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
    params: vec![Ty::number(), Ty::number()],
    ret: Some(Box::new(Ty::number())),
  }
}

fn arg_count_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::number())),
  }
}

fn arg_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(Ty::String(None))),
  }
}

fn os_write_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic, Ty::number(), Ty::Boolean(None)],
    ret: None,
  }
}

fn os_write_bytes_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number(), Ty::Bytes(None)],
    ret: Some(Box::new(Ty::number())),
  }
}

fn is_tty_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(Ty::Boolean(None))),
  }
}

fn exit_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(Ty::Never)),
  }
}

fn string_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}
