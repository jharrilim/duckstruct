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
use file::{ __file_error }
use path::{ join, normalize }

// The environment variable `name`'s value, or `None` when it isn't set. A name that's
// empty or holds `=` is never set.
pub f env(name: string): Option<string> =
  if name.length() == 0 || name.contains("=") { Option::None }
  else if __env_has(name) { Option::Some { value: __env_get(name) } }
  else { Option::None }

// The arguments the program was started with, without its own name. What isn't UTF-8 in one
// is replaced, as a string has to be.
pub f args(): [string] = for i in 0..__os_arg_count() { __os_arg(i).to_bytes().to_text_lossy() }

// The folder the program is in, as an absolute path: where relative paths start from. A
// `FileError::NotFound` if it has been removed since the program moved there.
pub f cwd(): Result<string, FileError> = {
  let dir = __os_cwd()
  if dir.length() == 0 { Result::Err { error: FileError::NotFound { path: "." } } }
  else { Result::Ok { value: dir } }
}

// Moves the program to the folder `path`, which may be relative to where it is now. From
// then on, relative paths in `file`, and programs `run` or `spawn`ed without a `cwd`, start
// there. Gives back the folder, as `cwd()` would.
pub f chdir(path: string): Result<string, FileError> = {
  let code = if path.length() == 0 { 2 } else { __os_chdir(path) }
  if code != 0 { Result::Err { error: __file_error(__errno_name(code), path) } }
  else { cwd() }
}

// `p` as an absolute path, normalized: after the current folder when it's relative. A
// `FileError::NotFound` if that folder has been removed.
pub f absolute(p: string): Result<string, FileError> =
  if p.starts_with("/") { normalize(p) } else { normalize(join(cwd()?, p)) }

// `text`, or `None` when it's "".
f __given(text: string): Option<string> =
  if text.length() == 0 { Option::None } else { Option::Some { value: text } }

// The user's home folder: `$HOME`, or else the one the system's user records give.
pub f home(): Option<string> = {
  let set = __env_get("HOME")
  if set.length() > 0 { Option::Some { value: set } } else { __given(__os_info(0)) }
}

// `rest` in the home folder.
f __at_home(rest: string): Option<string> = match home() {
  Option::Some { value } => Option::Some { value: join(value, rest) },
  Option::None => Option::None,
}

// The XDG variable `name` when it's an absolute path, as the XDG spec says, or else `rest` in
// the home folder.
f __xdg(name: string, rest: string): Option<string> = {
  let set = __env_get(name)
  if set.starts_with("/") { Option::Some { value: set } } else { __at_home(rest) }
}

// Where apps keep this user's settings: `$XDG_CONFIG_HOME` or `~/.config` on Linux, and
// `~/Library/Application Support` on macOS. A program adds a folder of its own name to it.
pub f config_dir(): Option<string> =
  if platform() == "macos" { __at_home("Library/Application Support") } else { __xdg("XDG_CONFIG_HOME", ".config") }

// Where apps keep what they can make again: `$XDG_CACHE_HOME` or `~/.cache`, and
// `~/Library/Caches` on macOS.
pub f cache_dir(): Option<string> =
  if platform() == "macos" { __at_home("Library/Caches") } else { __xdg("XDG_CACHE_HOME", ".cache") }

// Where apps keep this user's data: `$XDG_DATA_HOME` or `~/.local/share`, and
// `~/Library/Application Support` on macOS.
pub f data_dir(): Option<string> =
  if platform() == "macos" { __at_home("Library/Application Support") } else { __xdg("XDG_DATA_HOME", ".local/share") }

// Where temporary files go: `$TMPDIR`, or `/tmp`.
pub f temp_dir(): string = {
  let set = __env_get("TMPDIR")
  if set.length() > 0 { normalize(set) } else { "/tmp" }
}

// The name of the user the program runs as.
pub f username(): Option<string> = __given(__os_info(1))

// The program's process ID.
pub f pid(): number = __os_pid()

// The machine's name.
pub f hostname(): string = __os_info(2)

// The system the program was built for: "linux" or "macos".
pub f platform(): string = __os_info(3)

// The processor the program was built for: "x86_64" or "aarch64".
pub f arch(): string = __os_info(4)

// The program `run` would start for `program`: the first file of that name in a folder on
// `$PATH` that may be executed, or `program` itself when it has a `/` in it and may be.
pub f which(program: string): Option<string> =
  if program.length() == 0 { Option::None }
  else if program.contains("/") { if __os_can_run(program) == 1 { Option::Some { value: program } } else { Option::None } }
  else {
    // Without `$PATH`, where `execvp` looks.
    let dirs = if __env_has("PATH") { __env_get("PATH") } else { "/usr/bin:/bin" }
    for dir in dirs.split(":") |Option::None| |found| {
      // An empty one is the current folder.
      let candidate = if dir.length() == 0 { "./" + program } else { join(dir, program) }
      if __os_can_run(candidate) == 1 { break Option::Some { value: candidate } } else { found }
    }
  }

// `s` as one word for `sh`, whatever it holds: as it is when it's only letters, digits and
// `@%+=:,./-_`, and otherwise in `'...'`, each `'` in it written `'"'"'`.
pub f shell_quote(s: string): string =
  if s.length() == 0 { "''" }
  else if __plain(s) { s }
  else { "'" + s.replace("'", "'\"'\"'") + "'" }

f __plain(s: string): boolean =
  for c in s.chars() |true| |plain| if __plain_char(c) { plain } else { break false }

f __plain_char(c: string): boolean =
  (c >= "a" && c <= "z") || (c >= "A" && c <= "Z") || (c >= "0" && c <= "9") || "@%+=:,./-_".contains(c)

// The system's name for the `errno` values that `chdir` gives (the same on Linux and macOS),
// as `file` names them.
f __errno_name(code: number): string =
  if code == 2 { "ENOENT" } else if code == 13 { "EACCES" } else if code == 1 { "EPERM" }
  else if code == 20 { "ENOTDIR" } else { "errno " + code }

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
  f signal(self, signal: Signal);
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
  // Sends it `signal`. Whether it was still running.
  f signal(self, signal: Signal): boolean = __os_signal_child(self.handle, __signal_code(signal)) > 0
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

// How much a program `run` or `spawn` starts can use; 0 is no limit. `cpu` is seconds of CPU
// time (a part of one is a whole one): past it, the program is sent SIGXCPU, which ends it
// unless it's caught, and SIGKILL a second later. `memory` is bytes it can map, its code and
// libraries included: past it, allocating fails, as the program then handles that. macOS
// doesn't hold programs to `memory`.
pub struct Limit { cpu: number = 0, memory: number = 0 }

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
  limit: Limit = Limit {},
): Result<Child, ProcessError> = __start(program, args, cwd, env, __stdio(stdin), __stdio(stdout), __stdio(stderr), limit)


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
  limit: Limit = Limit {},
): Task<Result<Output, ProcessError>> =
  with let child = __start(program, args, cwd, env, 0, 0, 0, limit)? {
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

// A signal: what the system sends a program to ask something of it (docs/design/signals.md).
pub enum Signal {
  // SIGHUP: its terminal has gone, or, by custom, read your settings again.
  Hup,
  // SIGINT: Ctrl-C.
  Int,
  // SIGQUIT: Ctrl-\.
  Quit,
  // SIGKILL: ends it at once. It can't be caught or ignored.
  Kill,
  // SIGUSR1 and SIGUSR2: whatever the program says they mean.
  Usr1,
  Usr2,
  // SIGTERM: asks it to end, as `Child`'s `stop` does.
  Term,
  // SIGSTOP: pauses it. It can't be caught or ignored.
  Stop,
  // SIGCONT: carries on after a pause.
  Cont,
  // SIGWINCH: its terminal's size has changed.
  Winch,
}

// Runs `handler(signal)` each time `signal` comes, as a task of its own, between the program's
// awaits. Waiting for a signal doesn't keep the program running. The same signal coming again
// while its handler hasn't finished does what it would without one (Ctrl-C twice ends it).
pub f on_signal(signal: Signal, handler: f(Signal)) = {
  let code = __signal_code(signal)
  if __os_signal_set(code, 3) == 0 { __stop(__signal_name(signal) + " can't be caught") }
  let _ = __watch(code, signal, handler)
}

f __watch(code: number, signal: Signal, handler: f(Signal)) = while true |0| |n| {
  let got = await __os_signal_next(code)
  if got.n > 0 {
    // Run to its end in place, async or not: `await` would make a task for each signal.
    sync handler(signal)
    __os_signal_done(code)
  } else { break n }
}

// Makes `signal` do nothing: its handler, if it had one, no longer runs.
pub f ignore_signal(signal: Signal) =
  if __os_signal_set(__signal_code(signal), 2) == 0 { __stop(__signal_name(signal) + " can't be ignored") }

// Makes `signal` do what it did when the program started: its handler, if it had one, no
// longer runs.
pub f reset_signal(signal: Signal) = {
  let _ = __os_signal_set(__signal_code(signal), 0)
}

// Waits for `task`, but only until one of `signals` comes: it's cancelled then, and those it
// started with it (docs/design/cancelling.md), and the result is the signal. While it waits,
// those signals come here, not to a handler.
pub f until_signal<T>(signals: [Signal], task: Task<T>): Task<Result<T, Signal>> = {
  let mask = for c in 1..11 |0| |mask| {
    let s = __signal_of(c)
    if signals.contains(s) {
      if c == 4 || c == 8 { __stop(__signal_name(s) + " can't be caught") }
      mask + __bit(c)
    } else { mask }
  }
  if mask == 0 { Result::Ok { value: task.await } }
  else {
    __os_signal_done(0)
    let outcome = await __os_until_signal(0 - mask, task)
    if outcome.ok { Result::Ok { value: task.await } } else { Result::Err { error: __signal_of(outcome.n) } }
  }
}

// Ends the program as `signal` would have, if it had nothing to say about it, so that what
// started it sees that: after Ctrl-C has been caught and the work tidied up, `exit_by(Signal::Int)`.
// Only for signals that end a program: Hup, Int, Quit, Kill, Usr1, Usr2 and Term.
pub f exit_by(signal: Signal) = {
  let code = __signal_code(signal)
  if code == 8 || code > 9 { __stop(__signal_name(signal) + " doesn't end a program") }
  let _ = __os_exit_by(code)
  __os_exit(1)
}

f __bit(c: number): number = if c <= 0 { 1 } else { 2 * __bit(c - 1) }

f __signal_code(s: Signal): number = match s {
  Signal::Hup => 1, Signal::Int => 2, Signal::Quit => 3, Signal::Kill => 4, Signal::Usr1 => 5,
  Signal::Usr2 => 6, Signal::Term => 7, Signal::Stop => 8, Signal::Cont => 9, Signal::Winch => 10,
}

f __signal_of(c: number): Signal =
  if c == 1 { Signal::Hup } else if c == 2 { Signal::Int } else if c == 3 { Signal::Quit }
  else if c == 4 { Signal::Kill } else if c == 5 { Signal::Usr1 } else if c == 6 { Signal::Usr2 }
  else if c == 7 { Signal::Term } else if c == 8 { Signal::Stop } else if c == 9 { Signal::Cont }
  else { Signal::Winch }

f __signal_name(s: Signal): string = match s {
  Signal::Hup => "SIGHUP", Signal::Int => "SIGINT", Signal::Quit => "SIGQUIT", Signal::Kill => "SIGKILL",
  Signal::Usr1 => "SIGUSR1", Signal::Usr2 => "SIGUSR2", Signal::Term => "SIGTERM", Signal::Stop => "SIGSTOP",
  Signal::Cont => "SIGCONT", Signal::Winch => "SIGWINCH",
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
  limit: Limit,
): Result<Child, ProcessError> = {
  let nul = [0].to_bytes().to_text_lossy()
  let given = for a in args |""| |acc| acc + a + nul
  let set = for { key, value } in env |""| |acc| acc + key + "=" + value + nul
  let named = !env.keys().any(f(name) = name == "" || name.contains("="))
    && limit.cpu >= 0 && limit.memory >= 0
  let cpu = if limit.cpu > 0 { limit.cpu } else { 0 - 1 }
  let memory = if limit.memory > 0 { limit.memory } else { 0 - 1 }
  let handle = if named {
    __os_spawn(program, given.to_bytes(), args.length(), set.to_bytes(), env.length(), cwd, stdin, stdout, stderr, cpu, memory)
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

fn is_tty_ty() -> Ty {
  Ty::Function {
    params: vec![],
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
