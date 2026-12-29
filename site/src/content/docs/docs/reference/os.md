---
title: os
description: A program's arguments, exit status, environment variables, folder, stdin, stdout and stderr, running other programs, and signals.
tableOfContents:
  maxHeadingLevel: 4
---

What a command-line program needs: its arguments, its exit status, its environment variables,
the folder it's in, where the user's files go, what it's given on stdin, writing to stderr and
part of a line, running other programs, signals, and which system it's on.

```duckstruct nocheck
use os::{ args, exit, env, cwd, chdir, stdin, is_tty, eprint, stdout, stderr, run, spawn, Exit, Output, Stdio }
use os::{ on_signal, ignore_signal, reset_signal, until_signal, exit_by, Signal }
use os::{ absolute, home, config_dir, cache_dir, data_dir, temp_dir, which, shell_quote, Limit }
use os::{ username, hostname, pid, platform, arch }
```

**Backends:** native only. See [Targets](../../cli/#targets). `os` is a builtin module:
`use os::...` means this one, not an `os.ds` of your own.

A program that uses `os` has [`ProcessError`](#processerror) and
[`FileError`](../file/#fileerror) in its prelude, without importing them, as one that uses
`file` does. [`run`](#run) and the methods that read and write are async: `await` them (see
[Async](../../async/)).

```duckstruct
use os::{ args, env, eprint, platform }

let name = match args().get(0) {
  Option::Some(value) => value,
  Option::None => "duck",
}
let port = match env("PORT") {
  Option::Some(value) => value,
  Option::None => "8080",
}
eprint("on " + platform())                   // e.g. on linux, on stderr
print("hello, " + name + ", port " + port)   // hello, duck, port 8080, without arguments or PORT
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`absolute`](#absolute) | Returns `p` as an absolute path, normalized. |
| [`arch`](#arch) | Returns the processor the program was built for: `"x86_64"` or `"aarch64"`. |
| [`args`](#args) | Returns the arguments the program was started with, without the program's own name. |
| [`cache_dir`](#cache_dir) | Returns where apps keep this user's caches: what can be made again. |
| [`chdir`](#chdir) | Moves the program to the folder `path`, and returns that folder, as [`cwd`](#cwd) would. |
| [`config_dir`](#config_dir) | Returns where apps keep this user's settings. |
| [`cwd`](#cwd) | Returns the folder the program is in, as an absolute path. |
| [`data_dir`](#data_dir) | Returns where apps keep this user's data: everything that isn't settings or caches. |
| [`env`](#env) | Returns an environment variable's value, or `None` when it isn't set. |
| [`eprint`](#eprint) | Writes `x` and a newline to stderr, as `print` does to stdout. |
| [`exit`](#exit) | Ends the program at once, with `status`. |
| [`exit_by`](#exit_by) | Ends the program as `signal` would have ended it. |
| [`home`](#home) | Returns the user's home folder. |
| [`hostname`](#hostname) | Returns the machine's name. |
| [`ignore_signal`](#ignore_signal) | Makes `signal` do nothing when it comes. |
| [`is_tty`](#is_tty) | Returns whether stdin is a terminal. |
| [`on_signal`](#on_signal) | Runs `handler` each time `signal` comes. |
| [`pid`](#pid) | Returns the program's process ID. |
| [`platform`](#platform) | Returns the system the program was built for: `"linux"` or `"macos"`. |
| [`reset_signal`](#reset_signal) | Makes `signal` do what it did when the program was started. |
| [`run`](#run) | Runs another program to its end, and returns how it ended and what it wrote. |
| [`shell_quote`](#shell_quote) | Returns `s` written as one word for `sh`. |
| [`spawn`](#spawn) | Starts another program, and returns a [`Child`](#child) at once, to use while it runs. |
| [`stderr`](#stderr) | Returns a [`Writer`](#writer) to the program's stderr. |
| [`stdin`](#stdin) | Returns the program's stdin, to read what it's given. |
| [`stdout`](#stdout) | Returns a [`Writer`](#writer) to the program's stdout, where `print` writes. |
| [`temp_dir`](#temp_dir) | Returns where temporary files go. |
| [`until_signal`](#until_signal) | Waits for `task`, but only until one of `signals` comes. |
| [`username`](#username) | Returns the name of the user the program runs as, or `None` if the system has none for it. |
| [`which`](#which) | Returns the file [`run`](#run) would start for `program`, or `None`. |

### Types

| Name | Description |
| --- | --- |
| [`Child`](#child) | A program started with [`spawn`](#spawn), to read from, write to, wait for and stop while it runs. |
| [`Exit`](#exit-type) | How a program ended. |
| [`Limit`](#limit) | How much CPU time and memory a program started by [`run`](#run) or [`spawn`](#spawn) can use. |
| [`Output`](#output) | What a program that's been [`run`](#run) left: how it ended, and what it wrote. |
| [`ProcessError`](#processerror) | Why a program couldn't be run or used. |
| [`Reader`](#reader) | A spawned program's stderr, to read from. |
| [`Signal`](#signal) | What the system sends a program to ask something of it. |
| [`Stdin`](#stdin-type) | The program's stdin, to read from. |
| [`Stdio`](#stdio) | What a spawned program's stdin, stdout or stderr is. |
| [`Writer`](#writer) | The program's stdout or stderr, to write a line or part of one to. |

## Functions

### `absolute`

```duckstruct nocheck
f absolute(p: string): Result<string, FileError>
```

Returns `p` as an absolute path, normalized.

A relative `p` is taken from the folder the program is in ([`cwd`](#cwd)), and either way it's
[normalized](../path/#normalize). It works on the text, as [`path`](../path/) does: it doesn't
follow links, or ask whether the path is there.

**Errors:** `FileError::NotFound` if the folder the program is in has been removed, as with
[`cwd`](#cwd).

```duckstruct
use os::{ absolute, chdir }

chdir("/usr")?
print(absolute("lib/../bin")?)     // /usr/bin
print(absolute("/etc/./hosts")?)   // /etc/hosts
```

### `arch`

```duckstruct nocheck
f arch(): string
```

Returns the processor the program was built for: `"x86_64"` or `"aarch64"`.

```duckstruct
use os::{ arch }

print(arch())   // e.g. x86_64
```

### `args`

```duckstruct nocheck
f args(): [string]
```

Returns the arguments the program was started with, without the program's own name. It's
empty when there are none.

An argument is as it was passed, spaces and all. Bytes in one that aren't UTF-8 are replaced
with `�`, as a `string` is always UTF-8.

```duckstruct
use os::{ args }

let name = match args().get(0) {
  Option::Some(value) => value,
  Option::None => "duck",
}
print("hello, " + name)   // hello, duck, without arguments
```

Run a program with `ds run`, and its arguments go after `--`:

```bash
ds run hello.ds -- Daisy
```

To read flags such as `-v` or `--out file.txt`, give `args()` to [`flags`](../flags/).

### `cache_dir`

```duckstruct nocheck
f cache_dir(): Option<string>
```

Returns where apps keep this user's caches: what can be made again.

`$XDG_CACHE_HOME`, or `~/.cache`, on Linux, and `~/Library/Caches` on macOS. It's `None` only
when there's no [home](#home). See [Where apps keep files](#where-apps-keep-files).

### `chdir`

```duckstruct nocheck
f chdir(path: string): Result<string, FileError>
```

Moves the program to the folder `path`, and returns that folder, as [`cwd`](#cwd) would.

`path` can be relative to the folder the program is in now. What moving changes is in
[The program's folder](#the-programs-folder).

**Errors:** a [`FileError`](../file/#fileerror) when it can't move:

- `NotFound` for a path that isn't there, `""` included;
- `NotFolder` for one that isn't a folder;
- `Denied` for one the program can't enter.

```duckstruct
use os::{ cwd, chdir }

let start = cwd()?
print(chdir("/")?)   // /
print(cwd()?)        // /
chdir(start)?
```

### `config_dir`

```duckstruct nocheck
f config_dir(): Option<string>
```

Returns where apps keep this user's settings.

`$XDG_CONFIG_HOME`, or `~/.config`, on Linux, and `~/Library/Application Support` on macOS.
It's `None` only when there's no [home](#home). Add a folder of your program's own to it,
and make it when you first write to it: see [Where apps keep files](#where-apps-keep-files).

```duckstruct
use os::{ config_dir }
use file::{ make_folder, write }
use path

match config_dir() {
  Option::Some(value) => {
    let mine = path::join(value, "pond")
    make_folder(mine).await?
    write(path::join(mine, "settings.toml"), "quack = true\n").await?
  },
  Option::None => print("no home to keep settings in"),
}
```

### `cwd`

```duckstruct nocheck
f cwd(): Result<string, FileError>
```

Returns the folder the program is in, as an absolute path.

It's the one the program was started in, until it moves with [`chdir`](#chdir). Relative paths
start from it: see [The program's folder](#the-programs-folder).

`env("PWD")` isn't the same: it's what the shell that started the program said, it's not
always set, and `chdir` doesn't change it.

**Errors:** `FileError::NotFound` if the folder has been removed since the program moved
there.

### `data_dir`

```duckstruct nocheck
f data_dir(): Option<string>
```

Returns where apps keep this user's data: everything that isn't settings or caches.

`$XDG_DATA_HOME`, or `~/.local/share`, on Linux, and `~/Library/Application Support` on
macOS. It's `None` only when there's no [home](#home). See
[Where apps keep files](#where-apps-keep-files).

### `env`

```duckstruct nocheck
f env(name: string): Option<string>
```

Returns an environment variable's value, or `None` when it isn't set.

A variable set to `""` is `Option::Some` with an empty value, not `Option::None`. A name
that's empty or holds `=` is never set.

The environment is the one the program runs in, so `env` is never worked out when the
program is compiled.

A server takes the port to listen on from `PORT`, as hosts like Heroku set it, and uses
its own when it isn't set:

```duckstruct
use os::{ env }

let port = match env("PORT") {
  Option::Some(value) => value,
  Option::None => "8080",
}
print("would listen on 0.0.0.0:" + port)   // would listen on 0.0.0.0:8080, without PORT
```

### `eprint`

```duckstruct nocheck
f eprint(x)
```

Writes `x` and a newline to stderr, as `print` does to stdout.

Stderr is for what isn't the program's output: messages, progress and warnings. A tool whose
stdout is piped somewhere, or has to be exactly one JSON document, can still tell its user
what's going on. `eprint(x)` is `stderr().print(x)`, and takes what `print` does: see
[How text is written](#how-text-is-written).

```duckstruct
use os::{ eprint }

eprint("reading the config")   // on stderr
```

### `exit`

```duckstruct nocheck
f exit(status: number)
```

Ends the program at once, with `status`.

A program ends with status 0, or 1 if it fails; `exit` ends it with another. A status is a
whole number from 0 to 255.

`exit` never comes back, and nor does a function that ends with it. So below, `usage()` fits
where a `string` is needed, and `name` is a `string`:

```duckstruct
use os::{ args, exit }

f usage() = {
  print("usage: greet <name>")
  exit(2)
}

let name = match args().get(0) {
  Option::Some(value) => value,
  Option::None => usage(),
}
print("hello, " + name)
```

What's been printed is kept, even a last line that isn't finished, and open databases are
closed. But a [`with let`](../../syntax/#closing-what-you-open-with-let) around the `exit`
doesn't call `close()`, and tasks that are still running stop where they are.

**Stops the program** with an error, and status 1, when `status` isn't a whole number from 0 to
255. The system keeps only a status's low 8 bits, so 256 would look like success.

### `exit_by`

```duckstruct nocheck
f exit_by(signal: Signal)
```

Ends the program as `signal` would have ended it.

It's for after a signal has been caught and the work tidied up, as with
[`until_signal`](#until_signal): what's been printed is written out first, and the shell or
service manager that started the program sees that it was stopped, not that it failed. Only
the signals that end a program can be given: `Hup`, `Int`, `Quit`, `Kill`, `Usr1`, `Usr2` and
`Term`.

**Stops the program** with an error when `signal` is one that doesn't end a program: `Stop`,
`Cont` or `Winch` (`SIGCONT doesn't end a program`).

See the [`until_signal`](#until_signal) example, and the guide
[Finishing work on a signal](../../../guide/graceful-shutdown/).

### `home`

```duckstruct nocheck
f home(): Option<string>
```

Returns the user's home folder.

It's `$HOME`, or, when that isn't set, the one the system has for the user the program runs
as. It's `None` only when neither has one.

### `hostname`

```duckstruct nocheck
f hostname(): string
```

Returns the machine's name.

### `ignore_signal`

```duckstruct nocheck
f ignore_signal(signal: Signal)
```

Makes `signal` do nothing when it comes.

Its handler from [`on_signal`](#on_signal), if it had one, no longer runs. Programs your program
starts don't ignore it as well: see [Signals and other programs](#signals-and-other-programs).

**Stops the program** for `Signal::Kill` and `Signal::Stop`, which can't be ignored.

### `is_tty`

```duckstruct nocheck
f is_tty(): boolean
```

Returns whether stdin is a terminal.

It's `true` when stdin is a terminal, where someone is typing, and `false` when it's a pipe, a
file or nothing. For stdout and stderr, see [`Writer.is_tty`](#writeris_tty). To read keys as they're pressed, see [`term`](../term/). A tool can then choose how to behave:

```duckstruct
use os::{ stdin, is_tty }

if is_tty() {
  print("type a question, and Ctrl-D to end")
} else {
  let piped = stdin().read_to_end().await?.to_text_lossy()
  print("answering " + piped.length() + " characters")   // answering 0 characters
}
```

### `on_signal`

```duckstruct nocheck
f on_signal(signal: Signal, handler: f(Signal))
```

Runs `handler` each time `signal` comes.

It runs as a task of its own, between the program's `await`s, and can be async. A second
`on_signal` for a signal replaces the first. A handler doesn't keep the program running, and
the same signal coming again while its handler hasn't finished isn't caught: see
[How signals are handled](#how-signals-are-handled).

**Stops the program** for `Signal::Kill` and `Signal::Stop`, which can't be caught.

```duckstruct
use os::{ on_signal, Signal }

on_signal(Signal::Hup, f(s: Signal) = print("reading the settings again"))
on_signal(Signal::Usr1, f(s: Signal) = print("still here"))
print("waiting")
```

### `pid`

```duckstruct nocheck
f pid(): number
```

Returns the program's process ID.

```duckstruct
use os::{ pid }

print(pid() > 0)   // true
```

### `platform`

```duckstruct nocheck
f platform(): string
```

Returns the system the program was built for: `"linux"` or `"macos"`.

```duckstruct
use os::{ platform }

if platform() == "macos" { print("on a Mac") } else { print("on Linux") }
```

### `reset_signal`

```duckstruct nocheck
f reset_signal(signal: Signal)
```

Makes `signal` do what it did when the program was started.

Its handler from [`on_signal`](#on_signal), if it had one, is gone. That's usually the system's
default, but the signal stays ignored if the program was started ignoring it, as `nohup` does
with `SIGHUP`.

### `run`

```duckstruct nocheck
f run(
  program: string,
  args: [string] = [],
  cwd: string = "",
  env: Map<string, string> = [:],
  input: bytes = b"",
  limit: Limit = Limit {},
): Task<Result<Output, ProcessError>>
```

Runs another program to its end, and returns how it ended and what it wrote.

Everything after `program` is optional, and best given by name:

| Parameter | Default | |
|---|---|---|
| `args` | `[]` | its arguments |
| `cwd` | `""` | the folder it runs in; `""` is your program's own |
| `env` | `[:]` | variables to set, on top of your program's environment |
| `input` | `b""` | what it reads from stdin, which then ends |
| `limit` | `Limit {}` | the CPU time and memory it can use: see [`Limit`](#limit) |

No shell is involved, and `program` is looked for on `PATH`: see
[Starting programs](#starting-programs).

It's async, so several can run at once. `run` waits until the program has ended and closed its
output: one that leaves another running in the background with the same output keeps `run`
waiting for that one too. Cancelled, as [`within`](../time/#within) cancels it when its time
is up, the program is killed; only that program, not others it started.

A status other than 0 isn't an `Err`, as what it means is up to each program: look at the
[`Output`](#output)'s `exit`. Nothing warns you if you never do, so check it when it matters.

**Errors:** a [`ProcessError`](#processerror): `NotFound` when there's no such program,
`Denied` when it can't be run, `NoFolder` when `cwd` isn't a folder, and `Failed` for anything
else.

```duckstruct
use os::{ run }

let out = run("git", ["log", "-1", "--format=%s"]).await?
if out.ok() { print(out.text().trim()) }

let sorted = run("sort", ["-r"], input="duck\ngoose\n".to_bytes(), env=["LC_ALL": "C"]).await?
print(sorted.text().trim().split("\n"))   // ["goose", "duck"]
```

```duckstruct
use os::{ run }
use time::{ within }

let [a, b] = await [run("sleep", ["0.1"]), run("sleep", ["0.1"])]   // 0.1 s, not 0.2 s

match within(100, run("sleep", ["60"])).await {
  Result::Ok(value) => print("done"),
  Result::Err(error) => print(error.message()),   // took longer than 100 ms
}
```

The guide [Running other programs](../../../guide/running-programs/) puts these together.

### `shell_quote`

```duckstruct nocheck
f shell_quote(s: string): string
```

Returns `s` written as one word for `sh`.

However `s` is written, `sh` reads it back as it is, so put text from outside in a command
with it. Plain words, of only letters, digits and `@%+=:,./-_`, are left as they are, and
anything else is put in `'...'`, each `'` in it written `'"'"'`. `""` is `''`.

```duckstruct
use os::{ run, shell_quote }

let name = "it's a \"duck\"; rm -rf /"
print(shell_quote("notes.txt"))   // notes.txt
print(shell_quote(name))          // 'it'"'"'s a "duck"; rm -rf /'
let out = run("sh", ["-c", "printf %s " + shell_quote(name)]).await?
print(out.text() == name)         // true
```

### `spawn`

```duckstruct nocheck
f spawn(
  program: string,
  args: [string] = [],
  cwd: string = "",
  env: Map<string, string> = [:],
  stdin: Stdio = Stdio::Null,
  stdout: Stdio = Stdio::Pipe,
  stderr: Stdio = Stdio::Inherit,
  limit: Limit = Limit {},
): Result<Child, ProcessError>
```

Starts another program, and returns a [`Child`](#child) at once, to use while it runs.

It takes `args`, `cwd`, `env` and `limit` as [`run`](#run) does, and what the program's streams
are, as a [`Stdio`](#stdio): by default there's nothing on its stdin, its stdout is a pipe to
read through the `Child`, and its stderr is your program's own.

A pipe holds only so much. A program that fills one waits until it's read, so if you don't mean
to read its stdout, pass `stdout=Stdio::Inherit` or `stdout=Stdio::Null`.

Start one in a [`with let`](../../syntax/#closing-what-you-open-with-let), which kills it when
the block ends, however it ends. Without that, or a [`close()`](#childclose), it goes on
running after your program has ended.

**Errors:** a [`ProcessError`](#processerror), as for [`run`](#run).

```duckstruct
use os::{ spawn }

with let child = spawn("sh", ["-c", "echo ready; sleep 60"])? {
  match child.read_line().await? {
    Option::Some(value) => print(value),   // ready
    Option::None => print("it ended"),
  }
}   // it's killed here
```

The guide [Running other programs](../../../guide/running-programs/#7-talking-to-one-while-it-runs)
shows writing to one and letting it finish.

### `stderr`

```duckstruct nocheck
f stderr(): Writer
```

Returns a [`Writer`](#writer) to the program's stderr.

`stderr().print(x)` is [`eprint(x)`](#eprint).

### `stdin`

```duckstruct nocheck
f stdin(): Stdin
```

Returns the program's stdin, to read what it's given.

That's what's typed in a terminal, what's piped in, or a file (`ds run . < notes.txt`). There's
only one stdin: each `stdin()` reads the same, so what one has read past is there for the next,
and it's never closed. A program started without a stdin reads it as empty. See
[`Stdin`](#stdin-type) for its methods.

To take everything that's piped in, as `printf 'quack' | my-tool` passes it:

```duckstruct
use os::{ stdin }

let text = stdin().read_to_end().await?.to_text_lossy()
print(text.length())   // 0, with nothing on stdin
```

### `stdout`

```duckstruct nocheck
f stdout(): Writer
```

Returns a [`Writer`](#writer) to the program's stdout, where `print` writes.

`stdout().print(x)` is `print(x)`. Use it to write part of a line, with
[`write`](#writerwrite).

### `temp_dir`

```duckstruct nocheck
f temp_dir(): string
```

Returns where temporary files go.

It's `$TMPDIR`, normalized, or `/tmp`. [`file::temp_file`](../file/#temp_file) makes one there
that's gone when you're done.

### `until_signal`

```duckstruct nocheck
f until_signal<T>(signals: [Signal], task: Task<T>): Task<Result<T, Signal>>
```

Waits for `task`, but only until one of `signals` comes.

When one comes first, `task` is cancelled, with the tasks it started, as
[`within`](../time/#what-cancelling-does) cancels one, and the result is `Err` with the signal.
While it waits, those signals come to it, not to a handler from [`on_signal`](#on_signal).

**Stops the program** when `signals` holds `Signal::Kill` or `Signal::Stop`, which can't be
caught.

```duckstruct
use os::{ until_signal, exit_by, Signal }
use time::{ sleep }

f serve() = {
  await sleep(10)   // the program's work, until it's asked to stop
  "served"
}

match until_signal([Signal::Int, Signal::Term], serve()).await {
  Result::Ok(value) => print(value),   // served
  Result::Err(error) => {
    print("tidying up")
    exit_by(error)
  },
}
```

The guide [Finishing work on a signal](../../../guide/graceful-shutdown/) builds on this.

### `username`

```duckstruct nocheck
f username(): Option<string>
```

Returns the name of the user the program runs as, or `None` if the system has none for it.

### `which`

```duckstruct nocheck
f which(program: string): Option<string>
```

Returns the file [`run`](#run) would start for `program`, or `None`.

That's the first file of that name in a folder on `PATH` that the program may run. A name with
a `/` isn't looked for: it's returned as it is when it may be run. Without `PATH`, it's
`/usr/bin:/bin`, and an empty part of it is the folder the program is in. `""` is `None`.

```duckstruct
use os::{ which }

match which("sh") {
  Option::Some(value) => print(value),   // /usr/bin/sh, or /bin/sh
  Option::None => print("no shell"),
}
```

## Types

### `Child`

```duckstruct nocheck
pub opaque struct Child
```

A program started with [`spawn`](#spawn), to read from, write to, wait for and stop while it
runs.

Its stdout is read with [`read`](#childread), [`read_line`](#childread_line) and
[`read_to_end`](#childread_to_end), and its stderr through [`stderr`](#childstderr), when
they're pipes. Its stdin is written with [`write`](#childwrite) and
[`write_text`](#childwrite_text) when it's a pipe.

**Errors:** a method that reads or writes a stream that isn't an open pipe returns
`ProcessError::Closed`. A program that has ended, or whose stdin has been closed, can't be
written to.

#### `Child.close`

```duckstruct nocheck
f close(self): boolean
```

Kills the program if it's still running, and returns `false` if it was closed already.

A [`with let`](../../syntax/#closing-what-you-open-with-let) calls it when its block ends.

#### `Child.close_write`

```duckstruct nocheck
f close_write(self): Task<Result<boolean, ProcessError>>
```

Ends the program's stdin.

Many programs wait for the end of their input before they finish, so call it when you've
written it all:

```duckstruct
use os::{ spawn, Stdio }

with let child = spawn("cat", stdin=Stdio::Pipe)? {
  child.write_text("quack\n").await?
  child.close_write().await?
  print(child.read_to_end().await?.to_text_lossy().trim())   // quack
}
```

#### `Child.read`

```duckstruct nocheck
f read(self): Task<Result<Option<bytes>, ProcessError>>
```

Reads some of the program's stdout, as it arrives, or returns `None` at the end. See
[Reading](#reading).

#### `Child.read_line`

```duckstruct nocheck
f read_line(self): Task<Result<Option<string>, ProcessError>>
```

Reads a line of the program's stdout, or returns `None` at the end. See [Reading](#reading).

**Errors:** `ProcessError::NotText` for a line that isn't UTF-8.

#### `Child.read_to_end`

```duckstruct nocheck
f read_to_end(self): Task<Result<bytes, ProcessError>>
```

Reads all the rest of the program's stdout.

#### `Child.signal`

```duckstruct nocheck
f signal(self, signal: Signal): boolean
```

Sends the program the [signal](#signal) `signal`, and returns `false` if it had already ended.

See [Signals and other programs](#signals-and-other-programs).

#### `Child.stderr`

```duckstruct nocheck
f stderr(self): Reader
```

Returns a [`Reader`](#reader) of the program's stderr.

It can be read only when the program was spawned with `stderr=Stdio::Pipe`.

#### `Child.stop`

```duckstruct nocheck
f stop(self): boolean
```

Asks the program to end, by sending it `SIGTERM`, and returns `false` if it already had.

It's `signal(Signal::Term)`. To let a program finish what it's doing, ask it to stop, and give
it some time:

```duckstruct
use os::{ spawn }
use time::{ within }

with let child = spawn("sleep", ["60"])? {
  child.stop()
  match within(2000, child.wait()).await {
    Result::Ok(value) => print("it stopped"),
    Result::Err(error) => print("it's killed instead"),
  }
}
```

#### `Child.wait`

```duckstruct nocheck
f wait(self): Task<Result<Exit, ProcessError>>
```

Waits for the program to end, and returns how it ended, as an [`Exit`](#exit-type).

#### `Child.write`

```duckstruct nocheck
f write(self, data: bytes): Task<Result<number, ProcessError>>
```

Writes `data` to the program's stdin, and returns how many bytes were written.

#### `Child.write_text`

```duckstruct nocheck
f write_text(self, text: string): Task<Result<number, ProcessError>>
```

Writes `text` to the program's stdin, as UTF-8, and returns how many bytes were written.

### `Exit` (type)

```duckstruct nocheck
pub enum Exit {
  Success,                    // it ended with 0
  Code { code: number },      // with another status, from 1 to 255
  Signal { name: string },    // a signal ended it, such as "SIGKILL"
}
```

How a program ended.

A status other than 0 isn't an `Err`, as what it means is up to each program. `grep` ends with 1 when nothing matches, and 2 when something went
wrong:

```duckstruct
use os::{ run, Exit }

let found = run("grep", ["duck"], input="goose\n".to_bytes()).await?
match found.exit {
  Exit::Success => print(found.text().trim()),
  Exit::Code { code: 1 } => print("no ducks"),
  Exit::Code { code } => print("grep failed with ${code}"),
  Exit::Signal { name } => print("grep was stopped by ${name}"),
}
// no ducks
```

### `Limit`

```duckstruct nocheck
pub struct Limit { cpu: number = 0, memory: number = 0 }
```

How much CPU time and memory a program started by [`run`](#run) or [`spawn`](#spawn) can use.
Both take it as `limit`.

| Field | Limit | 0 |
| --- | --- | --- |
| `cpu` | seconds of CPU time (a part of a second is a whole one) | no limit |
| `memory` | bytes it can map, its code and libraries included | no limit |

A program past its CPU time is sent `SIGXCPU`, which ends it, and `SIGKILL` a second later if it
caught that. Its `exit` is then `Exit::Signal`. CPU time is what it spends computing, not waiting,
so a program that sleeps isn't stopped: use [`within`](../time/#within) for that.

A program past its memory finds allocating fails, and what it does then is up to it: most end
with an error, and some crash. On macOS, `memory` isn't held to.

**Errors:** a limit below 0 is `ProcessError::Failed` with `EINVAL`.

```duckstruct
use os::{ run, Limit, Exit }

let spun = run("sh", ["-c", "while :; do :; done"], limit=Limit { cpu: 1 }).await?
match spun.exit {
  Exit::Signal { name } => print(name),   // SIGXCPU
  _ => print("it ended"),
}
```

### `Output`

```duckstruct nocheck
pub struct Output { exit: Exit, stdout: bytes, stderr: bytes }
```

What a program that's been [`run`](#run) left: how it ended, and what it wrote.

`exit` is an [`Exit`](#exit-type), and `stdout` and `stderr` are all it wrote to each.

#### `Output.ok`

```duckstruct nocheck
f ok(self): boolean
```

Returns whether the program ended with 0: whether `exit` is `Exit::Success`.

#### `Output.text`

```duckstruct nocheck
f text(self): string
```

Returns the program's stdout as a `string`, with bytes that aren't UTF-8 replaced.

### `ProcessError`

```duckstruct nocheck
enum ProcessError {
  NotFound { program: string },             // there's no such program
  Denied { program: string },               // it can't be run: not a program, or not allowed
  NoFolder { path: string },                // `cwd` isn't a folder
  NotText { program: string, at: number },  // a line that isn't UTF-8, from byte `at`
  Closed { program: string },               // it's closed, or that stream isn't an open pipe
  Failed { program: string, code: string }, // anything else, with the system's name for it
}
```

Why a program couldn't be run or used.

[`run`](#run), [`spawn`](#spawn) and the methods of [`Child`](#child) and [`Reader`](#reader)
return it in their `Err`. Reading [stdin](#stdin-type) returns one too, with `program`
`"stdin"`.

A program that uses `os` has `ProcessError` without importing it. It implements
[`Error`](../prelude/#error), so `?` passes it on, with a message such as
`no such program: gti`. An argument or variable that holds a NUL byte, or a variable's name
that's empty or holds `=`, is `Failed` with `EINVAL`.

### `Reader`

```duckstruct nocheck
pub opaque struct Reader
```

A spawned program's stderr, to read from.

[`Child.stderr`](#childstderr) returns it, when the program was spawned with
`stderr=Stdio::Pipe`. Its methods read as a [`Child`](#child)'s read its stdout: see
[Reading](#reading).

#### `Reader.read`

```duckstruct nocheck
f read(self): Task<Result<Option<bytes>, ProcessError>>
```

Reads some of the program's stderr, as it arrives, or returns `None` at the end.

#### `Reader.read_line`

```duckstruct nocheck
f read_line(self): Task<Result<Option<string>, ProcessError>>
```

Reads a line of the program's stderr, or returns `None` at the end.

**Errors:** `ProcessError::NotText` for a line that isn't UTF-8.

#### `Reader.read_to_end`

```duckstruct nocheck
f read_to_end(self): Task<Result<bytes, ProcessError>>
```

Reads all the rest of the program's stderr.

### `Signal`

```duckstruct nocheck
pub enum Signal {
  Hup,     // SIGHUP: its terminal has gone, or, by custom, read your settings again
  Int,     // SIGINT: Ctrl-C
  Quit,    // SIGQUIT: Ctrl-\
  Kill,    // SIGKILL: ends it at once; can't be caught or ignored
  Usr1,    // SIGUSR1 and SIGUSR2: whatever the program says they mean
  Usr2,
  Term,    // SIGTERM: asks it to end
  Stop,    // SIGSTOP: pauses it; can't be caught or ignored
  Cont,    // SIGCONT: carries on after a pause
  Winch,   // SIGWINCH: its terminal's size has changed
}
```

What the system sends a program to ask something of it.

Ctrl-C in a terminal sends `SIGINT`, and a service manager stopping a program sends `SIGTERM`.
Unless the program says otherwise, most of them end it at once. See
[How signals are handled](#how-signals-are-handled).

### `Stdin` (type)

```duckstruct nocheck
pub opaque struct Stdin
```

The program's stdin, to read from.

[`stdin()`](#stdin) returns it. It has the three read methods of a [`Child`](#child), and
reads as they do: see [Reading](#reading). It has no `close()`, and isn't for a
[`with let`](../../syntax/#closing-what-you-open-with-let).

A program that [spawns](#spawn) another with `stdin=Stdio::Inherit` passes it what's still to
come. What your own reads have already taken in isn't there for it, so read from one or the
other.

**Errors:** a [`ProcessError`](#processerror) with `program` `"stdin"`.

#### `Stdin.read`

```duckstruct nocheck
f read(self): Task<Result<Option<bytes>, ProcessError>>
```

Reads some of what has arrived on stdin, or returns `None` at the end.

#### `Stdin.read_line`

```duckstruct nocheck
f read_line(self): Task<Result<Option<string>, ProcessError>>
```

Reads a line of stdin, or returns `None` at the end.

**Errors:** `ProcessError::NotText`, with `program` `"stdin"`, for a line that isn't UTF-8.

A program that answers what's typed, a line at a time, until the input ends (Ctrl-D in a
terminal):

```duckstruct
use os::{ stdin }

let input = stdin()
let count = while true |0| |n| match input.read_line().await? {
  Option::Some(value) => {
    print("you said " + value)
    n + 1
  },
  Option::None => break,
}
print("${count} lines")   // 0 lines, with nothing on stdin
```

#### `Stdin.read_to_end`

```duckstruct nocheck
f read_to_end(self): Task<Result<bytes, ProcessError>>
```

Reads all the rest of stdin.

### `Stdio`

```duckstruct nocheck
pub enum Stdio {
  Pipe,      // read or written through the `Child`
  Inherit,   // your program's own
  Null,      // nothing to read, and what's written goes nowhere
}
```

What a spawned program's stdin, stdout or stderr is.

[`spawn`](#spawn) takes one for each:

| Parameter | Default |
|---|---|
| `stdin` | `Stdio::Null` |
| `stdout` | `Stdio::Pipe` |
| `stderr` | `Stdio::Inherit` |

### `Writer`

```duckstruct nocheck
pub opaque struct Writer
```

The program's stdout or stderr, to write a line or part of one to.

[`stdout()`](#stdout) and [`stderr()`](#stderr) return it. See
[How text is written](#how-text-is-written).

```duckstruct
use os::{ stdout }

stdout().write("3 + 4 = ")
stdout().print(3 + 4)              // 3 + 4 = 7, on one line
```

#### `Writer.is_tty`

```duckstruct nocheck
f is_tty(self): boolean
```

Returns whether it's a terminal, rather than a pipe, a file or nothing.

Colors and progress are for a terminal: a file or another program that gets the output is better off
without them.

```duckstruct
use os::{ stdout }

let bold = if stdout().is_tty() { "\u{1b}[1mquack\u{1b}[0m" } else { "quack" }
print(bold)   // quack, in bold in a terminal
```

#### `Writer.print`

```duckstruct nocheck
f print(self, x)
```

Writes `x` and a newline.

#### `Writer.write`

```duckstruct nocheck
f write(self, x)
```

Writes `x` alone, without a newline.

What's written is there at once, so a prompt is on the screen before the program waits for
what's typed:

```duckstruct
use os::{ stdin, stdout }

let input = stdin()
let count = while true |0| |n| {
  stdout().write("> ")
  match input.read_line().await? {
    Option::Some(value) => {
      print("you said " + value)
      n + 1
    },
    Option::None => break,
  }
}
print("${count} lines")   // > 0 lines, with nothing on stdin
```

#### `Writer.write_bytes`

```duckstruct nocheck
f write_bytes(self, data: bytes): Result<number, ProcessError>
```

Writes `data` as it is, and returns how many bytes that is.

It comes after what's been written and printed before it. It returns once it's all written, so it
waits while a program that reads it is slow to.

**Errors:** when it can't all be written: `ProcessError::Closed` when what was reading it has gone, and
`ProcessError::Failed` otherwise, with the code `ENOSPC` when a disk is full. (A program that uses no
sockets, tasks that wait or other programs is ended by the system instead when what was reading it
has gone, as most programs are.)

```duckstruct
use os::{ stdout }

let image = b"P5 2 1 255\n\x00\xff"
print(stdout().write_bytes(image + b"\n")? == 14)   // the image, then true
```

## Notes

### The program's folder

[`cwd()`](#cwd) and [`chdir`](#chdir) are the program's own, so after `chdir`:

- a relative path given to [`file`](../file/), such as `read("notes.txt")`, is from the new
  folder;
- a program [`run`](#run) or [`spawn`](#spawn)ed without a `cwd` runs in it, and a relative
  `cwd` is from it;
- [`absolute`](#absolute) takes a relative path from it.

A `file` task already running when the program moves may use either folder: move before
starting it, or after awaiting it.

### Where apps keep files

[`home()`](#home) is the user's home folder. Apps keep a user's files in folders the platform
chooses under it. These are the folders all apps share, so add a folder of your program's own
to them. Nothing is made: make your folder when you first write to it.

| | Linux | macOS |
| --- | --- | --- |
| [`config_dir()`](#config_dir): settings | `$XDG_CONFIG_HOME`, or `~/.config` | `~/Library/Application Support` |
| [`cache_dir()`](#cache_dir): what can be made again | `$XDG_CACHE_HOME`, or `~/.cache` | `~/Library/Caches` |
| [`data_dir()`](#data_dir): everything else | `$XDG_DATA_HOME`, or `~/.local/share` | `~/Library/Application Support` |

An `XDG` variable counts only when it's an absolute path, as the XDG spec says. Each is `None`
only when there's no home.

### Starting programs

[`run`](#run) and [`spawn`](#spawn) start a program the same way.

No shell is involved. Arguments reach the program exactly as they are, so spaces, quotes and
`$` in them need no care. For a pipeline or a wildcard, run a shell:
`run("sh", ["-c", "ls *.ds | wc -l"])`. Don't put text from outside in such a command, unless
it's quoted with [`shell_quote`](#shell_quote).

A `program` without a `/` is looked for on your program's `PATH`, as [`which`](#which) finds
it. One with a `/` is a path from the folder your program is in ([`cwd()`](#cwd)), whatever
`cwd` is.

### Reading

[`Stdin`](#stdin-type), [`Child`](#child) and [`Reader`](#reader) have the same three read
methods: `read()` returns some of what has arrived, `read_line()` a line, and
`read_to_end()` all the rest. The first two return `None` at the end.

`read_line()` returns each line as soon as it has arrived, without its `\n` (or `\r\n`). The
last line counts even without a `\n`. A line that isn't UTF-8 is a `ProcessError::NotText`.

### How text is written

[`eprint`](#eprint), and a [`Writer`](#writer)'s [`print`](#writerprint) and
[`write`](#writerwrite), take what `print` does, and write it the same way: a string as it is,
a number, a boolean, or anything else as it's written in a program. Not [bytes](../bytes/): say
how to write them, with `.to_hex()` or `.to_text_lossy()`, or write them as they are with
[`write_bytes`](#writerwrite_bytes).

Nothing is kept back to write later, as with `print`. What's written is there at once, even
without a newline. That also keeps stdout and stderr in the order they were written in when
they go to the same place, as a terminal, and an [`exit`](#exit) keeps the last line even if it
isn't finished.

### How signals are handled

- **A handler doesn't keep the program running.** Once there's nothing else to wait for, the
  program ends, as it would without it.
- **The same signal again, while its handler hasn't finished, isn't caught.** Most end the
  program, so pressing Ctrl-C a second time stops one that's slow to tidy up.
- **An [`until_signal`](#until_signal) that's waiting comes first.** Its signals go to it, not
  to a handler, and the handler gets them again once it's done.
- **`Kill` and `Stop` can't be caught or ignored.** A handler for them, or ignoring them, stops
  the program.
- **A second [`on_signal`](#on_signal) for a signal replaces the first.**

### Signals and other programs

[`Child.signal`](#childsignal) sends a signal to a program started with [`spawn`](#spawn), and
[`Child.stop`](#childstop) is `signal(Signal::Term)`.

What your program catches or ignores isn't passed on: a program it starts gets each signal's
default (except what your program was started ignoring, which stays ignored). Ctrl-C in a
terminal goes to every program it started, not only yours, so each gets its own `SIGINT`.

## See also

- [Running other programs](../../../guide/running-programs/): a guide to `run` and `spawn`:
  checking how a program ended, pipelines, several at once, time limits, and talking to one
  while it runs.
- [Finishing work on a signal](../../../guide/graceful-shutdown/): a guide to stopping cleanly
  on Ctrl-C or `SIGTERM`.
- [`file`](../file/): reading and writing files, and `FileError`.
- [`path`](../path/): putting paths together and taking them apart.
- [`term`](../term/): raw mode, keys as they're pressed, the terminal's size, and drawing on it.
- [`time`](../time/): `within`, for programs that take too long.
- [Targets](../../cli/#targets): building a native program.
