---
title: os
description: A program's arguments, exit status, environment variables, folder, stdin, stdout and stderr, running other programs, and signals.
---

```duckstruct nocheck
use os::{ args, exit, env, cwd, chdir, stdin, is_tty, eprint, stdout, stderr, run, spawn, Exit, Output, Stdio }
use os::{ on_signal, ignore_signal, reset_signal, until_signal, exit_by, Signal }
use os::{ absolute, home, config_dir, cache_dir, data_dir, temp_dir, which, shell_quote, Limit }
use os::{ username, hostname, pid, platform, arch }
```

`os` is a builtin module: `use os::...` means this one, not an `os.ds` of your own. It
gives what a command-line program needs: its arguments, its exit status, its environment
variables, the folder it's in, where the user's files go, what it's given on stdin, writing
to stderr and part of a line, running other programs, signals, and which system it's on.
It needs a native build: see [Targets](../../cli/#targets).

| Function | Gives |
|---|---|
| `args()` | `[string]`: the arguments the program was started with |
| `exit(status)` | nothing: the program ends there, with `status` |
| `env(name)` | `Option<string>`: an environment variable's value |
| `cwd()` | `Result<string, FileError>`: the folder the program is in |
| `chdir(path)` | `Result<string, FileError>`: moves the program to another folder, and gives it |
| `absolute(p)` | `Result<string, FileError>`: `p` as an absolute path, normalized |
| `home()` | `Option<string>`: the user's home folder |
| `config_dir()`, `cache_dir()`, `data_dir()` | `Option<string>`: where apps keep this user's settings, caches and data |
| `temp_dir()` | `string`: where temporary files go |
| `stdin()` | `Stdin`: what the program is given to read |
| `is_tty()` | `boolean`: whether stdin is a terminal |
| `eprint(x)` | nothing: `print`, to stderr |
| `stdout()`, `stderr()` | `Writer`: to write to, a line or part of one |
| `run(program, args, ...)` | `Task<Result<Output, ProcessError>>`: runs another program to its end |
| `spawn(program, args, ...)` | `Result<Child, ProcessError>`: starts another program, to use while it runs |
| `which(program)` | `Option<string>`: the program `run` would start, found on `PATH` |
| `shell_quote(s)` | `string`: `s` as one word for `sh` |
| `on_signal(signal, handler)` | nothing: runs `handler` each time `signal` comes |
| `until_signal(signals, task)` | `Task<Result<T, Signal>>`: `task`'s value, unless one of `signals` comes first |
| `ignore_signal(signal)`, `reset_signal(signal)` | nothing: ignores `signal`, or does with it what the program was started doing |
| `exit_by(signal)` | nothing: the program ends there, as `signal` would end it |
| `username()` | `Option<string>`: who the program runs as |
| `hostname()` | `string`: the machine's name |
| `pid()` | `number`: the program's process ID |
| `platform()`, `arch()` | `string`: `"linux"` or `"macos"`, and `"x86_64"` or `"aarch64"` |

## Arguments

`args()` is an array of strings, without the program's own name. It's empty when there are
none.

```duckstruct
use os::{ args }

let name = match args().get(0) {
  Option::Some { value } => value,
  Option::None => "duck",
}
print("hello, " + name)   // hello, duck, without arguments
```

Run a program with `ds run`, and its arguments go after `--`:

```bash
ds run hello.ds -- Daisy
```

An argument is given as it was passed, spaces and all. Bytes in one that aren't UTF-8 are
replaced with `�`, as a `string` is always UTF-8.

## Exit status

A program ends with status 0, or 1 if it fails. `exit(status)` ends it at once with another:

```duckstruct
use os::{ args, exit }

f usage() = {
  print("usage: greet <name>")
  exit(2)
}

let name = match args().get(0) {
  Option::Some { value } => value,
  Option::None => usage(),
}
print("hello, " + name)
```

`exit` never comes back, and nor does a function that ends with it. So `usage()` fits where a
`string` is needed, and `name` is a `string`.

A status is a whole number from 0 to 255. Anything else stops the program with an error, and
status 1.

What's been printed is kept, and open databases are closed. But a
[`with let`](../../syntax/#closing-what-you-open-with-let) around the `exit` doesn't call
`close()`, and tasks that are still running stop where they are.

## Environment variables

`env(name)` is `Option::Some { value }` with the variable's value, or `Option::None` when it
isn't set.

A variable set to `""` is `Option::Some` with an empty value, not `Option::None`. A name
that's empty or holds `=` is never set.

The environment is the one the program runs in, so `env` is never worked out when the
program is compiled.

A server takes the port to listen on from `PORT`, as hosts like Heroku set it, and uses
its own when it isn't set:

```duckstruct
use os::{ env }

let port = match env("PORT") {
  Option::Some { value } => value,
  Option::None => "8080",
}
print("would listen on 0.0.0.0:" + port)   // would listen on 0.0.0.0:8080, without PORT
```

## The folder it's in

`cwd()` is the folder the program is in, as an absolute path: the one it was started in, until
it moves. `chdir(path)` moves it, and gives the folder it's in then, as `cwd()` would:

```duckstruct
use os::{ cwd, chdir }

let start = cwd()?
print(chdir("/")?)   // /
print(cwd()?)        // /
chdir(start)?
```

Both are the program's own, so after `chdir`:

- a relative path given to [`file`](../file/), such as `read("notes.txt")`, is from the new
  folder;
- a program [`run` or `spawn`ed](#running-programs) without a `cwd` runs in it, and a relative
  `cwd` is from it.

A `file` task already running when the program moves may use either folder: move before
starting it, or after awaiting it.

`chdir` gives a [`FileError`](../file/#fileerror) when it can't move: `NotFound` for a path
that isn't there (`""` included), `NotFolder` for one that isn't a folder, and `Denied` for one
the program can't enter. `cwd()` gives `FileError::NotFound` if the folder has been removed
since the program moved there. A program that uses `os` has `FileError` in its prelude, as one
that uses `file` does.

`env("PWD")` isn't the same: it's what the shell that started the program said, it's not
always set, and `chdir` doesn't change it.

`absolute(p)` is `p` after the folder the program is in when it's relative, and
[normalized](../path/#putting-paths-together) either way. Like `cwd()`, it's a
`FileError::NotFound` if that folder has been removed. It works on the text, as `path` does:
it doesn't follow links, or ask whether the path is there.

```duckstruct
use os::{ absolute, chdir }

chdir("/usr")?
print(absolute("lib/../bin")?)   // /usr/bin
print(absolute("/etc/./hosts")?)   // /etc/hosts
```

## Where things go

`home()` is the user's home folder: `$HOME`, or, when that isn't set, the one the system has
for the user the program runs as. It's `None` only when neither has one.

Apps keep a user's files in folders the platform chooses. These are the folders all apps share,
so add a folder of your program's own to them. Nothing is made: make your folder when you first
write to it.

| | Linux | macOS |
| --- | --- | --- |
| `config_dir()`: settings | `$XDG_CONFIG_HOME`, or `~/.config` | `~/Library/Application Support` |
| `cache_dir()`: what can be made again | `$XDG_CACHE_HOME`, or `~/.cache` | `~/Library/Caches` |
| `data_dir()`: everything else | `$XDG_DATA_HOME`, or `~/.local/share` | `~/Library/Application Support` |

An `XDG` variable counts only when it's an absolute path, as the XDG spec says. Each is `None`
only when there's no home.

```duckstruct
use os::{ config_dir }
use file::{ make_folder, write }
use path

match config_dir() {
  Option::Some { value } => {
    let mine = path::join(value, "pond")
    make_folder(mine).await?
    write(path::join(mine, "settings.toml"), "quack = true\n").await?
  },
  Option::None => print("no home to keep settings in"),
}
```

`temp_dir()` is where temporary files go: `$TMPDIR`, normalized, or `/tmp`.
[`file::temp_file`](../file/#temporary-files) makes one there that's gone when you're done.

## Reading stdin

`stdin()` gives a `Stdin`, which reads what the program is given: what's typed in a terminal,
what's piped in, or a file (`ds run . < notes.txt`). It has the three read methods of a
[`Child`](#programs-that-keep-running):

| Method | Gives |
|---|---|
| `read()` | `Task<Result<Option<bytes>, ProcessError>>`: some of what has arrived, or `None` at the end |
| `read_line()` | `Task<Result<Option<string>, ProcessError>>`: a line, or `None` at the end |
| `read_to_end()` | `Task<Result<bytes, ProcessError>>`: all the rest |

`read_line()` gives each line as soon as it has arrived, without its `\n` (or `\r\n`). The last
line counts even without a `\n`. A line that isn't UTF-8 is a `ProcessError::NotText`, with
`program` `"stdin"`.

A program that answers what's typed, a line at a time, until the input ends (Ctrl-D in a
terminal):

```duckstruct
use os::{ stdin }

let input = stdin()
let count = while true |0| |n| match input.read_line().await? {
  Option::Some { value } => {
    print("you said " + value)
    n + 1
  },
  Option::None => break,
}
print("${count} lines")   // 0 lines, with nothing on stdin
```

To take everything that's piped in, as `printf 'quack' | my-tool` gives it:

```duckstruct
use os::{ stdin }

let text = stdin().read_to_end().await?.to_text_lossy()
print(text.length())   // 0, with nothing on stdin
```

There's only one stdin. Each `stdin()` reads the same, so what one has read past is there
for the next, and it's never closed: a `Stdin` has no `close()`, and isn't for a
[`with let`](../../syntax/#closing-what-you-open-with-let). A program started without a
stdin reads it as empty.

A program that [spawns](#programs-that-keep-running) another with `stdin=Stdio::Inherit`
gives it what's still to come. What your own reads have already taken in isn't there for it,
so read from one or the other.

### A terminal or a pipe

`is_tty()` is `true` when stdin is a terminal, where someone is typing, and `false` when it's a
pipe, a file or nothing. A tool can then choose how to behave:

```duckstruct
use os::{ stdin, is_tty }

if is_tty() {
  print("type a question, and Ctrl-D to end")
} else {
  let piped = stdin().read_to_end().await?.to_text_lossy()
  print("answering " + piped.length() + " characters")   // answering 0 characters
}
```

## Writing to stdout and stderr

`print` writes a line to stdout. `eprint(x)` writes one to stderr, which is for what isn't the
program's output: messages, progress and warnings. A tool whose stdout is piped somewhere,
or has to be exactly one JSON document, can still tell its user what's going on.

`stdout()` and `stderr()` give a `Writer`, for writing part of a line too:

| Method | Writes |
|---|---|
| `print(x)` | `x` and a newline |
| `write(x)` | `x` alone |

Each takes what `print` does, and writes it the same way: a string as it is, a number, a
boolean, or anything else as it's written in a program. Not [bytes](../bytes/): say how to
write them, with `.to_hex()` or `.to_text_lossy()`. `stdout().print(x)` is `print(x)`, and
`stderr().print(x)` is `eprint(x)`.

```duckstruct
use os::{ eprint, stdout }

eprint("reading the config")       // on stderr
stdout().write("3 + 4 = ")
stdout().print(3 + 4)              // 3 + 4 = 7, on one line
```

Nothing is kept back to write later, as with `print`. What's written is there at once, even
without a newline, so a prompt is on the screen before the program waits for what's typed:

```duckstruct
use os::{ stdin, stdout }

let input = stdin()
let count = while true |0| |n| {
  stdout().write("> ")
  match input.read_line().await? {
    Option::Some { value } => {
      print("you said " + value)
      n + 1
    },
    Option::None => break,
  }
}
print("${count} lines")   // > 0 lines, with nothing on stdin
```

It also keeps stdout and stderr in the order they were written in when they go to the same
place, as a terminal, and an [`exit`](#exit-status) keeps the last line even if it isn't
finished.

## Running programs

`run` starts another program, waits for it to end, and gives what it wrote:

```duckstruct
use os::{ run }

let out = run("git", ["log", "-1", "--format=%s"]).await?
if out.ok() { print(out.text().trim()) }
```

Everything after `program` is optional, and best given by name:

| Parameter | Default | |
|---|---|---|
| `args: [string]` | `[]` | its arguments |
| `cwd: string` | `""` | the folder it runs in; `""` is your program's own |
| `env: Map<string, string>` | `[:]` | variables to set, on top of your program's environment |
| `input: bytes` | `b""` | what it reads from stdin, which then ends |

```duckstruct
use os::{ run }

let sorted = run("sort", ["-r"], input="duck\ngoose\n".to_bytes(), env=["LC_ALL": "C"]).await?
print(sorted.text().trim().split("\n"))   // ["goose", "duck"]
```

No shell is involved. Arguments reach the program exactly as they are, so spaces, quotes and
`$` in them need no care. For a pipeline or a wildcard, run a shell:
`run("sh", ["-c", "ls *.ds | wc -l"])`. Don't put text from outside in such a command.

A `program` without a `/` is looked for on your program's `PATH`. One with a `/` is a path from
the folder your program is in ([`cwd()`](#the-folder-its-in)), whatever `cwd` is.

It's async, so several can run at once:

```duckstruct
use os::{ run }

let [a, b] = await [run("sleep", ["0.1"]), run("sleep", ["0.1"])]   // 0.1 s, not 0.2 s
```

`run` waits until the program has ended and closed its output. One that leaves another running
in the background with the same output keeps `run` waiting for that one too.

### What it gives

```duckstruct nocheck
struct Output { exit: Exit, stdout: bytes, stderr: bytes }

enum Exit {
  Success,                    // it ended with 0
  Code { code: number },      // with another status, from 1 to 255
  Signal { name: string },    // a signal ended it, such as "SIGKILL"
}
```

| Method | Gives |
|---|---|
| `out.ok()` | whether `out.exit` is `Exit::Success` |
| `out.text()` | its stdout as a `string`, with bytes that aren't UTF-8 replaced |

A status other than 0 isn't an `Err`, as what it means is up to each program. `grep` ends with
1 when nothing matches, and 2 when something went wrong:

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

Nothing warns you if you never look at `out.exit`, so check it when it matters.

### Stopping one that takes too long

[`within`](../time/) kills the program when its time is up:

```duckstruct
use os::{ run }
use time::{ within }

match within(100, run("sleep", ["60"])).await {
  Result::Ok { value } => print("done"),
  Result::Err { error } => print(error.message()),   // took longer than 100 ms
}
```

Only that program is killed, not others it started.

### Limits

`limit` holds a program to some CPU time and memory, which `run` and `spawn` both take:

```duckstruct nocheck
struct Limit { cpu: number = 0, memory: number = 0 }
```

| Field | Limit | 0 |
| --- | --- | --- |
| `cpu` | seconds of CPU time (a part of a second is a whole one) | no limit |
| `memory` | bytes it can map, its code and libraries included | no limit |

A program past its CPU time is sent `SIGXCPU`, which ends it, and `SIGKILL` a second later if it
caught that. Its `exit` is then `Exit::Signal`. CPU time is what it spends computing, not waiting,
so a program that sleeps isn't stopped: use [`within`](#stopping-one-that-takes-too-long) for that.
A program past its memory finds allocating fails, and what it does then is up to it: most end with
an error, and some crash. On macOS, `memory` isn't held to.

```duckstruct
use os::{ run, Limit, Exit }

let spun = run("sh", ["-c", "while :; do :; done"], limit=Limit { cpu: 1 }).await?
match spun.exit {
  Exit::Signal { name } => print(name),   // SIGXCPU
  _ => print("it ended"),
}
```

A limit below 0 is `ProcessError::Failed` with `EINVAL`.

### Finding programs and quoting

`which(program)` is the file `run(program)` would start: the first in a folder on `PATH` that
the program may run, or `None`. A name with a `/` isn't looked for: it's given back when it may be
run. Without `PATH`, it's `/usr/bin:/bin`, and an empty part of it is the folder the program is in.

```duckstruct
use os::{ which }

match which("sh") {
  Option::Some { value } => print(value),   // /usr/bin/sh, or /bin/sh
  Option::None => print("no shell"),
}
```

`shell_quote(s)` writes `s` as one word for `sh`, however it's written: put text from outside in
a command with it. Plain words are left as they are, and anything else is put in `'...'`:

```duckstruct
use os::{ run, shell_quote }

let name = "it's a \"duck\"; rm -rf /"
print(shell_quote("notes.txt"))   // notes.txt
print(shell_quote(name))          // 'it'"'"'s a "duck"; rm -rf /'
let out = run("sh", ["-c", "printf %s " + shell_quote(name)]).await?
print(out.text() == name)         // true
```

## Programs that keep running

`spawn` starts a program and gives a `Child` at once, to read from and write to while it runs:

```duckstruct
use os::{ spawn }

with let child = spawn("sh", ["-c", "echo ready; sleep 60"])? {
  match child.read_line().await? {
    Option::Some { value } => print(value),   // ready
    Option::None => print("it ended"),
  }
}   // it's killed here
```

Start one in a [`with let`](../../syntax/#closing-what-you-open-with-let), which kills it when
the block ends, however it ends. Without that, or a `close()`, it goes on running after your
program has ended.

`spawn` takes `args`, `cwd` and `env` as `run` does, and what the program's streams are:

| Parameter | Default |
|---|---|
| `stdin: Stdio` | `Stdio::Null` |
| `stdout: Stdio` | `Stdio::Pipe` |
| `stderr: Stdio` | `Stdio::Inherit` |

```duckstruct nocheck
enum Stdio {
  Pipe,      // read or written through the `Child`
  Inherit,   // your program's own
  Null,      // nothing to read, and what's written goes nowhere
}
```

A pipe holds only so much. A program that fills one waits until it's read, so if you don't mean
to read its stdout, pass `stdout=Stdio::Inherit` or `stdout=Stdio::Null`.

| Method | Gives |
|---|---|
| `read()` | `Task<Result<Option<bytes>, ProcessError>>`: some of its stdout, or `None` at the end |
| `read_line()` | `Task<Result<Option<string>, ProcessError>>`: a line, or `None` at the end |
| `read_to_end()` | `Task<Result<bytes, ProcessError>>`: all the rest |
| `stderr()` | a `Reader` of its stderr, if it's a pipe, with the same three methods |
| `write(data)`, `write_text(text)` | `Task<Result<number, ProcessError>>`: the bytes written to its stdin |
| `close_write()` | `Task<Result<boolean, ProcessError>>`: ends its stdin |
| `wait()` | `Task<Result<Exit, ProcessError>>`: how it ended, once it has |
| `stop()` | `boolean`: asks it to end (`SIGTERM`); `false` if it already had |
| `close()` | `boolean`: kills it if it's still running; `false` if it was closed already |
| `signal(s)` | `boolean`: sends it the [signal](#signals) `s`; `false` if it had already ended |

Many programs wait for the end of their input before they finish, so call `close_write()`
when you've written it all:

```duckstruct
use os::{ spawn, Stdio }

with let child = spawn("cat", stdin=Stdio::Pipe)? {
  child.write_text("quack\n").await?
  child.close_write().await?
  print(child.read_to_end().await?.to_text_lossy().trim())   // quack
}
```

To let a program finish what it's doing, ask it to stop, and give it some time:

```duckstruct
use os::{ spawn }
use time::{ within }

with let child = spawn("sleep", ["60"])? {
  child.stop()
  match within(2000, child.wait()).await {
    Result::Ok { value } => print("it stopped"),
    Result::Err { error } => print("it's killed instead"),
  }
}
```

## Signals

The system sends a program a signal to ask something of it: Ctrl-C in a terminal sends
`SIGINT`, and a service manager stopping it sends `SIGTERM`. Unless the program says otherwise,
most of them end it at once.

```duckstruct nocheck
enum Signal {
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

### Finishing what it's doing

`until_signal` waits for a task, but only until one of the signals comes. Then the task is
cancelled, as [`within`](../time/) cancels one, and the result is the signal:

```duckstruct
use os::{ until_signal, exit_by, Signal }
use time::{ sleep }

f serve() = {
  await sleep(10)   // the program's work, until it's asked to stop
  "served"
}

match until_signal([Signal::Int, Signal::Term], serve()).await {
  Result::Ok { value } => print(value),   // served
  Result::Err { error } => {
    print("tidying up")
    exit_by(error)
  },
}
```

`exit_by(signal)` ends the program as the signal would have, after what it's printed is out,
so the shell or service manager that started it sees that it was stopped, not that it failed.
Only the signals that end a program can be given: `Hup`, `Int`, `Quit`, `Kill`, `Usr1`, `Usr2`
and `Term`.

### Handlers

`on_signal` runs a function each time a signal comes, as a task of its own, between the
program's `await`s. It can be async:

```duckstruct
use os::{ on_signal, Signal }

on_signal(Signal::Hup, f(s: Signal) = print("reading the settings again"))
on_signal(Signal::Usr1, f(s: Signal) = print("still here"))
print("waiting")
```

- **A handler doesn't keep the program running.** Once there's nothing else to wait for, the
  program ends, as it would without it.
- **The same signal again, while its handler hasn't finished, isn't caught.** Most end the
  program, so pressing Ctrl-C a second time stops one that's slow to tidy up.
- **An `until_signal` that's waiting comes first.** Its signals go to it, not to a handler,
  and the handler gets them again once it's done.
- **`Kill` and `Stop` can't be caught or ignored.** A handler for them, or ignoring them, stops
  the program.
- A second `on_signal` for a signal replaces the first.

`ignore_signal(signal)` makes it do nothing, and `reset_signal(signal)` puts back what the
program was started with, its handler gone: usually the system's default, but ignored if it was
started ignoring it, as `nohup` does with `SIGHUP`.

### Signals and other programs

`child.signal(s)` sends one to a program [started with `spawn`](#programs-that-keep-running).
`stop()` is `signal(Signal::Term)`.

What your program catches or ignores isn't passed on: a program it starts gets each signal's
default (except what your program was started ignoring, which stays ignored). Ctrl-C in a
terminal goes to every program it started, not only yours, so each gets its own `SIGINT`.

## The system it's on

| Function | Gives |
| --- | --- |
| `platform()` | `"linux"` or `"macos"` |
| `arch()` | `"x86_64"` or `"aarch64"` |
| `hostname()` | the machine's name |
| `username()` | `Option<string>`: the name of the user the program runs as, or `None` if the system has none for it |
| `pid()` | the program's process ID |

`platform()` and `arch()` are those the program was built for.

```duckstruct
use os::{ platform, arch, pid }

if platform() == "macos" { print("on a Mac") } else { print("on Linux") }
print(arch())   // x86_64
print(pid() > 0)   // true
```

## `ProcessError`

When a program can't be run or used, the `Result` is an `Err` holding a `ProcessError`:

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

Reading [stdin](#reading-stdin) gives a `ProcessError` too, with `program` `"stdin"`.

A program that uses `os` has `ProcessError` without importing it. It implements
[`Error`](../prelude/#error), so `?` passes it on, with a message such as
`no such program: gti`. An argument or variable that holds a NUL byte, or a variable's name
that's empty or holds `=`, is `Failed` with `EINVAL`.
