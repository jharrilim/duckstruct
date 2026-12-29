# Processes: `args`, `exit`, `run`, `spawn`, stdin, stdout and stderr in `os`

Status: built, all three steps.

## Goal

A native program can be a proper command-line tool: read its arguments, choose its exit
status, and run other programs.

```duckstruct nocheck
use os::{ args, exit, run, spawn }

// Run a program to its end, and take what it wrote.
let out = run("git", ["status", "--short"], cwd="repo").await?
if !out.ok() { exit(1) }
print(out.text())

// Start one, and talk to it while it runs.
with let server = spawn("my-server", ["--port", "8080"])? {
  print(server.read_line().await?)
}   // stopped here, however the block ends
```

Before this, `os` had only `env`. A program couldn't see its arguments, and its status was 0,
or 1 when it failed. `os::args()` was already under "Later" in [run-and-test.md](run-and-test.md).

Not goals: a shell, pipelines between programs (`a | b`), terminals (pty), or Windows.

## The API

| Function | Gives |
|---|---|
| `args()` | `[string]`: the program's arguments, without its own name |
| `exit(status)` | never: the program ends with `status`, 0 to 255 |
| `run(program, args, cwd, env, input)` | `Task<Result<Output, ProcessError>>`: runs it to its end |
| `spawn(program, args, cwd, env, stdin, stdout, stderr)` | `Result<Child, ProcessError>`: starts it |

Everything after `program` is optional, and best given by name.

| Parameter | Default | |
|---|---|---|
| `args: [string]` | `[]` | passed as they are |
| `cwd: string` | `""` | the folder it runs in; `""` is the program's own |
| `env: Map<string, string>` | `[:]` | set on top of the program's own environment |
| `input: bytes` | `b""` | `run`: what it reads from stdin, which then ends |
| `stdin: Stdio` | `Null` | `spawn`: `Pipe`, `Inherit` or `Null` |
| `stdout: Stdio` | `Pipe` | the same |
| `stderr: Stdio` | `Inherit` | the same |

```duckstruct nocheck
pub enum Stdio {
  Pipe,      // read or written through the `Child`
  Inherit,   // the program's own
  Null,      // empty to read, and dropped when written
}
pub enum Exit {
  Success,                    // 0
  Code { code: number },      // 1 to 255: what it means is up to the program
  Signal { name: string },    // ended by a signal, such as "SIGKILL"
}
pub struct Output { exit: Exit, stdout: bytes, stderr: bytes }
```

| Method | Gives |
|---|---|
| `out.ok()` | whether `out.exit` is `Exit::Success` |
| `out.text()` | its stdout as a `string`, with what isn't UTF-8 replaced |

### `Child`

Opaque, as a `net` `Connection` is.

| Method | Gives |
|---|---|
| `child.read()` | `Task<Result<Option<bytes>, ProcessError>>`: some of its stdout, or `None` at the end |
| `child.read_line()` | `Task<Result<Option<string>, ProcessError>>`: a line, or `None` at the end |
| `child.read_to_end()` | `Task<Result<bytes, ProcessError>>`: all the rest |
| `child.stderr()` | a `Reader` of its stderr, with the same three methods |
| `child.write(data)`, `child.write_text(text)` | `Task<Result<number, ProcessError>>`: to its stdin |
| `child.close_write()` | `Task<Result<boolean, ProcessError>>`: ends its stdin |
| `child.wait()` | `Task<Result<Exit, ProcessError>>`: how it ended; the same each time it's asked |
| `child.stop()` | `boolean`: asks it to end (SIGTERM) |
| `child.close()` | `boolean`: ends it (SIGKILL) if it's still running, and closes its pipes |

The names and what they give are `Connection`'s, so there's one way to read a stream.

### Errors

```duckstruct nocheck
enum ProcessError {
  NotFound { program: string },               // no such program
  Denied { program: string },                 // not allowed to run it
  NoFolder { path: string },                  // `cwd` isn't a folder
  NotText { program: string, at: number },    // `read_line` of something that isn't UTF-8
  Closed { program: string },                 // it's closed, or that stream isn't an open pipe
  Failed { program: string, code: string },   // anything else
}
```

It's in the prelude of a program that uses `os`, and implements `Error`, as `FileError` does
for `file`.

## Decisions

1. **In `os`, not a module of its own.** Only what a program reaches is checked and emitted
   ([reachable-modules.md](reachable-modules.md)), so one that only reads `env` pays nothing.
2. **`run`, not `exec`.** In Unix, `exec` replaces the current process, and in Node it runs a
   shell command. The name is left free for the first, if it's wanted.
3. **No shell.** Arguments are an array and reach the program as written, so there's nothing
   to escape or inject. `run("sh", ["-c", "ls | wc -l"])` asks for a shell.
4. **How a program ended is an enum, `Exit`, and never an `Err`.** `Err` is for a program that
   couldn't be started or used. What a status means is up to each program, so the caller decides:
   `grep` exits with 1 when no line matches, which is an answer, and with 2 when it can't read
   the file, which is a failure.

   ```duckstruct nocheck
   let found = run("grep", ["TODO", "main.ds"]).await?
   match found.exit {
     Exit::Success => print(found.text()),
     Exit::Code { code: 1 } => print("nothing to do"),
     Exit::Code { code } => print("grep failed with ${code}"),
     Exit::Signal { name } => print("grep was stopped by ${name}"),
   }
   ```

   Only 0 has a name, as it's the only status all programs agree on. A `match` has to cover
   the others, but nothing warns when `out.exit` is never looked at.
5. **`spawn` isn't async.** Starting a program doesn't wait for it, so it gives a `Child` at
   once. That also keeps it usable in a `with let` without an `await`.
6. **`spawn` passes stderr through, and gives no stdin.** A pipe nobody reads fills up, and the
   child then stops for ever. With these defaults only stdout can do that, which is what `spawn`
   is for. `run` reads both, so it can't happen there.
7. **`close()` kills.** `with let` can't wait for a `close()`, and a child may ignore a polite
   request. `stop()` then `wait()`, perhaps in `within`, is the polite way.
8. **Only the child itself is killed,** not the programs it started. Putting each child in a
   process group would reach those, but Ctrl-C in a terminal would then no longer reach the
   child, and it couldn't read from the terminal.
9. **A child that's let go carries on.** The program ends when its tasks have, and a `Child`
   nobody waits for isn't one. One that's still running then isn't killed.
10. **A `program` with a `/` in it is from the program's own folder,** whatever `cwd` is. One
    without is looked for on the program's own `PATH`, not one given in `env`.
11. **An argument, name or value holding a NUL is refused** (`Failed` with `EINVAL`), as the
    system would cut it short there. So is an `env` name that's empty or has `=`.
12. **`exit` ends the program there.** Output already printed is out, as `print` doesn't buffer.
    Open `with let`s aren't closed, and tasks still running are dropped. It's the C library's
    `exit`, as returning from `main` is, so SQLite's databases are closed. A status that isn't a
    whole number from 0 to 255 stops the program with an error: the system keeps only the low
    8 bits, so 256 would look like success.
13. **`args` are read when the program runs,** never folded. One that isn't UTF-8 has what isn't
    replaced, since a `string` must be UTF-8.

## How it works

### `args` and `exit`

The generated `main` takes `argc` and `argv`, and keeps them in globals (`ds_argc`, `ds_argv`),
only in a program that reaches `args`: others' `main` takes nothing, as before. The leaves are
`__os_arg_count()` and `__os_arg(i)`.

`exit` is a leaf that ends its block, as `__stop` does, with `Terminator::Exit` and a status in
place of a message. Its type is `never`, which fits anywhere, and a function that always ends
with it gives `never` too. So natively a call of one, or an `await` of its task, also ends its
block: `match x { ..., Option::None => usage() }` has the other cases' kind.

`ds run` passes on what follows `--`: `ds run . -- a b`, or `ds run -- a b` for the current
project.

### Starting a child

A C runtime, `process.c`, linked in only when a program can start one, as `tls.c` is. It uses
`posix_spawn`, rather than `fork`, as a program can have helper threads (files, name lookups).
The folder is `posix_spawn_file_actions_addchdir_np`, which isn't in POSIX, but macOS and glibc
have it.

Two things it gets wrong by itself:

- A missing folder and a missing program are both `ENOENT`. The runtime checks the folder first.
- `bin/env` with `cwd` `/usr` is looked for in `/usr`. The runtime makes such a path absolute
  first (decision 10).

Leaves take strings, bytes and numbers, so arguments are sent as one `bytes`, each followed by a
NUL, and the environment in the same way as `name=value`. How many there should be goes with
them, so one that has a NUL of its own makes too many, and is refused (decision 11).

### Reading and writing

The `net` runtime has the parts already: `poll()`, buffers, line reads, queued writes, limits
and cancelling. A child's pipe is a connection there (marked `pipe`), with two differences:

- `recv`, `send` and `shutdown` only work on sockets. A pipe uses `read`, `write` and `close`.
- A pipe goes one way, so a `Child` holds one handle for each stream, and one for the process.

Socket pairs in place of pipes would need no change to `net.c`, but on Linux a child whose
stdout is a socket can't open `/dev/stdout`, which scripts do.

### Noticing that it ended

The first `spawn` sets a `SIGCHLD` handler that writes a byte to a pipe of our own, which
`ds_net_wait` watches beside the sockets. It then asks about each child it started
(`waitpid(pid, WNOHANG)`), never about any child at all. The handler has `SA_RESTART`, so the
file helper's reads aren't cut short. No thread is needed for each child.

A child that's been closed stays in the table until it's been asked about, so none is left a
zombie, but it doesn't keep the program running.

### `run`

In duckstruct, over the same leaves: it spawns in a `with let`, then sends `input`, reads both
streams, and waits, all at the same time. One after the other would hang: a child blocked
writing to stderr never ends its stdout.

**"At the same time" needs care under `sync`.** There, calling an async *function* runs it to
its end before the next line. A *leaf* gives a real task even so, so `run` starts each leaf in a
`let` of its own, and awaits them after:

```duckstruct nocheck
let sent = __net_write(child.stdin, input)
let out = __net_read(child.stdout, 3, 0)
let err = __net_read(child.stderr, 3, 0)
```

(Writing this found that `await [a(), b()]` ran one after the other natively. That's fixed.)

A write that fails because the child closed its stdin (`EPIPE`) is ignored: `head` does that, and
its output is still good.

`run` ends once both streams have, so a child that leaves a program of its own running, with the
same stdout, keeps it waiting for that one.

**Cancelling needs nothing new.** `within(5000, run(...))` cancels the task, its `with let` calls
`close()`, and the child is killed. Under `sync`, `within` doesn't limit anything, as now.

### What children would inherit

Both seen with a C program that sets its socket up as `net.c` does:

- **Open sockets.** None was marked close-on-exec. A child would hold a server's listening socket
  open, so its port could stay in use after the server ended, and clients' connections wouldn't
  close. Every descriptor the runtimes make now has `FD_CLOEXEC`: `net.c`'s sockets and lookup
  pipe, the file helper's pipe, and opened files (`fopen`'s `e`). SQLite set it already.
- **Ignoring `SIGPIPE`.** `net.c` ignores it, and a child starts with that too, which changes how
  tools behave in pipelines (`yes | head`). `posix_spawn` is told to reset it.

## The program's own stdin

Asked for in [jharrilim/duckstruct#5](https://github.com/jharrilim/duckstruct/issues/5), by a
terminal assistant that's both a REPL and something to pipe a prompt into.

```duckstruct nocheck
use os::{ stdin, is_tty }

if is_tty() {
  let line = stdin().read_line().await?   // Option<string>, None at the end
} else {
  let all = stdin().read_to_end().await?
}
```

`stdin()` gives a `Stdin`, with `Child`'s three reads and its errors (`program` is `"stdin"`).
`is_tty()` is `isatty(0)`, a leaf that needs only the C library, as `__time_now` is. A `Writer`'s
`is_tty()` came later, for stdout and stderr.

`file::read("/dev/stdin")` couldn't do it: the native read seeks to the end to size the file,
which fails on a pipe.

1. **A slot in `net.c`'s table, read as a child's stdout is** (`ds_net_stdin`). Lines, the
   buffer, `poll()`, cancelling and `sync` are all there already.
2. **One for the program.** Every `stdin()` gives the same handle, so what one read has taken
   in past a line is there for the next, however many `Stdin`s there are.
3. **It's a copy of fd 0** (`F_DUPFD_CLOEXEC`), so a child given `Stdio::Inherit` still gets
   fd 0 itself. What we've read into our buffer isn't there for it.
4. **Never non-blocking.** `O_NONBLOCK` is on what fd 0 shares with every process that has it,
   so it would be left on the shell's terminal, and on the other end of a pipeline. It's read
   only after `poll()` says there's something, which a read of a pipe, a terminal or a file
   then doesn't wait for. macOS's `poll()` refuses devices (`/dev/null`, `/dev/tty`), so there
   `select()` does the waits that have one (`wait_on`).
5. **Nothing closes it.** A `Stdin` has no `close()`, so a `with let` of one is an error rather
   than a way to close the real stdin.
6. **A program started without a stdin** (fd 0 closed) reads `/dev/null` in its place: an empty
   stdin, as the issue asked.

## Writing to stdout and stderr

Asked for in [jharrilim/duckstruct#6](https://github.com/jharrilim/duckstruct/issues/6), by a
tool whose stdout has to be one JSON document, and that asks for input after a `> `.

```duckstruct nocheck
use os::{ eprint, stdout, stderr }

eprint("reading the config")   // a line, to stderr
stdout().write("> ")           // part of a line
stderr().print(3)              // the same as eprint(3)
```

1. **In `os`, not the prelude.** JavaScript is for the browser, whose console has no stderr
   to speak of and no part of a line, and `os` is native only.
2. **`eprint(x)`, and `Writer`s for the rest.** `eprint` is the call most programs want.
   `stdout()` and `stderr()` give a `Writer`, with `print(x)` and `write(x)` (without a
   newline). Functions named `write` and `write_err` would clash with `file`'s `write`, and a
   program can't import a name as another. A method can't, and the same two methods cover
   both streams.
3. **They take what `print` takes,** and write it as it does: through one leaf,
   `__os_write(x, fd, line)`, lowered as `print` is (`Op::Write`), with `dprintf` to the file
   descriptor and the number formatting `print` uses (`ds_write_number`). Bytes are refused
   as `print` refuses them, where the program calls them.
4. **Nothing is kept back.** As with `print`, it's written straight to the descriptor, not
   through stdio's buffer, so a prompt is on the screen at once, the two streams keep their
   order in one place, and `exit` keeps an unfinished line.
5. **Not async.** `print` isn't, and a write to a terminal or a pipe that's being read doesn't
   wait long. One to a pipe nobody reads waits until it is, as `print` does.
6. **`write_bytes` is its own method,** as what `write` takes is written as text. Unlike the others it
   gives a `Result`: a picture or an archive with its end missing is worse than none, where a lost
   line of text is only that. It's `write()` in `system.c`, with only the C library.

## Tests

- **`args`**: none, several, an empty one, spaces, non-ASCII, not UTF-8; through `ds run . --`.
- **`exit`**: 0, 3, 255, 256, 1.5; in a function, a `match` and an async function; what was
  printed before it is there.
- **`run`**: output on both streams; status 0, another, and a signal; `input`; `cwd`; `env` added
  and replaced; each error; arguments with spaces, quotes, `$` and a NUL.
- **No deadlock**: a child that writes 1 MB to stderr, then to stdout, while it's sent 1 MB; the
  same under `sync`.
- **`spawn`**: lines as they come, a conversation through stdin, `wait` twice, `stop`, `close`,
  and using it after.
- **Cancelling**: `within` around `run` and around `wait`; the child is gone afterwards.
- **Nothing inherited**: a child of a program with a listener, a connection and an open database
  lists its descriptors, and has only its three. `SIGPIPE` ends it.
- **No zombies** after 1,000 short children, and descriptors back to where they were.
- **Memory**: `live=0` for all of them.

They run programs every system has (`sh`, `cat`, `env`), in the Docker image only, as all native
tests do.

## Steps

Each is a branch with its tests and docs, and is useful without the next.

1. **`args` and `exit`**, and `ds run . -- a b`. Done. No C runtime, and enough for small tools.
2. **`run`**, with `process.c`, pipes in `net.c`, `SIGCHLD` and `FD_CLOEXEC`. Done.
3. **`spawn`**: `Child` and its methods, and `Stdio`. Done. A program that starts one and never
   waits for anything still needs `net.c`, so it's given the tasks `net.c` would finish.

## Later

- **Reading the program's own stdin, and writing to stderr.** Neither can be done today, and a
  command-line tool soon wants both. The pipes of step 2 would carry stdin. **Fixed after:**
  `stdin()` and `is_tty()`, then `eprint`, `stdout()` and `stderr()`, both below.
- **`cwd()`**, the folder the program runs in. **Fixed after:** `cwd()` and `chdir(path)`,
  from [jharrilim/duckstruct#13](https://github.com/jharrilim/duckstruct/issues/13). Both are
  synchronous system calls (`getcwd`, `chdir`), lowered as string helpers, so they need no C
  runtime; they give `file`'s `FileError`, since what can go wrong is about a path.
- **`exec`**, replacing the program, and sending other signals. **Fixed after** (the signals):
  `child.signal(s)`, in [signals.md](signals.md).
- **Catching signals**, so a server can finish its requests on SIGTERM. **Fixed after:**
  `on_signal`, `until_signal` and `exit_by`, in [signals.md](signals.md).
- **Leaving a variable out of the child's environment**, or starting from an empty one.
- **A limit on how much `run` keeps.**
- **Listing, making and removing files and folders**: in `file`, not here. **Fixed after:**
  `list`, `info`, `make_folder`, `remove`, `rename` and `set_mode`, in [files.md](files.md).
