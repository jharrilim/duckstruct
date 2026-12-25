# The `net` module: TCP and UDP

Status: planned. Phase 2 of [async.md](async.md). Needs `bytes` ([bytes.md](bytes.md))
first, and opaque handle types (below).

## Goal

Programs can open TCP connections, serve them, and send UDP datagrams, on both backends,
with the same results and errors. Modelled on Rust's `std::net`, in the shape the `file`
module already has: async functions giving tasks of `Result`s, and `sync` for the
blocking form where the backend has one.

HTTP, TLS and WebSockets are later modules built on this one (see "Later", and
[websocket.md](websocket.md) for the last).

## The model at a glance

```duckstruct nocheck
use net::{ connect, listen, Connection }

// A client
f fetch(host: string): Task<Result<string, NetError>> {
  let conn = await connect("${host}:80")?
  await conn.write_text("GET / HTTP/1.0\r\nHost: ${host}\r\n\r\n")?
  let reply = await conn.read_to_end()?
  conn.close()
  reply.to_text_lossy()
}

// A server: each connection is served while the next is accepted
f serve(conn: Connection) {
  let line = await conn.read_line()?
  match line {
    Option::Some { value } => await conn.write_text("you said: ${value}\n")?,
    Option::None => 0,
  }
  conn.close()
}
let server = await listen("127.0.0.1:8080")?
print("listening on ${server.address()}")
while true {
  let conn = await server.accept()?
  let _ = serve(conn)        // fire-and-forget: the loop goes on to the next accept
}
```

## The API

### Addresses

An address is a string, `"host:port"`, as Rust's `ToSocketAddrs` takes:

- `"example.com:80"`: a name, looked up when connecting (the first address that
  connects is used, as Rust and Node do).
- `"127.0.0.1:8080"`, `"[::1]:8080"`: IPv4 and IPv6, with brackets around IPv6.
- Port `0` in `listen` or `bind` asks the system for a free port; `address()` says which
  it got. Tests rely on this.

A malformed address is `NetError::InvalidAddress`. Structured `IpAddr`/`SocketAddr`
types can come later; strings are what every caller has.

`lookup(host): Task<Result<[string], NetError>>` gives a name's addresses, for programs
that want to choose.

### TCP connections

`connect(address): Task<Result<Connection, NetError>>` opens a connection.

| Method | Gives |
|---|---|
| `conn.read()` | `Task<Result<Option<bytes>, NetError>>`: what has arrived (at least one byte, up to 64 KiB), or `None` once the other side has finished sending |
| `conn.read_exact(n)` | The next `n` bytes; `NetError::Closed` if the other side finishes first |
| `conn.read_line()` | `Option<string>`: the text up to the next `\n` (without it, or a `\r\n`), or `None` at the end. A last line with no `\n` is still a line. Not UTF-8 is `NetError::NotText` |
| `conn.read_to_end()` | `bytes`: everything until the other side finishes |
| `conn.write(data: bytes)` | `number`: once all of it is handed to the system, how many bytes |
| `conn.write_text(text: string)` | The same, for text as UTF-8 |
| `conn.close_write()` | Tells the other side nothing more is coming (a half-close), keeping reading open |
| `conn.close()` | Closes it. Not a task: it happens at once. Closing twice does nothing |
| `conn.peer()`, `conn.local()` | The addresses at each end, as strings |

Every method but `close`, `peer` and `local` gives a `Task<Result<..., NetError>>`.

- **Reads keep what they didn't use.** A connection holds the bytes that have arrived
  and no read has taken yet, so mixing `read_line` and `read_exact` (a header line, then
  a body of known length) works. This is what Rust's `BufReader` does, built in.
- **Reads and writes wait their turn.** Two reads on one connection at once are served
  in the order they started, as are two writes; a read and a write go at the same time.
- **A write finishes when the system has the data**, not when the other side has it, as
  in every socket API.

### TCP servers

`listen(address): Task<Result<Listener, NetError>>` starts listening.

| Method | Gives |
|---|---|
| `server.accept()` | `Task<Result<Connection, NetError>>`: the next connection |
| `server.address()` | The address it listens on, with the real port when `0` was asked for |
| `server.close()` | Stops listening; a waiting `accept` gives `NetError::Closed` |

### UDP

`bind(address): Task<Result<Socket, NetError>>` opens a UDP socket.

| Method | Gives |
|---|---|
| `socket.send_to(data: bytes, address)` | `number`: bytes sent |
| `socket.receive()` | `{ data: bytes, from: string }`: the next datagram (up to 64 KiB) and who sent it |
| `socket.address()` | Its own address |
| `socket.close()` | Closes it |

### Errors

```duckstruct nocheck
pub enum NetError {
  InvalidAddress { address: string },
  NotFound { host: string },        // a name with no addresses (ENOTFOUND, EAI_NONAME)
  Refused { address: string },      // ECONNREFUSED
  Unreachable { address: string },  // ENETUNREACH, EHOSTUNREACH
  TimedOut { address: string },     // ETIMEDOUT (the system's own connect timeout, or `http`'s)
  Reset { address: string },        // ECONNRESET, EPIPE: the other side went away
  InUse { address: string },        // EADDRINUSE
  Denied { address: string },       // EACCES, EPERM: a port below 1024, say
  Closed,                           // used after close(), or finished early in read_exact
  NotText { at: number },           // read_line on bytes that aren't UTF-8
  // For connections over TLS, which `http` makes (https.md).
  Untrusted { host: string, reason: string },
  Insecure { address: string, problem: string },
  Failed { address: string, code: string },  // anything else, with the system's name
}
```

It implements `Error`, so `message()` reads like `connection refused by
127.0.0.1:9`, and programs using `net` get it in their prelude, as `FileError` is.

## Handles: values that stand for something open

A `Connection` is a value like any other: it can be passed around, put in arrays and
objects, and copied, and every copy is the same connection. What changes is the
connection itself, outside the program, as a file changes when written.

- **Opaque types.** `Connection`, `Listener` and `Socket` are declared by the `net`
  module as opaque types: only the module's own code makes them, and outside it they
  have no fields to read or set, so a program can't make one up. Each holds a handle
  number into the runtime's table of open sockets. This is new: stdlib modules gain an
  `opaque` struct declaration (not available to programs yet), which the checker
  enforces where the module's code ends.

  Built (step 1): `pub opaque struct Connection { handle: number }`, where `opaque` is a
  word only right before `struct`. Outside the declaring module's code, a struct
  literal of it is `type::opaque` ("a `Connection` can't be made here"), and so is
  reading a field, directly or through a pattern ("a `Connection`'s fields can't be read
  here"); its module's trait methods (`c.read()`) are fine. JSON has no form for it.
  Passing it around, `==`, `is` and annotations work as for any struct. The checker
  knows whose code it's in from the linked module each expression was lowered from, so
  a module function inlined into a program's call still reads its own fields. `opaque`
  in a program or one of its modules is `type::opaque_outside_std`: HIR records it
  unless it's lowering a standard library module.
- **Closing is explicit.** `close()` closes, and anything still open is closed when the
  program ends. On LLVM, reference counting could close a connection when its last
  copy goes, but JavaScript has nothing that does that dependably, and the two would
  differ in when a socket closes. A scope that closes what's opened in it is the
  general answer, and comes with async's phase 3 scopes.
- **Using a closed handle** is `NetError::Closed`.
- **An idle connection doesn't keep the program running.** As now, the program ends when
  every task has finished: a pending `read` or `accept` is a task, so a server keeps
  running, but a client that holds a connection it isn't using doesn't hang at the end.
  (Node: `unref()` a socket while nothing waits on it.)

## `sync`

`sync connect(...)` and the rest block until done on LLVM, as file reads do. Node has no
blocking sockets, so on JavaScript `sync` on a `net` call is a compile error naming the
call, as async.md planned for exactly this case. The registry's per-backend
`BackendSet` gains a blocking flag for that.

## Backends

### JavaScript (Node)

- `net.connect`/`net.createServer` and `dgram` for UDP; `dns.promises.lookup`.
- Each connection keeps a buffer of arrived bytes and a queue of waiting reads, filled by
  `'data'`, ended by `'end'`. Reads are served from the buffer, so `read_line` and
  `read_exact` don't lose data between them. `pause()` when the buffer passes 1 MiB and
  nothing is reading, `resume()` when a read takes from it, so a slow reader can't run
  out of memory.
- Errors map from Node's `code` (`ECONNREFUSED`, ...), as `file` does.
- `Uint8Array`s (bytes.md) go to and from `Buffer` without copying where Node allows.

### LLVM

- **Sockets are non-blocking**, and the scheduler waits on them with `poll()` when no
  coroutine is ready, alongside the file helper thread. The helper thread now signals
  finished jobs by writing a byte to a pipe that `poll()` also watches, instead of a
  condition variable, so one wait covers both.
- **It asks about the sockets only when it needs to.** With results to give already (a value from a channel,
  say) those go first, for up to 16 turns in a row, unless a limit has passed. A request to
  `examples/vector-db` goes through two channels, and took 8 `poll()`s. **A write is tried straight away**,
  if none is waiting on that socket, as there's nearly always room. Together they took a server with 8
  connections from 3,500 requests a second to 4,700.
- **`poll()`, not `epoll`/`kqueue`**: it's the same on Linux and macOS, simple, and fast
  enough for the tens of connections a program here will have. Its cost grows with the
  number of sockets, so `epoll`/`kqueue` can replace it behind the same functions when
  that matters. libuv would do all of this but is a large new dependency.
- **The handle table** holds each socket's descriptor, its read buffer, and its queues
  of waiting reads and writes (each a task to finish). A handle's number is its index;
  closed slots are reused, with a generation count so an old handle can't reach a new
  socket.
- **Connecting**: `connect()` gives `EINPROGRESS`; wait for writable, then read the
  outcome with `getsockopt(SO_ERROR)`.
- **Name lookups** (`getaddrinfo`) block, and no system offers a portable way to wait on
  them, so they run on the file helper thread, as libuv does.
- **`SIGPIPE`** is ignored at startup, so writing to a closed connection is
  `NetError::Reset`, not the end of the program.
- **Blocking forms** for `sync` call the same functions with blocking sockets.

### The playground

Browsers can't open sockets, so `net` doesn't run in the playground: a program that uses
it stops at once with a message saying so. (The plan was an in-memory loopback, so a
program's `listen` and `connect` to its own addresses would work there; that was dropped
as too much code for the browser alone. `net` is for programs that run on a machine.) The
docs' examples are still checked, on Node, by `docs_examples`.

## Tests

- Program tests that start a server on `127.0.0.1:0` and connect to it from the same
  program, so nothing depends on the internet or a fixed port: echo, lines, `read_exact`
  after `read_line`, half-close, refused connections, `InUse`, UDP round trips, and many
  connections at once. Both backends, the memory snapshot at `live=0`, and no handles
  left open at the end (the memory report gains an open-handle count).
- Error snapshots for `sync` on JavaScript and for making a `Connection` by hand.

## Steps

0. **`bytes`** (bytes.md).
1. **Opaque types in stdlib modules.** Done. (The handle table moved to step 3, which
   is the first to use it.)
2. **The LLVM scheduler waits with `poll()`**, the file helper signalling through a pipe.
   No new features: the file tests must pass unchanged. Done: `ds_io_wait` polls the
   pipe's read end, reads what's in it, then takes the done list. The helper lists a job
   before writing its byte, so none is missed; a byte whose job an earlier wait already
   took only means one more wait. `async_files_many` keeps 100 jobs in flight.
3. **TCP client**: the handle table in both runtimes; `connect`, `lookup`, the reads
   and writes, `close_write`, `close`, `peer`, `local`, `NetError`; JavaScript and
   LLVM.
4. **TCP server**: `listen`, `accept`, `address`, `close`.

   Steps 3 and 4 were done together, so each is tested against the other. Done; see
   "What steps 3 and 4 built" below.
5. **UDP**: `bind`, `send_to`, `receive`. Done:
   - `receive` gives a `Datagram`, a plain (not opaque) struct `{ data, from }`.
   - `send_to` looks a name up in the module (`lookup`'s leaf, which takes an address
     at once) and sends to its first address of the socket's kind, so the send leaves
     take only addresses.
   - The leaves' outcome field `code` became `text`: a failure's code, or a datagram's
     sender.
   - Node can't pause a UDP socket, so its runtime keeps up to 1024 datagrams that
     arrive while nothing receives, and drops the rest, as a system does when its
     buffer is full. LLVM's reads a datagram only for a waiting receive, so the system
     keeps them.
   - `NetError::Closed`'s message is "the socket is closed", for all three kinds.
6. **Docs**: a reference page for `net`. Done, with steps 3 to 5. The playground's
   loopback was dropped (see "The playground"): it says `net` can't run there instead.

Each step is a commit (or a few) with its tests and docs.

## What steps 3 and 4 built

- **The module is duckstruct** (`crates/std/src/net.rs`): it takes addresses apart,
  turns failures into `NetError`s, and makes `Connection`s and `Listener`s. Below it,
  each backend implements the leaves (`__net_connect`, `__net_read`, ...). Every leaf
  that waits gives `Task<{ ok, n, data, text }>`: `n` is a handle, a count of bytes, or 1
  for the end of what the other side sends; `data` is bytes read (a lookup's addresses,
  a line each); `text` is Node's name for the failure, or `CLOSED` (called `code` until
  step 5, which uses it for a datagram's sender too). Both backends give the
  same codes, so the module's one mapping makes the same errors on each.
- **One read leaf with a mode** (some, exactly `n`, a line, to the end), so each runtime
  serves reads from its buffer the same way.
- **An opaque type's own module's traits come with it.** `conn.read()` works with only
  `connect` imported: a method from a trait of the module that declares an opaque type,
  implemented for that type, needs no `use` (the traits themselves aren't `pub`).
- **JavaScript**: a runtime file (`net.js`), with the handle table, buffers and read
  queues. A socket is paused whenever no read waits, rather than past 1 MiB, which is
  simpler and holds back a fast sender just the same; and `ref`'d only while something
  waits on it.
- **`sync` on JavaScript fails when the program runs**, with a message, not at compile
  time: the checker doesn't know which backend it's checking for. Making it a compile
  error is left for when the registry's `BackendSet` learns about blocking.
- **LLVM's socket runtime is C** (`crates/codegen/src/llvm/net.c`), compiled and linked
  in with programs that use `net`, where the rest of the runtime is generated IR. The
  system's headers give each platform's errno values, `struct sockaddr` layouts and flags,
  which IR would have to spell out per platform; C runtimes are also what most compilers
  use. The boundary is narrow: C calls back `ds_net_finish` to finish a task and
  `ds_net_block` to make a string or bytes, both generated, and only from
  `ds_net_wait`, which the scheduler calls, so no task finishes inside a leaf's call.
- **The scheduler's one wait**: with sockets, `ds_io_wait` calls `ds_net_wait(fd)`, which
  `poll()`s the sockets with work and the file helper's pipe together, finishes socket
  tasks, and says whether the pipe can be read. The scheduler keeps waiting while
  `ds_net_pending()` (tasks the C runtime holds) isn't 0.
- **Handles** are a slot's index plus 1, plus 65536 times the slot's generation.
- **Name lookups run on a thread of the net runtime's own**, not the file helper, with
  its own pipe. Addresses (`127.0.0.1`) aren't looked up at all.
- **Blocking forms on LLVM** await the same tasks, running the scheduler, as `sync` does
  for files, rather than using blocking sockets.
- **Not done**: the memory report's open-handle count. (The playground's loopback was
  dropped.)

## Later

- **Timeouts and cancelling.** Built since, as `time`'s `within(ms, task)`
  ([cancelling.md](cancelling.md)), so `net` needs none of its own. What was planned here:
  async's phase 3 brings `first([...])`, which gives the
  first task to finish and cancels the rest: with a `sleep(ms)` task, that's a timeout on
  any operation (`first([conn.read(), sleep(5000)])`), so `net` needs no timeout
  options of its own. (`http` didn't wait for it: see "Timeouts" in http.md.) Until then the system's own connect timeout applies.
- **`http`**, a module on `net` and `bytes`: a client first, then a server.
- **`tls`**: Node's `tls` on JavaScript; on LLVM it needs a TLS library (OpenSSL, or
  rustls through a C interface), a new dependency to decide on then.
- **Unix domain sockets**. Built since, for
  [jharrilim/duckstruct#38](https://github.com/jharrilim/duckstruct/issues/38): `connect_unix(path)`
  and `listen_unix(path)`, functions of their own rather than a `unix:` prefix on `connect`'s
  address, since a path isn't a `host:port` and their errors differ. A listener replaces a
  socket file nothing listens on (as one left by a program that crashed), and removes its
  file when it's closed, if it's still the one it made. `@name` is Linux's abstract
  namespace. Passing file descriptors (`SCM_RIGHTS`), which Wayland needs, came after:
  `net::Fd`, an owned descriptor; `Connection.write_with_fds(data, fds)`, sending them with
  the first of the bytes (`sendmsg`); and `Connection.take_fds()`, those that came with what's
  been read, kept by every read of a Unix socket (`recvmsg`) until taken, and closed with the
  connection if never taken. An `Fd` comes from `Connection.fd()` and `File.fd()`, copies
  (`F_DUPFD_CLOEXEC`), so what's sent is always the program's own to close; and goes back
  into use with `Connection::from_fd` and `File::from_fd`, which take it over. Descriptors are
  passed as numbers between `net.ds` and `net.c`, never as handles, so a received one can be
  a file, a pipe or a socket alike.
- **Socket options** (`TCP_NODELAY`, keep-alive) as methods when a program needs them.

## Decisions

- **Bytes first**: a socket carries bytes, chunks split characters, and protocols count
  bytes. Text methods (`read_line`, `write_text`) sit on top.
- **Addresses as strings**, like Rust's `ToSocketAddrs`.
- **Buffered reads built in**, so line and length reads mix.
- **Explicit `close()`**, closing what's left at exit, rather than closing on the last
  reference, which only LLVM could do.
- **`poll()` in the scheduler** rather than `epoll`/`kqueue` or libuv.
- **No `sync` on JavaScript**: Node can't block on a socket. (For now an error when the
  program runs, not when it compiles.)
- **A C runtime for sockets on LLVM**, linked in only when `net` is used.
- **No `net` in the playground**: a page can't open sockets, and a loopback written for
  the browser alone isn't worth its code.
