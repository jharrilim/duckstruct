---
title: net
description: TCP connections and servers, and UDP sockets.
---

```duckstruct nocheck
use net::{ connect, listen, bind, lookup, Connection, Listener, Socket, Datagram }
```

`net` is a builtin module: `use net::...` means this one, not a `net.ds` of your own.
It needs a native build: see [Targets](../../cli/#targets).

| Function | Gives |
|---|---|
| `connect(address: string)` | a `Task<Result<Connection, NetError>>`: a connection to `address` |
| `listen(address: string)` | a `Task<Result<Listener, NetError>>`: a server listening on `address` |
| `bind(address: string)` | a `Task<Result<Socket, NetError>>`: a UDP socket on `address` |
| `lookup(host: string)` | a `Task<Result<[string], NetError>>`: the addresses a name stands for |

An address is a string: `"127.0.0.1:8080"`, `"[::1]:8080"` (IPv6, in brackets), or
`"example.com:80"`, whose name is looked up when connecting. Port `0` in `listen` or `bind`
asks for any free port, and `address()` says which one it got.

Like files, these are async: `await` them (see [Async](../../async/)). Their values are
`Result`s, which `?` takes apart (see [Errors](../../errors/)).

```duckstruct
use net::{ connect, listen, Listener }

// Answers one connection: each line back in capitals, until the client is done.
f serve(server: Listener) = with let conn = server.accept().await? {
  for _ in 0..100 |0| |n, i| match conn.read_line().await? {
    Option::Some { value } => {
      conn.write_text(value.to_uppercase() + "\n").await?
      n + 1
    },
    Option::None => n,
  }
}

let server = listen("127.0.0.1:0").await?
let served = serve(server)

with let conn = connect(server.address()).await? {
  conn.write_text("hello\nworld\n").await?
  conn.close_write().await?
  print(conn.read_to_end().await?.to_text_lossy())   // HELLO, WORLD, a line each
}
served.await?
server.close()
```

[`with let`](../../syntax/#closing-what-you-open-with-let) closes each connection when its
block ends, also when a `?` in it gives up.

## `Connection`

| Method | Gives |
|---|---|
| `read()` | a `Task<Result<Option<bytes>, NetError>>`: what has arrived (at least a byte, at most 64 KiB), or `None` once the other side has finished sending |
| `read_exact(n: number)` | the next `n` bytes; `NetError::Closed` if the other side finishes first |
| `read_line()` | an `Option<string>`: the text up to the next `\n` (without it, or a `\r\n`), or `None` at the end. A last line with no `\n` is still a line |
| `read_to_end()` | `bytes`: everything until the other side finishes sending |
| `write(data: bytes)` | a `number`: how many bytes, once the system has all of them |
| `write_text(text: string)` | the same, for text as UTF-8 |
| `close_write()` | tells the other side nothing more is coming, while reading goes on |
| `close()` | closes it, at once: a `boolean`, `false` if it was already closed |
| `peer()`, `local()` | the address at the other end, and at this one (`""` once closed) |

Every method but `close`, `peer` and `local` gives a `Task<Result<..., NetError>>`.

A connection keeps the bytes that have arrived and no read has taken, so reads can be
mixed: a header line with `read_line`, then a body of a known length with `read_exact`.
Reads on one connection are served in the order they started, and so are writes. Bytes
are only read from the system while a read waits for them, so a program that reads
slowly doesn't fill its memory with what it hasn't read.

A `Connection` can be passed around and copied like any value; every copy is the same
connection. Only `net` makes one, and its fields can't be read. A connection is open until
`close()`, or the end of the program, but one nothing is waiting on doesn't keep the
program running.

## `Listener`

| Method | Gives |
|---|---|
| `accept()` | a `Task<Result<Connection, NetError>>`: the next connection |
| `address()` | the address it listens on, with the port it got |
| `close()` | stops listening: a waiting `accept` gives `NetError::Closed` |

## `Socket`

A UDP socket sends and receives datagrams: messages that arrive whole or not at all, from
and to any address, with no connection.

| Method | Gives |
|---|---|
| `send_to(data: bytes, address: string)` | a `Task<Result<number, NetError>>`: how many bytes, once sent. A name in `address` is looked up, and its first address of the socket's kind (IPv6 or not) used |
| `receive()` | a `Task<Result<Datagram, NetError>>`: the next datagram (up to 64 KiB) |
| `address()` | the address it's bound to, with the port it got |
| `close()` | closes it: a waiting `receive` gives `NetError::Closed` |

A `Datagram` is `{ data: bytes, from: string }`: what was sent, and the address it came
from, to answer to.

```duckstruct
use net::{ bind }

let server = bind("127.0.0.1:0").await?
let client = bind("127.0.0.1:0").await?

client.send_to(b"ping", server.address()).await?
let ping = server.receive().await?
server.send_to(b"pong", ping.from).await?
print(client.receive().await?.data.to_text_lossy())   // pong
client.close()
server.close()
```

Nothing promises a datagram arrives, or arrives once, or in order: a protocol on UDP
says what to do about that. Datagrams that arrive while nothing receives are kept by
the system, up to its own limit.

## `NetError`

When something goes wrong, the `Result` is an `Err` holding a `NetError`:

```duckstruct nocheck
enum NetError {
  InvalidAddress { address: string },  // not "host:port"
  NotFound { host: string },           // a name with no addresses
  Refused { address: string },         // nothing listens there
  Unreachable { address: string },     // no route to it
  TimedOut { address: string },        // it took too long to connect
  Reset { address: string },           // the other side went away
  InUse { address: string },           // something already listens there
  Denied { address: string },          // not allowed (a port below 1024, say)
  Closed,                              // it's closed, or the connection ended too soon
  NotText { at: number },              // read_line on bytes that aren't UTF-8, from byte `at`
  Untrusted { host: string, reason: string },     // TLS: it couldn't prove it's that host
  Insecure { address: string, problem: string },  // TLS couldn't be set up, or went wrong
  Failed { address: string, code: string },  // anything else, with the system's name for it
}
```

A program that uses `net` has `NetError` without importing it. It implements
[`Error`](../prelude/#error), so `?` at the top level stops the program with a message
such as `connection refused by 127.0.0.1:9`.

`sync` on a `net` call blocks until the call is done.
