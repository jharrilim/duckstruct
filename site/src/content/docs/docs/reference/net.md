---
title: net
description: TCP connections, TLS, Unix domain sockets, servers, and UDP sockets.
tableOfContents:
  maxHeadingLevel: 4
---

TCP connections, over TLS too, Unix domain sockets, servers that listen for them, and UDP
sockets.

```duckstruct nocheck
use net::{ connect, connect_tls, connect_unix, listen, listen_tls, listen_unix, bind, lookup, Connection, Listener, Socket, Datagram, Fd }
```

**Backends:** native only. See [Targets](../../cli/#targets). `net` is a builtin module:
`use net::...` means this one, not a `net.ds` of your own.

Like files, these are async: `await` them (see [Async](../../async/)). `sync` on a `net` call
blocks until the call is done. Their values are `Result`s, which `?` takes apart (see
[Errors](../../errors/)). An address is a string such as `"127.0.0.1:8080"`: see
[Addresses](#addresses).

```duckstruct
use net::{ connect }

with let conn = connect("example.com:80").await? {
  conn.write_text("HEAD / HTTP/1.1\r\nHost: example.com\r\nConnection: close\r\n\r\n").await?
  print(conn.read_line().await?)   // Option::Some { value: "HTTP/1.1 200 OK" }
}
```

[`with let`](../../syntax/#closing-what-you-open-with-let) closes each connection when its
block ends, also when a `?` in it gives up. For a server and a client that talk to each
other, see the guide [A TCP server and client](../../../guide/tcp-server/).

## Index

### Functions

| Name | Description |
| --- | --- |
| [`bind`](#bind) | Makes a UDP socket on `address`. |
| [`connect`](#connect) | Connects to `address` over TCP. |
| [`connect_tls`](#connect_tls) | Connects to `address` over TLS, as `connect` does over TCP. |
| [`connect_unix`](#connect_unix) | Connects to the Unix domain socket at `path`. |
| [`listen`](#listen) | Listens for TCP connections on `address`. |
| [`listen_tls`](#listen_tls) | Listens on `address` as `listen` does, with TLS on each connection. |
| [`listen_unix`](#listen_unix) | Listens on a Unix domain socket at `path`. |
| [`lookup`](#lookup) | Returns the addresses a name stands for. |

### Types

| Name | Description |
| --- | --- |
| [`Connection`](#connection) | A TCP connection, to read and write bytes both ways. |
| [`Datagram`](#datagram) | A datagram a [`Socket`](#socket) received, and where it came from. |
| [`Fd`](#fd) | A file descriptor of the program's own, to send over a Unix socket, or one received. |
| [`Listener`](#listener) | A server listening for TCP connections. |
| [`NetError`](#neterror) | What went wrong with a connection, a server or a socket. |
| [`Socket`](#socket) | A UDP socket, which sends and receives datagrams. |

## Functions

### `bind`

```duckstruct nocheck
f bind(address: string): Task<Result<Socket, NetError>>
```

Makes a UDP socket on `address`.

Port `0` asks for any free port, and [`Socket.address`](#socketaddress) says which one it got.

**Errors:** `NetError::InvalidAddress` for an address that isn't `host:port`,
`NetError::InUse` when something is already there, and `NetError::Denied` for a port it isn't
allowed (below 1024, say).

### `connect`

```duckstruct nocheck
f connect(address: string): Task<Result<Connection, NetError>>
```

Connects to `address` over TCP.

A name in `address`, such as `example.com:80`, is looked up when connecting.

**Errors:** `NetError::InvalidAddress` for an address that isn't `host:port`,
`NetError::NotFound` for a name with no addresses, `NetError::Refused` when nothing listens
there, `NetError::Unreachable` when there's no route to it, and `NetError::TimedOut` when it
takes too long.

### `connect_tls`

```duckstruct nocheck
f connect_tls(address: string): Task<Result<Connection, NetError>>
```

Connects to `address` over TLS, as `connect` does over TCP.

It connects as [`connect`](#connect) does, then agrees on keys with the server, so nobody
between can read or change what's sent. It returns the same [`Connection`](#connection).

It's for protocols other than HTTP. For an `https://` URL, use
[`http`'s `Client`](../http/#client), which uses the same TLS.

- The version is TLS 1.2 or 1.3, and TLS starts as soon as it's connected.
- The server must prove it's the host in `address`, with a certificate from an authority the
  system trusts. If it can't, the error is `NetError::Untrusted`, and nothing you write is
  sent. This can't be turned off. [`Client`](../http/#client) says where the trusted
  certificates come from, and how to trust others.
- It has no time limit for a server that connects but never answers. Give it one with
  [`within`](../time/#within): `within(5000, connect_tls(address)).await??`.
- A server that closes the connection without ending TLS returns `NetError::Insecure` when
  you read to the end, as part of what it sent may be missing.

For a server over TLS, see [`listen_tls`](#listen_tls).

**Errors:** those of [`connect`](#connect), and `NetError::Untrusted` when the server can't
prove it's the host, or `NetError::Insecure` when TLS couldn't be set up.

```duckstruct
use net::{ connect_tls }

f first_line(host: string) = with let conn = connect_tls(host + ":443").await? {
  conn.write_text("HEAD / HTTP/1.1\r\nHost: ${host}\r\nConnection: close\r\n\r\n").await?
  conn.read_line().await?
}

match first_line("example.com").await {
  Result::Ok { value } => print(value),   // Option::Some { value: "HTTP/1.1 200 OK" }
  Result::Err { error } => print(error.message()),
}
```

### `connect_unix`

```duckstruct nocheck
f connect_unix(path: string): Task<Result<Connection, NetError>>
```

Connects to the Unix domain socket at `path`.

`path` is the socket's file, such as `/run/app.sock` or `$XDG_RUNTIME_DIR/wayland-0`. On
Linux it can also be `@` and a name, for a socket in the abstract namespace, which has no
file. The [`Connection`](#connection) is the same as one over TCP. Its
[`peer`](#connectionpeer) is the path, and its [`local`](#connectionlocal) is `""`, as a
client's end has no name.

It's for talking to a program on the same machine: a local daemon or database, D-Bus,
Wayland. Only programs that can open the file can connect, so the file's permissions decide
who can.

**Errors:** `NetError::NotFound` when there's no socket at `path`, `NetError::Refused` when
there's a socket file that nothing listens on, `NetError::Denied` when its permissions don't
allow it, and `NetError::InvalidAddress` for a path that's empty or too long for a socket
(over 107 bytes on Linux and 103 on macOS).

```duckstruct
use net::{ connect_unix }

match connect_unix("/tmp/no-such.sock").await {
  Result::Ok { value } => value.close(),
  Result::Err { error } => print(error.message()),   // no such host: /tmp/no-such.sock
}
```

### `listen`

```duckstruct nocheck
f listen(address: string): Task<Result<Listener, NetError>>
```

Listens for TCP connections on `address`.

Port `0` asks for any free port, and [`Listener.address`](#listeneraddress) says which one it
got. [`Listener.accept`](#listeneraccept) waits for each connection.

**Errors:** `NetError::InvalidAddress` for an address that isn't `host:port`,
`NetError::InUse` when something already listens there, and `NetError::Denied` for a port it
isn't allowed (below 1024, say).

### `listen_tls`

```duckstruct nocheck
f listen_tls(address: string, cert: bytes, key: bytes): Task<Result<Listener, NetError>>
```

Listens on `address` as [`listen`](#listen) does, with TLS on each connection.

`cert` is the server's certificate, PEM, followed by any intermediate certificates between it
and the authority. `key` is its private key, PEM and not encrypted: RSA, or ECDSA on P-256,
P-384 or P-521, as PKCS#8 (`BEGIN PRIVATE KEY`) or the older forms (`BEGIN RSA PRIVATE KEY`,
`BEGIN EC PRIVATE KEY`). Both are checked before it listens, and that the key is the
certificate's.

[`Listener.accept`](#listeneraccept) returns a [`Connection`](#connection) as it does for
[`listen`](#listen), and what's read and written on it is the same: TLS is underneath.

- The version is TLS 1.2 or 1.3, whichever the client prefers. It offers `http/1.1` to
  clients that ask (ALPN).
- The handshake is done by the connection's first read or write, so `accept` doesn't wait for
  it, and a client that never sends one holds up no other. The read's limit covers it: a
  client that sends something other than TLS, or never finishes, fails that read.
- No client certificates are asked for.

For an HTTPS server, use [`Server.listen_tls`](../http/#serverlisten_tls), which is this
with `http` on top.

**Errors:** those of [`listen`](#listen), and `NetError::BadCertificate` when the certificate
or key can't be used.

```duckstruct nocheck
use net::{ listen_tls }
use file::{ read_bytes }

let listener = listen_tls("0.0.0.0:8443", read_bytes("cert.pem").await?, read_bytes("key.pem").await?).await?
with let conn = listener.accept().await? {
  conn.write_text("hello over TLS\n").await?
}
```

### `listen_unix`

```duckstruct nocheck
f listen_unix(path: string): Task<Result<Listener, NetError>>
```

Listens on a Unix domain socket at `path`.

It makes the socket's file at `path`. [`Listener.accept`](#listeneraccept) returns each
connection, and [`Listener.address`](#listeneraddress) returns the path. On Linux, `@` and a
name listens in the abstract namespace instead, with no file.

- **Closing it removes the file**, if it's still the one it made.
- **A file left behind** by a program that ended without closing its listener is replaced:
  when there's a socket file at `path` that nothing listens on, it's removed first. A file
  that isn't a socket, or a socket something listens on, is `NetError::InUse`.
- **Who can connect** is up to the file's permissions, which come from the program's umask.
  Put it in a folder only the right users can open to keep others out.

A [`Server`](../http/#server) serves over one with
[`listen_on`](../http/#serverlisten_on): `Server {}.get(...).listen_on(listen_unix(path).await?)`.

**Errors:** `NetError::InUse` when something is already there, `NetError::NotFound` when its
folder doesn't exist, `NetError::Denied` when the folder can't be written to, and
`NetError::InvalidAddress` as for [`connect_unix`](#connect_unix).

```duckstruct
use net::{ connect_unix, listen_unix }
use os::{ temp_dir, pid }

let path = temp_dir() + "/duckstruct-doc-${pid()}.sock"
let listener = listen_unix(path).await?
let client = connect_unix(path).await?
with let conn = listener.accept().await? {
  client.write_text("quack\n").await?
  print(conn.read_line().await?)   // Option::Some { value: "quack" }
}
client.close()
listener.close()
```

### `lookup`

```duckstruct nocheck
f lookup(host: string): Task<Result<[string], NetError>>
```

Returns the addresses a name stands for.

**Errors:** `NetError::NotFound` for a name with no addresses.

## Types

### `Connection`

```duckstruct nocheck
pub opaque struct Connection
```

A TCP connection, to read and write bytes both ways. [`connect`](#connect),
[`connect_tls`](#connect_tls) and [`Listener.accept`](#listeneraccept) return one.

A `Connection` can be passed around and copied like any value; every copy is the same
connection. Only `net` makes one, and its fields can't be read. A connection is open until
[`close()`](#connectionclose), or the end of the program, but one nothing is waiting on
doesn't keep the program running.

How its reads and writes are served is in [Reading and writing](#reading-and-writing).

#### `Connection.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the connection, at once.

It returns `false` if it was already closed.

#### `Connection.close_write`

```duckstruct nocheck
f close_write(self): Task<Result<boolean, NetError>>
```

Tells the other side nothing more is coming, while reading goes on.

#### `Connection.fd`

```duckstruct nocheck
f fd(self): Result<Fd, NetError>
```

Returns a copy of the connection's own file descriptor, to send over a Unix socket with
[`write_with_fds`](#connectionwrite_with_fds).

The copy is the program's to [close](#fdclose); the connection stays open, and so does the
socket until both are closed. See [Passing file descriptors](#passing-file-descriptors).

**Errors:** `NetError::Closed` for a closed connection.

#### `Connection::from_fd`

```duckstruct nocheck
f from_fd(fd: Fd): Result<Connection, NetError>
```

Returns a connection of the socket `fd`, which it takes over.

It's for a socket received with [`take_fds`](#connectiontake_fds): another program's
connection, handed over. Reading and writing it are as for any `Connection`.

**Errors:** `NetError::Failed`, with `ENOTSOCK` when `fd` isn't a socket (or isn't open) and
`ENOTSTREAM` when it's one for datagrams.

#### `Connection.local`

```duckstruct nocheck
f local(self): string
```

Returns the address at this end of the connection, or `""` once it's closed.

#### `Connection.peer`

```duckstruct nocheck
f peer(self): string
```

Returns the address at the other end of the connection, or `""` once it's closed.

#### `Connection.read`

```duckstruct nocheck
f read(self): Task<Result<Option<bytes>, NetError>>
```

Reads what has arrived, or `None` once the other side has finished sending.

What it returns is at least a byte, and at most 64 KiB.

#### `Connection.read_exact`

```duckstruct nocheck
f read_exact(self, n: number): Task<Result<bytes, NetError>>
```

Reads the next `n` bytes.

**Errors:** `NetError::Closed` if the other side finishes first.

#### `Connection.read_line`

```duckstruct nocheck
f read_line(self): Task<Result<Option<string>, NetError>>
```

Reads the text up to the next `\n`, or `None` at the end.

The line is returned without its `\n`, or its `\r\n`. A last line with no `\n` is still a
line.

**Errors:** `NetError::NotText` when the line isn't UTF-8, with the byte where it stops being
text.

#### `Connection.read_to_end`

```duckstruct nocheck
f read_to_end(self): Task<Result<bytes, NetError>>
```

Reads everything until the other side finishes sending.

#### `Connection.take_fds`

```duckstruct nocheck
f take_fds(self): [Fd]
```

Returns the file descriptors that have come over a Unix socket with what's been read, in the
order they came.

Each is returned once, and is then the program's: close it, or pass it to
[`Connection::from_fd`](#connectionfrom_fd) or [`File::from_fd`](../file/#filefrom_fd). Those
that are never taken are closed with the connection.

They arrive with bytes, and reading those bytes is what brings them in: read what was sent
with them, then take them.

#### `Connection.write`

```duckstruct nocheck
f write(self, data: bytes): Task<Result<number, NetError>>
```

Writes bytes, and returns how many, once the system has all of them.

#### `Connection.write_text`

```duckstruct nocheck
f write_text(self, text: string): Task<Result<number, NetError>>
```

Writes text as UTF-8, and returns how many bytes, once the system has all of them.

#### `Connection.write_with_fds`

```duckstruct nocheck
f write_with_fds(self, data: bytes, fds: [Fd]): Task<Result<number, NetError>>
```

Writes `data` with copies of `fds`, over a Unix socket: the other side takes them with
[`take_fds`](#connectiontake_fds) once it has read `data`, or the first byte of it.

`fds` stay the program's own, to close once it's written. Up to 64 go with one write.

**Errors:** `NetError::Failed` with `ENOTUNIX` on a connection that isn't over a Unix
socket, `EINVAL` when there are file descriptors and `data` is empty (they need a byte to
go with), `EBADF` for one that isn't open, and `ETOOMANYREFS` for more than 64.

```duckstruct
use net::{ connect_unix, listen_unix, Connection }
use os::{ temp_dir, pid }

let path = temp_dir() + "/duckstruct-doc-fds-${pid()}.sock"
let listener = listen_unix(path).await?
let client = connect_unix(path).await?
let server = listener.accept().await?

// Another connection, handed over through the first.
let other = connect_unix(path).await?
let other_server = listener.accept().await?
let fd = other.fd()?
client.write_with_fds("take this".to_bytes(), [fd]).await?
fd.close()

server.read_exact(9).await?
let passed = Connection::from_fd(server.take_fds()[0])?
passed.write_text("hello\n").await?
print(other_server.read_line().await?)   // Option::Some { value: "hello" }
listener.close()
```

### `Datagram`

```duckstruct nocheck
pub struct Datagram {
  data: bytes,    // what was sent
  from: string,   // the address it came from, to answer to
}
```

A datagram a [`Socket`](#socket) received, and where it came from.

### `Fd`

```duckstruct nocheck
pub opaque struct Fd
```

A file descriptor of the program's own, to send over a Unix socket, or one received.

[`Connection.fd`](#connectionfd) and [`File.fd`](../file/#filefd) make one, a copy of
theirs, and [`Connection.take_fds`](#connectiontake_fds) returns those received. Each is the
program's to [close](#fdclose), or to pass to [`Connection::from_fd`](#connectionfrom_fd) or
[`File::from_fd`](../file/#filefrom_fd), which take it over. See
[Passing file descriptors](#passing-file-descriptors).

#### `Fd.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the file descriptor. It returns `false` if it wasn't open.

#### `Fd.number`

```duckstruct nocheck
f number(self): number
```

Returns its number in this process, which is of use only to say which it is.

### `Listener`

```duckstruct nocheck
pub opaque struct Listener
```

A server listening for TCP connections. [`listen`](#listen) returns one.

It's the one thing with a socket that [threads](../thread/#what-a-thread-can-use) can share: a thread's function can capture it, and
accept from it beside the others. Each connection goes to one of them, and is that thread's.

#### `Listener.accept`

```duckstruct nocheck
f accept(self): Task<Result<Connection, NetError>>
```

Waits for the next connection, and returns it.

**Errors:** `NetError::Closed` when the listener is closed while it waits.

#### `Listener.address`

```duckstruct nocheck
f address(self): string
```

Returns the address it listens on, with the port it got.

#### `Listener.close`

```duckstruct nocheck
f close(self): boolean
```

Stops listening: a waiting [`accept`](#listeneraccept) returns `NetError::Closed`, on every thread that has the listener.

It returns `false` if it was already closed.

### `NetError`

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
  BadCertificate { address: string, problem: string },  // listen_tls can't use them
  Failed { address: string, code: string },  // anything else, with the system's name for it
}
```

What went wrong with a connection, a server or a socket. When something goes wrong, the
`Result` is an `Err` holding a `NetError`.

A program that uses `net` has `NetError` without importing it. It implements
[`Error`](../prelude/#error), so `?` at the top level stops the program with a message such
as `connection refused by 127.0.0.1:9`. Its `message()`s are:

| Variant | `message()` |
| --- | --- |
| `InvalidAddress` | `not an address: ` and the address |
| `NotFound` | `no such host: ` and the host |
| `Refused` | `connection refused by ` and the address |
| `Unreachable` | `can't reach ` and the address |
| `TimedOut` | `timed out waiting for ` and the address |
| `Reset` | `connection reset by ` and the address |
| `InUse` | `address already in use: ` and the address |
| `Denied` | `not allowed to use ` and the address |
| `Closed` | `the socket is closed` |
| `NotText` | `not UTF-8 text, from byte ` and `at` |
| `Untrusted` | `can't trust `, the host, `: ` and the reason |
| `Insecure` | `no secure connection to `, the address, `: ` and the problem |
| `BadCertificate` | `can't serve TLS on `, the address, `: ` and the problem |
| `Failed` | `network error `, the code, ` with ` and the address |

### `Socket`

```duckstruct nocheck
pub opaque struct Socket
```

A UDP socket, which sends and receives datagrams. [`bind`](#bind) makes one.

Datagrams are messages that arrive whole or not at all, from and to any address, with no
connection. Nothing promises a datagram arrives, or arrives once, or in order: a protocol on
UDP says what to do about that. Datagrams that arrive while nothing receives are kept by the
system, up to its own limit.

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

#### `Socket.address`

```duckstruct nocheck
f address(self): string
```

Returns the address it's bound to, with the port it got.

#### `Socket.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the socket: a waiting [`receive`](#socketreceive) returns `NetError::Closed`.

It returns `false` if it was already closed.

#### `Socket.receive`

```duckstruct nocheck
f receive(self): Task<Result<Datagram, NetError>>
```

Waits for the next datagram, of up to 64 KiB, and returns it.

#### `Socket.send_to`

```duckstruct nocheck
f send_to(self, data: bytes, address: string): Task<Result<number, NetError>>
```

Sends `data` to `address` as one datagram, and returns how many bytes, once sent.

A name in `address` is looked up, and its first address of the socket's kind (IPv6 or not)
used.

## Notes

### Addresses

An address is a string: `"127.0.0.1:8080"`, `"[::1]:8080"` (IPv6, in brackets), or
`"example.com:80"`, whose name is looked up when connecting. The port is a whole number from
0 to 65535. Port `0` in [`listen`](#listen) or [`bind`](#bind) asks for any free port, and
`address()` says which one it got.

A Unix domain socket's address is its path, given to [`connect_unix`](#connect_unix) and
[`listen_unix`](#listen_unix), or `@` and a name for one in Linux's abstract namespace.

### Passing file descriptors

A Unix socket can carry open file descriptors from one program to another, as well as bytes:
a file, a pipe, or a connection, which the other program then uses as its own. It's how a
server hands a connection to a worker, or a program gives another a file it can't open itself.

- The sender makes an [`Fd`](#fd) of what it has ([`Connection.fd`](#connectionfd),
  [`File.fd`](../file/#filefd)) and sends it with bytes:
  [`write_with_fds`](#connectionwrite_with_fds).
- The receiver reads the bytes, then takes the descriptors that came with them,
  [`take_fds`](#connectiontake_fds), and makes them a connection or a file again
  ([`Connection::from_fd`](#connectionfrom_fd), [`File::from_fd`](../file/#filefrom_fd)).
- What arrives is a new descriptor of the same open file or socket: both programs have one,
  and a file's cursor is shared between them. Each closes its own.

### Reading and writing

A connection keeps the bytes that have arrived and no read has taken, so reads can be
mixed: a header line with [`read_line`](#connectionread_line), then a body of a known length
with [`read_exact`](#connectionread_exact). Reads on one connection are served in the order
they started, and so are writes. Bytes are only read from the system while a read waits for
them, so a program that reads slowly doesn't fill its memory with what it hasn't read.

## See also

- [A TCP server and client](../../../guide/tcp-server/): a server that answers each line,
  and a client that talks to it.
- [`http`](../http/): HTTP clients and servers, over `net`.
- [`websocket`](../websocket/): connections that stay open, with messages both ways.
- [`time::within`](../time/#within): a time limit for anything that waits.
