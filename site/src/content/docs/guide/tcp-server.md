---
title: A TCP server and client
description: A server that answers each line it's sent in capitals, and a client that talks to it, in one program, with the net module.
---

This guide builds a small TCP server that answers each line it's sent with the same line in
capitals, and a client that talks to it, both in one program. It uses the
[`net`](../../docs/reference/net/) module, and assumes a project made with `ds init`, as in
the [Quickstart](../quickstart/).

`net` needs a native program, so build it with LLVM: in `duckstruct.toml`, set

```toml
[target]
backend = "llvm"
link = true
name = "shout"
```

(see [Targets](../../docs/cli/#targets)).

## 1) Listening

[`listen`](../../docs/reference/net/#listen) starts a server on an address. Port `0` asks for
any free port, and [`address()`](../../docs/reference/net/#listeneraddress) says which one it
got, so the client can find it:

```duckstruct nocheck
use net::{ connect, listen, Listener }

let server = listen("127.0.0.1:0").await?
```

## 2) Answering a connection

[`accept()`](../../docs/reference/net/#listeneraccept) waits for the next connection. The
server reads it a line at a time with
[`read_line()`](../../docs/reference/net/#connectionread_line), which returns
`Option::None` once the client has finished sending, and writes each line back in capitals.
It answers at most 100 lines, and counts them:

```duckstruct nocheck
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
```

[`with let`](../../docs/syntax/#closing-what-you-open-with-let) closes the connection when
its block ends, also when a `?` in it gives up.

Calling `serve` starts it, and returns a task to await later, so the program can go on to be
the client meanwhile:

```duckstruct nocheck
let served = serve(server)
```

## 3) Connecting to it

The client [`connect`](../../docs/reference/net/#connect)s to the server's address, and
writes two lines. Then [`close_write()`](../../docs/reference/net/#connectionclose_write)
tells the server nothing more is coming, while the client goes on reading, so the server's
`read_line` returns `None` once it has answered both.
[`read_to_end()`](../../docs/reference/net/#connectionread_to_end) reads all it answered,
until it closes the connection:

```duckstruct nocheck
with let conn = connect(server.address()).await? {
  conn.write_text("hello\nworld\n").await?
  conn.close_write().await?
  print(conn.read_to_end().await?.to_text_lossy())   // HELLO, WORLD, a line each
}
```

## 4) Finishing

Awaiting `served` waits for the server to finish answering, and `?` stops the program if it
failed. Then [`close()`](../../docs/reference/net/#listenerclose) stops listening:

```duckstruct nocheck
served.await?
server.close()
```

## The whole program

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

Run it with `ds run`.

## Next steps

- Every function and method of the module, and UDP sockets, are in the
  [`net` reference](../../docs/reference/net/)
- For HTTP, use the [`http`](../../docs/reference/http/) module, as in
  [Building a JSON API](../json-api/)
- How `await` and tasks work is in [Async](../../docs/async/)
