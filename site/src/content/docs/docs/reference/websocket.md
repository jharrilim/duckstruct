---
title: websocket
description: Connections that stay open, with messages both ways, to chat services, feeds and games.
---

The `websocket` module connects to a WebSocket: one connection that stays open, on which
either side sends a message whenever it has one. It works with both backends, in a native
program and in a web page. It's for connecting to a server, and doesn't write one.

```duckstruct nocheck
use websocket::{ connect, Message }

with let ws = connect("wss://example.com/feed").await? {
  ws.send("hello").await?
  while true {
    match ws.receive().await? {
      Message::Text { text } => print(text),
      Message::Binary { data } => print("${data.length()} bytes"),
      Message::Closed { code, reason } => { print("closed: ${code} ${reason}"); break },
    }
  }
}
```

## `connect`

`connect(url)` gives a `Task<Result<WebSocket, WebSocketError>>`. The URL starts with
`ws://`, or `wss://` for a connection over TLS, which is checked as
[`net`'s](../net/#connecting-over-tls) are. It also takes these, by name:

| Parameter | Default | What it is |
|---|---|---|
| `protocols: [string]` | `[]` | subprotocols to offer, best first; the server may pick one |
| `timeout: number` | `30000` | how many milliseconds connecting may take, in all; `0` is no limit. Once connected, nothing has one |
| `max_message: number` | `16777216` | the most bytes a message may have (16 MB); `0` is no limit |

Use [`with let`](../../syntax/#closing-what-you-open-with-let), so the connection is closed
however the block ends.

## `WebSocket`

| Method | Gives |
|---|---|
| `receive()` | a `Task<Result<Message, WebSocketError>>`: the next message |
| `send(text: string)` | a `Task<Result<number, WebSocketError>>`: sends a text message, and gives its length in bytes |
| `send_bytes(data: bytes)` | the same, for a binary message |
| `finish(code: number = 1000, reason: string = "")` | a `Task<boolean>`: closes it, and waits for the other side to |
| `protocol()` | the subprotocol the server picked, or `""` |
| `close()` | closes it, at once: a `boolean`, `false` if it was already closed |

### Receiving

```duckstruct nocheck
enum Message {
  Text { text: string },
  Binary { data: bytes },
  Closed { code: number, reason: string },
}
```

- **A message is always whole.** One sent in pieces is put together first.
- **`Closed` is the last one.** The code says why: 1000 is the usual, 1005 means none was
  given, and 4000 to 4999 are a service's own. Receiving after it is an error, `Finished`.
- **A connection that just stops** is an error, `Dropped`, as there may have been more.
- **Pings are answered for you**, natively while the program is receiving. So a native
  program that only sends should have a task that receives too, or the server may take it
  for gone.

### Doing something else meanwhile

Giving up on `receive` with [`within`](../time/#within) loses nothing, even in the middle of
a message. So one loop can wait for messages and also send something regularly:

```duckstruct nocheck
use time::{ now, within }

let start = { over: false, beat_at: now() + 30000 }
let end = while !s.over |start| |s| {
  if now() >= s.beat_at {
    ws.send("still here").await?
    { over: false, beat_at: now() + 30000 }
  } else {
    match within(s.beat_at - now(), ws.receive()).await {
      Result::Ok { value } => match value? {
        Message::Text { text } => { print(text); s },
        Message::Binary { data } => s,
        Message::Closed { code, reason } => { over: true, beat_at: s.beat_at },
      },
      Result::Err { error } => s,
    }
  }
}
```

### Closing

- **`finish`** is the polite way. It tells the other side, waits up to five seconds for it to
  close too, and then closes the connection. It gives `true` if the other side did. Messages
  that arrive meanwhile are dropped, so receive those you want first.
- **`close`** doesn't wait, which is why `with let` can use it. It still tells the other side,
  if that can go out at once.
- **When the other side closes first**, it's answered for you, and `receive` gives `Closed`.
- **`finish` takes** 1000 or a code from 3000 to 4999. A native program may also use the others
  in the standard (1001 to 1003, 1007 to 1014). A reason has at most 123 bytes. Anything else
  stops the program.

## `WebSocketError`

It's in the prelude of programs that use the module, and implements `Error`.

```duckstruct nocheck
enum WebSocketError {
  InvalidUrl { url: string },
  Refused { url: string, problem: string },     // it answered, but not with a WebSocket
  Network { error: NetError },                  // couldn't connect, or it took too long
  BadMessage { url: string, problem: string },  // it broke the rules, or sent too much
  Dropped { url: string },                      // the connection ended without being closed
  Finished { url: string },                     // used after it was closed
}
```

After any but `InvalidUrl` the connection is of no more use: connect again.

## In a web page

The same program works, over the browser's own `WebSocket`. A page is told less, and can do
less:

| | Native program | Web page |
|---|---|---|
| Connecting fails | `Network` or `Refused`, with the reason | `Refused`, without one: only the browser's console says why. (Taking too long is `Network` on both) |
| The server breaks the rules | `BadMessage` | `Dropped`, but for a message that's too large |
| A message over `max_message` | refused before it's read | refused once it has arrived |
| A program that receives slowly | the server has to wait | messages wait in memory |
| `send` finishes | once the system has taken it | at once; the browser keeps it until it's sent |
| [`sync`](../../async/#running-async-code-blocking-with-sync) | works | stops the program with an error: nothing could arrive while it blocks |

In Node, a program goes on running for as long as it has one open, where a native program ends
when its own code does. So close it there too.

## What it doesn't do

- **Extensions**, such as compression. Servers have to work without them.
- **Headers of your own** on the request, which a page can't send either.
- **Servers.**

`net` has a `connect` too, so a file can't `use` both.
