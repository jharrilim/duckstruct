---
title: websocket
description: Connections that stay open, with messages both ways, to chat services, feeds and games.
tableOfContents:
  maxHeadingLevel: 4
---

Connecting to a WebSocket: one connection that stays open, on which either side sends a
message whenever it has one. It's for connecting to a server, and doesn't write one.

```duckstruct nocheck
use websocket::{ connect, Message, WebSocket }
```

**Backends:** both: in a native program, and in a web page, where a page is told less and
can do less (see [In a web page](#in-a-web-page)). Its functions are async: `await` them (see
[Async](../../async/)). Their values are `Result`s, which `?` takes apart (see
[Errors](../../errors/)).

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

## Index

### Functions

| Name | Description |
| --- | --- |
| [`connect`](#connect) | Connects to the WebSocket at `url`. |

### Types

| Name | Description |
| --- | --- |
| [`Message`](#message) | A message [`WebSocket.receive`](#websocketreceive) returns. |
| [`WebSocket`](#websocket) | A connection to a WebSocket, open to send and receive messages. |
| [`WebSocketError`](#websocketerror) | What went wrong with a WebSocket. |

## Functions

### `connect`

```duckstruct nocheck
f connect(
  url: string,
  protocols: [string] = [],
  timeout: number = 30000,
  max_message: number = 16777216,
): Task<Result<WebSocket, WebSocketError>>
```

Connects to the WebSocket at `url`.

The URL starts with `ws://`, or `wss://` for a connection over TLS, which is checked as
[`net`'s](../net/#connect_tls) are. It also takes these, by name:

| Parameter | Default | What it is |
|---|---|---|
| `protocols: [string]` | `[]` | subprotocols to offer, best first; the server may pick one |
| `timeout: number` | `30000` | how many milliseconds connecting may take, in all; `0` is no limit. Once connected, nothing has one |
| `max_message: number` | `16777216` | the most bytes a message may have (16 MB); `0` is no limit |

Use [`with let`](../../syntax/#closing-what-you-open-with-let), so the connection is closed
however the block ends.

**Errors:** `WebSocketError::InvalidUrl` for a URL that isn't `ws://` or `wss://`,
`WebSocketError::Network` when it couldn't connect or took too long, and
`WebSocketError::Refused` when it answered, but not with a WebSocket.

## Types

### `Message`

```duckstruct nocheck
pub enum Message {
  Text { text: string },
  Binary { data: bytes },
  Closed { code: number, reason: string },
}
```

A message [`WebSocket.receive`](#websocketreceive) returns.

A message is always whole: one sent in pieces is put together first. `Closed` is the last
one. Its code says why: 1000 is the usual, 1005 means none was given, and 4000 to 4999 are a
service's own.

### `WebSocket`

```duckstruct nocheck
pub opaque struct WebSocket
```

A connection to a WebSocket, open to send and receive messages. [`connect`](#connect) returns
one.

#### `WebSocket.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the connection, at once.

It returns `false` if it was already closed. It doesn't wait, which is why `with let` can use
it. It still tells the other side, if that can go out at once. See [Closing](#closing).

#### `WebSocket.finish`

```duckstruct nocheck
f finish(self, code: number = 1000, reason: string = ""): Task<boolean>
```

Closes the connection politely, and waits for the other side to close it too.

It tells the other side, waits up to five seconds for it to close too, and then closes the
connection. It returns `true` if the other side did. Messages that arrive meanwhile are
dropped, so receive those you want first. See [Closing](#closing).

**Stops the program** when `code` isn't 1000 or a code from 3000 to 4999 (a native program
may also use the others in the standard, 1001 to 1003 and 1007 to 1014), or when `reason` has
more than 123 bytes.

#### `WebSocket.protocol`

```duckstruct nocheck
f protocol(self): string
```

Returns the subprotocol the server picked, or `""`.

#### `WebSocket.receive`

```duckstruct nocheck
f receive(self): Task<Result<Message, WebSocketError>>
```

Waits for the next message, and returns it.

- **A message is always whole.** One sent in pieces is put together first.
- **`Closed` is the last one.** Receiving after it is an error, `Finished`.
- **A connection that just stops** is an error, `Dropped`, as there may have been more.
- **Pings are answered for you**, natively while the program is receiving. So a native
  program that only sends should have a task that receives too, or the server may take it
  for gone.

Giving up on `receive` with [`within`](../time/#within) loses nothing, even in the middle of
a message. So one loop can wait for messages and also send something regularly: see
[A WebSocket client](../../../guide/websocket-client/#3-sending-while-waiting).

**Errors:** `WebSocketError::Finished` after `Closed`, `WebSocketError::Dropped` when the
connection just stops, and `WebSocketError::BadMessage` when the other side breaks the rules
or sends a message over `max_message`.

#### `WebSocket.send`

```duckstruct nocheck
f send(self, text: string): Task<Result<number, WebSocketError>>
```

Sends a text message, and returns its length in bytes.

#### `WebSocket.send_bytes`

```duckstruct nocheck
f send_bytes(self, data: bytes): Task<Result<number, WebSocketError>>
```

Sends a binary message, and returns its length in bytes.

### `WebSocketError`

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

What went wrong with a WebSocket. After any but `InvalidUrl` the connection is of no more
use: connect again.

It's in the prelude of programs that use the module, and implements
[`Error`](../prelude/#error). Its `message()`s are:

| Variant | `message()` |
| --- | --- |
| `InvalidUrl` | `not a ws:// or wss:// URL: ` and the URL |
| `Refused` | `no WebSocket at `, the URL, `: ` and the problem |
| `Network` | the [`NetError`](../net/#neterror)'s message |
| `BadMessage` | `bad message from `, the URL, `: ` and the problem |
| `Dropped` | `the connection to `, the URL, and ` ended without being closed` |
| `Finished` | `the WebSocket to `, the URL, and ` is closed` |

## Notes

### Closing

- **[`finish`](#websocketfinish)** is the polite way. It tells the other side, waits up to
  five seconds for it to close too, and then closes the connection. It returns `true` if the
  other side did. Messages that arrive meanwhile are dropped, so receive those you want
  first.
- **[`close`](#websocketclose)** doesn't wait, which is why `with let` can use it. It still
  tells the other side, if that can go out at once.
- **When the other side closes first**, it's answered for you, and
  [`receive`](#websocketreceive) returns `Closed`.
- **`finish` takes** 1000 or a code from 3000 to 4999. A native program may also use the
  others in the standard (1001 to 1003, 1007 to 1014). A reason has at most 123 bytes.
  Anything else stops the program.

### In a web page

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

### What it doesn't do

- **Extensions**, such as compression. Servers have to work without them.
- **Headers of your own** on the request, which a page can't send either.
- **Servers.**

`net` has a `connect` too, so a file can't `use` both.

## See also

- [A WebSocket client](../../../guide/websocket-client/): receiving messages, sending one
  regularly while waiting, and closing politely.
- [`net`](../net/): TCP connections and TLS, which a native WebSocket runs over.
- [`time::within`](../time/#within): giving up on waiting.
