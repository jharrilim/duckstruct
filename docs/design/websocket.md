# The `websocket` module

Status: built, natively and for the browser. Built on [net.md](net.md), [https.md](https.md) and
[cancelling.md](cancelling.md).

## Goal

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

A WebSocket carries whole messages both ways over one connection, which starts as an HTTP
request. Chat services, price feeds and games use them, and browsers have them built in.

**In:** a client, natively first, then in the browser with the same API.
**Out, for now:** servers and compression. See "Later".

## Why a module

The first Discord bot in duckstruct needed one, and wrote its own over `net`: 145 lines, and
more in its main loop. It works for Discord, but shows what each program would get wrong:

- It masks frames with zeros, and doesn't check the server's answer to its key. RFC 6455
  doesn't allow either.
- Pings, closing, and messages sent in several frames were left to the program's own loop.
- Nothing limits how large a message can be.
- Its first version put a 15 second limit on connecting that went on applying to every read
  after it. A test without TLS didn't notice.

## What you'd write

| Expression | Gives |
|---|---|
| `connect(url)` | a `Task<Result<WebSocket, WebSocketError>>` |
| `ws.send(text)` | a `Task<Result<number, WebSocketError>>`: sends a text message |
| `ws.send_bytes(data)` | the same, for a binary message |
| `ws.receive()` | a `Task<Result<Message, WebSocketError>>`: the next message |
| `ws.finish(code, reason)` | a `Task<boolean>`: closes it politely, and says whether the other side closed it too |
| `ws.protocol()` | the subprotocol the server picked, or `""` |
| `ws.close()` | closes it at once: a `boolean`, as for a `Connection` |

`connect` also takes these, by name:

| Parameter | Default | What it is |
|---|---|---|
| `protocols: [string]` | `[]` | subprotocols to offer |
| `timeout: number` | `30000` | how long connecting may take, up to the server's answer; `0` is no limit. It ends there: nothing after has a limit |
| `max_message: number` | `16777216` | the most bytes a message may have; `0` is no limit |

`finish` takes `code = 1000` and `reason = ""`. A code that can't be sent, or a reason over 123
bytes, stops the program.

```duckstruct nocheck
enum Message {
  Text { text: string },
  Binary { data: bytes },
  Closed { code: number, reason: string },   // the other side is done; nothing comes after
}

enum WebSocketError {
  InvalidUrl { url: string },
  Refused { url: string, problem: string },     // it answered, but not with a WebSocket
  Network { error: NetError },                  // couldn't connect or trust it, timed out
  BadMessage { url: string, problem: string },  // broke the protocol, or sent too much
  Dropped { url: string },                      // the connection ended without a `Closed`
  Finished { url: string },                     // used after it was closed
}
```

`WebSocketError` implements `Error`, and is in the prelude of programs that use the module,
as `HttpError` is.

### A loop that also does something else

A read that runs out of time loses nothing, so one loop can wait for messages and send
something regularly. This is the Discord bot's, which has to send a heartbeat:

```duckstruct nocheck
match within(s.beat_at - now(), ws.receive()).await {
  Result::Ok { value } => match value? {
    Message::Text { text } => on_event(s, text),
    Message::Binary { data } => s,
    Message::Closed { code, reason } => over(s, "${code} ${reason}"),
  },
  Result::Err { error } => beat(ws, s).await?,
}
```

## Decisions

| | Chosen | Instead of |
|---|---|---|
| **The end** | `Message::Closed`, with its code and reason | an `Option`, with `None` for the end |
| **A dropped connection** | an error, `Dropped` | `Closed` with the code 1006, as browsers give |
| **Half a message** | kept by the runtime, in the connection | kept by the program |
| **Pings** | answered inside `receive` | given to the program, or answered in the background |
| **Random numbers** | hidden, in the runtime | a public `random` module first |
| **The browser** | the same API, over its own `WebSocket` | native only, for good |

### 1. `receive` gives a `Message`, and closing is one

With an `Option`, the end would be `None`, as it is for `read`. But why it ended matters:
Discord's 4004 means a bad token, so stop, and 4000 means connect again. The code would then
have to be asked for separately, and it would be easy not to. As a variant, `match` makes
every program say what it does when it ends.

A connection that just stops is an error instead, since messages may be missing. Browsers
make up a code for that, 1006, which a server can't send.

Receiving again after a `Closed` is `Finished`.

### 2. The runtime puts messages together

`within(ms, ws.receive())` has to be safe to give up on at any point, with half a frame read
or with two frames of three. Values in duckstruct don't change, so a `WebSocket` can't hold
what has arrived so far, and a task that's cancelled can't hand it to anyone.

`net.c` has solved this once, for lines: what arrives stays in the connection's buffer until
a read can have all of what it asked for, and cancelling takes only the read off its queue.
So a message is another kind of read there, beside `LINE` and `EXACT`:

- `MESSAGE` is served when the buffer starts with a whole frame. Until then, nothing is
  taken from it.
- A frame with more to follow is moved to a second buffer on the connection, unmasked, and
  the read goes on waiting. The last one gives the whole message.
- Pings, pongs and closes can come between those frames. Each is given at once, and leaves
  the second buffer alone.
- What it gives is what every read gives: `n` is the kind of frame, and `data` its bytes.
- `max_message` is checked when a frame's header arrives, before its bytes do.

### 3. `receive` answers pings

`receive` is a loop in duckstruct over that read. A ping is answered and a pong is skipped,
and it goes on to the next. The pong is written with `let _ =`, so that giving up on
`receive` doesn't take back an answer already queued. If one is still waiting when the next is
due, only the newer goes, as the RFC allows: a server can't fill the queue with pings.

So pings are answered only while the program is receiving. Nothing is read from the system
otherwise, which is what stops a fast server from filling a slow program's memory
([net.md](net.md)). A program that only sends should have a task that receives.

Two `receive`s at once each get whole messages, but which gets which isn't promised.

### 4. Closing

- **`finish(code, reason)`** is the polite way. It sends a close frame, reads until the other
  side sends one, dropping any messages before it, and then closes the connection. It waits
  five seconds at most. It gives a `boolean`, as by then there's nothing to do about a failure.
- **When the other side closes first,** `receive` answers with a close frame, closes the
  connection, and gives `Closed`. One without a code has the code 1005, as the RFC says.
- **`close()`** is for `with let`, so it can't wait. It sends a close frame if the system
  takes it at once and no write is half sent, and closes the connection.
- **After a broken rule,** it sends 1002, 1007 (text that isn't UTF-8) or 1009 (too large),
  closes, and gives `BadMessage`.

### 5. Cancelling a `send`

As for `write`: one that hasn't started is taken back, and the connection is as it was. One
that has been partly sent can't be, so the connection can't be used again and later uses are
`Finished`. Over TLS that's true of any write at the front of the queue, as `net.c` can't
tell how much TLS has taken.

A message is one write, so a cancelled `send` never leaves half a message for the other side
to wait for.

### 6. Connecting doesn't leak

`connect` opens a connection, asks for a WebSocket over it, and gives it away. If it's
cancelled or refused between the first and the last, the connection must be closed, and if
not, it must not be. `with let` only does the first.

`http`'s client has the same problem, and gets round it with `__keep`, which gives the
connection up for another request, so closing it after does nothing. This needs the same
without the idle pool: a leaf, `__net_ws_open(handle, side)`, which gives a new handle for the
same connection and makes the old one a closed one. It also says which side of it this is, and
lifts the limit on time, so nothing can come between the three:

```duckstruct nocheck
with let conn = __asked(__open(to, timeout).await, url)? {
  ...
  WebSocket { handle: __ws_open(conn, 1), url, protocol, max_message }
}
```

`timeout` is the runtime's own deadline on the connection, which is lifted once the server
has answered. The test for that waits longer than the timeout, over TLS.

### 7. Random numbers, SHA-1 and base64 stay hidden

- **Random numbers.** Every frame a client sends is masked with four bytes that can't be
  guessed, and the request has a key of sixteen. They come from `getentropy`, which macOS
  and Linux both have. Asking it for four bytes took 0.2 µs on Linux in Docker and 0.6 µs on
  an M-series Mac, so it's asked for 256 at a time.
- **Masking** is done in C as the frame is written. Duckstruct has no XOR, and a byte at a
  time would be slow without it.
- **SHA-1 and base64** check the server's answer to the key. Mbed TLS has both, but it's
  only linked into programs that use TLS, and a `ws://` one shouldn't need it. They're
  about 80 lines of C.

A public `random` module is worth having, with a design of its own: whether it can be
seeded, and what it gives in the browser. Nothing here should decide that by accident.

Built after: the `random` module ([random.md](random.md)), unseeded and over
`crypto.getRandomValues` in the browser. Its native leaves use `getentropy` as this does;
the runtime's own masking bytes still come from `websocket.c`.

### 8. The name `connect`

`net` has a `connect` too, and a `use` can't rename what it brings in, so a file can't use
both. `open` would be worse, as `sqlite` has one, and a program with a database and a
WebSocket is likelier than one with a WebSocket and a bare socket. The bot was one, until
`time::now` replaced its clock.

## How it works, natively

| Piece | Where |
|---|---|
| URL, request and answer | duckstruct, with `http`'s own `__parse_url`, header checks and header reading |
| Frames, masking, SHA-1, base64, random bytes | `websocket.c`: functions on buffers, which know nothing of sockets |
| The `MESSAGE` read, and the second buffer | `net.c`, under `DS_WEBSOCKET` |
| Writing a frame | `__net_ws_write(handle, kind, data)`: makes the frame, and queues it as one write |
| Closing | `__net_ws_end(handle, data)`: sends what the system takes at once, and closes |
| Linking | `Needs::websocket`, set when the program can reach one of these, as `tls` is |

A server must not mask its frames, and must drop a client that doesn't mask. Which side of
the connection this is goes in the slot from the start, so that servers need no second
version of this.

Rules a frame must keep, each with a test:

- The three reserved bits are 0, as no extension was asked for. The kind is one the RFC has.
- Control frames have at most 125 bytes, and come in one piece.
- A continuation follows something to continue, and nothing else starts before that's done.
- A 64-bit length doesn't have its top bit set. (Longer lengths than needed are allowed.)
- Text is UTF-8, checked when the message is whole.

## How it works, in the browser

A page can't open sockets, but it has `WebSocket`. So this would be the first module that
talks to the network and works on both backends. What differs:

| | Natively | In the browser |
|---|---|---|
| Why connecting failed | `Network` or `Refused`, with the reason | always `Refused`: the browser doesn't tell a page |
| `max_message` | stops before reading it | checked once it has arrived |
| A program that receives slowly | the server waits | messages pile up in memory |
| `finish(code)` | any code a program may send | 1000, or 3000 to 4999 |
| `sync` | works | stops the program: nothing could arrive. (A compile error would need to know everything a call can reach) |

**Two sources for one module.** The native one uses `http` and `net`, and a module that uses
one that's native only is refused on JavaScript, as it should be. So `ModuleDescriptor` has
an optional `js_source`, and `load_stdlib_module` is told the backend. What both declare (the
types, the trait, and `connect`'s parameters) is written once and is part of each, so they
can't differ.

The JavaScript one is a few lines over leaves in `js/websocket.js`, which keeps a queue of
what has arrived and a queue of `receive`s waiting. Those are tasks `within` can take back,
made as `sleep`'s are (`Tasks.leaf`).

## Tests

- **`websocket.c`'s functions**, with the RFC's own examples: the frames in its section 5.7,
  and the key `dGhlIHNhbXBsZSBub25jZQ==`, whose answer is `s3pPLMBiTxaQ9kYGzzhZRbK+xOo=`.
- **Against a server** that sends raw bytes (`tests/tls/server.py`, with Python's own
  library): each rule above broken, messages in pieces with pings between them, frames cut
  at every byte, lengths of 125, 126, 65535 and 65536, a server that hangs up, one that
  never answers, one that answers 404, and one with the wrong answer to the key.
- **Giving up:** `within` on `receive` at each of those cuts, then the whole message still
  arriving. `within` on `connect` at each step, with no connection left open.
- **Over TLS**, held for longer than `timeout`.
- **Memory:** `live=0` for all of them, and a size that stays flat after hundreds of
  connections, as `tls_frees_its_connections` does.
- **Autobahn's test suite**, once by hand and not in the repo: several hundred cases that
  WebSocket libraries are commonly held to (It
  passed all 517, natively: 216 of them are for compression, which isn't offered.)
- **In the browser:** the same programs with Node, which has `WebSocket` too, and the
  playground by hand.

## Steps

Each is a branch with its tests and docs, and is useful without the next.

1. **The runtime:** `websocket.c`, the `MESSAGE` read, and the leaves.
2. **The module, natively:** `connect` and the methods, with the reference page. Then the
   Discord bot moves to it, dropping its `websocket.ds` and the half of its loop that deals
   with frames. If that isn't simpler to read, the API is wrong.
3. **The browser:** a source for each backend, and `js/websocket.js`.

## Later

- **Servers**, from `http`: a handler that answers a request by turning it into a WebSocket.
  It needs a way for a handler to keep its connection, which `http` doesn't have.
- **Compression** (`permessage-deflate`). Servers must work without it.
- **Sending pings**, to find out that a quiet connection is dead. `within` on `receive` does
  that when the other side sends something regularly, as Discord does. Browsers can't.
- **Headers of the program's own**, once something needs one: see "Decided".

## Found on the way

- **`within` could lose what had just arrived.** If its time was up in the same turn as a read
  finished, the read's bytes went with the task. That was true of any `net` connection, not
  only this, and a connection just made was left open. Now it gives up only when no result is on
  its way ([cancelling.md](cancelling.md)).
- **Node's own `WebSocket`** refuses a server that answers `Connection: keep-alive, Upgrade`,
  which the RFC allows, and throws when one picks a protocol nobody offered. Browsers don't.

## Decided

1. **`connect` takes no headers, for now.** Some services want a token in one. A browser can't
   send any, so there it would have to be an error, and only when the program runs. Discord
   needs none, and adding a parameter with a default later breaks nothing.
2. **`finish` waits five seconds.** It isn't a parameter, as `within` can make it shorter.
