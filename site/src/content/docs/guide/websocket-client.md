---
title: A WebSocket client
description: A client for a chat service over a WebSocket, that receives messages, sends one regularly while it waits, and closes politely.
---

This guide builds a client for a chat service over a WebSocket: it connects, prints the
messages it's sent, says it's still there every 30 seconds while it waits, and closes
politely when it's done. It uses the [`websocket`](../../docs/reference/websocket/) module,
and [`time`](../../docs/reference/time/) for the waiting. It works the same in a native
program and in a web page.

## 1) Connecting

[`connect`](../../docs/reference/websocket/#connect) takes a `ws://` or `wss://` URL, and, by
name, the subprotocols to offer. Open it in a
[`with let`](../../docs/syntax/#closing-what-you-open-with-let), so the connection is closed
however the block ends:

```duckstruct nocheck
use websocket::{ connect, Message }
use time::{ now, within }

with let ws = connect("wss://example.com/chat", protocols=["chat.v1"]).await? {
  ws.send("hello").await?
  // ...
}
```

[`send`](../../docs/reference/websocket/#websocketsend) sends a text message.

## 2) Receiving

[`receive`](../../docs/reference/websocket/#websocketreceive) waits for the next message,
which is always whole. The simplest client receives in a loop until the server closes the
connection, which is the last message:

```duckstruct nocheck
while true {
  match ws.receive().await? {
    Message::Text { text } => print(text),
    Message::Binary { data } => print("${data.length()} bytes"),
    Message::Closed { code, reason } => { print("closed: ${code} ${reason}"); break },
  }
}
```

## 3) Sending while waiting

Giving up on `receive` with [`within`](../../docs/reference/time/#within) loses nothing,
even in the middle of a message. So one loop can wait for messages and also send something
regularly. Here it waits until the next beat is due, and when it is, sends `still here`:

```duckstruct nocheck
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

A native program answers the server's pings only while it's receiving, so a program that
only sends should have a task that receives too, or the server may take it for gone.

## 4) Closing politely

When the server closes first, `receive` returns `Closed`, and there's nothing left to do. When
the client is the one leaving,
[`finish`](../../docs/reference/websocket/#websocketfinish) tells the server, waits up to five
seconds for it to close too, and returns whether it did. Messages that arrive meanwhile are
dropped, so receive those you want first:

```duckstruct nocheck
let answered = ws.finish(reason="done").await
```

## The whole program

The client leaves when it's sent `bye`, and the loop keeps whether the server closed first,
so it knows whether to `finish`:

```duckstruct nocheck
use websocket::{ connect, Message }
use time::{ now, within }

with let ws = connect("wss://example.com/chat", protocols=["chat.v1"]).await? {
  ws.send("hello").await?

  let start = { over: false, closed: false, beat_at: now() + 30000 }
  let end = while !s.over |start| |s| {
    if now() >= s.beat_at {
      ws.send("still here").await?
      { over: false, closed: false, beat_at: now() + 30000 }
    } else {
      match within(s.beat_at - now(), ws.receive()).await {
        Result::Ok { value } => match value? {
          Message::Text { text } => {
            print(text)
            if text == "bye" { { over: true, closed: false, beat_at: s.beat_at } } else { s }
          },
          Message::Binary { data } => s,
          Message::Closed { code, reason } => { over: true, closed: true, beat_at: s.beat_at },
        },
        Result::Err { error } => s,
      }
    }
  }

  if !end.closed {
    let answered = ws.finish(reason="done").await
    print(if answered { "closed politely" } else { "closed without an answer" })
  }
}
```

## Next steps

- Every method, error and limit of the module, and what's different in a web page, are in
  the [`websocket` reference](../../docs/reference/websocket/)
- How `await`, tasks and `within` work is in [Async](../../docs/async/)
