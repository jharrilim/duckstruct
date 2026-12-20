---
title: Streaming over HTTP
description: Sending a response's body a piece at a time, as plain text or server-sent events, and reading one in a client as it comes.
---

Most responses are made whole and then sent. Some can't wait for that: a long job's
progress, a model's answer as it's generated, or a feed of events that stays open. This guide
sends a body a piece at a time from a server built with the [`http`](../../docs/reference/http/)
module, then reads one in a [`Client`](../../docs/reference/http/#client) as it arrives.

A server is a native program: build it with LLVM (see [Targets](../../docs/cli/#targets)).

## 1) Sending progress

[`stream`](../../docs/reference/http/#stream) returns a response whose body a function of
yours, `write`, sends. It's given a [`Sender`](../../docs/reference/http/#sender), whose
`send` sends a piece to the client at once:

```duckstruct
use http::{ Server, Sender, Request, stream }
use net::{ listen }
use time::{ sleep }

let listener = listen("127.0.0.1:0").await?
let serving = Server {}
  .get("/progress", f(req: Request) = stream(200, "text/plain", f(out: Sender) =
    for step in 1..4 |0| |sent| {
      out.send("step ${step} of 3\n").await?
      sleep(100).await
      sent + 1
    }))
  .listen_on(listener)
listener.close()
```

`write` starts as soon as `stream` is called, and what it sends waits until the status and
headers have gone. It has to return a value: here, how many steps it sent. If the client
goes, `write` is cancelled at its next `await`, so work done only for that client stops with
it. The rules are in
[Streaming a response](../../docs/reference/http/#streaming-a-response).

## 2) Sending events

A browser's `EventSource` reads
[server-sent events](https://html.spec.whatwg.org/multipage/server-sent-events.html), each
with its data and, if you like, a type and an id.
[`events`](../../docs/reference/http/#events) is a stream of them, sent with
[`event`](../../docs/reference/http/#senderevent):

```duckstruct
use http::{ Server, Sender, Event, Request, events }
use net::{ listen }
use time::{ sleep }

let listener = listen("127.0.0.1:0").await?
let serving = Server {}
  .get("/ticks", f(req: Request) = events(f(out: Sender) =
    for n in 1..4 |0| |sent| {
      out.event(Event { data: "tick ${n}", event: "tick", id: "${n}" }).await?
      sleep(1000).await
      sent + 1
    }))
  .listen_on(listener)
listener.close()
```

A feed that stays open for long may go quiet, and something between the server and the
browser may close a connection that's quiet. A comment, which a browser passes over, now and
then keeps it open: `out.send(": ping\n\n")`.

A server stops a handler that takes longer than its `handler` timeout, and a stream counts
toward it, so a stream that stays open needs a server whose `handler` is 0, as it is unless
you set it (see [`Timeouts`](../../docs/reference/http/#timeouts)).

## 3) Reading as it comes

A client's [`get`](../../docs/reference/http/#clientget) waits for the whole body.
[`open`](../../docs/reference/http/#clientopen) returns the response as soon as its status
and headers have come, as a [`ResponseStream`](../../docs/reference/http/#responsestream),
whose body is read a piece, a line or an event at a time. Here a client reads the progress
from step 1 a line at a time:

```duckstruct
use http::{ Server, Client, Sender, Request, stream }
use net::{ listen }

let listener = listen("127.0.0.1:0").await?
let serving = Server {}
  .get("/progress", f(req: Request) = stream(200, "text/plain", f(out: Sender) =
    for step in 1..4 |0| |sent| {
      out.send("step ${step} of 3\n").await?
      sent + 1
    }))
  .listen_on(listener)

let client = Client { base: "http://" + listener.address() }
let lines = with let res = (client.open("GET", "/progress").await?) {
  while true |0| |n| {
    match res.read_line().await? {
      Option::Some { value } => {
        print(value)
        n + 1
      },
      Option::None => break n,
    }
  }
}
// step 1 of 3
// step 2 of 3
// step 3 of 3
print(lines)   // 3
listener.close()
```

And here one reads events, joining their data as they come:

```duckstruct
use http::{ Server, Client, Sender, Event, Request, events }
use net::{ listen }

let listener = listen("127.0.0.1:0").await?
let serving = Server {}
  .get("/words", f(req: Request) = events(f(out: Sender) =
    for word in ["streamed", "a", "word", "at", "a", "time"] |0| |sent| {
      out.event(Event { data: word }).await?
      sent + 1
    }))
  .listen_on(listener)

let client = Client { base: "http://" + listener.address() }
let said = with let res = (client.open("GET", "/words").await?) {
  print(res.status)   // 200
  while true |""| |text| {
    match res.next_event().await? {
      Option::Some { value } => if text == "" { value.data } else { text + " " + value.data },
      Option::None => break text,
    }
  }
}
print(said)   // streamed a word at a time
listener.close()
```

The connection is the response's own, and `with let` closes it when the block ends. The
client's `timeout` is only for getting the status and headers: to give up on a body that
takes too long, put the reading in a [`time::within`](../../docs/reference/time/#within).

## Next steps

- Every method of `Sender` and `ResponseStream` is in the
  [`http` reference](../../docs/reference/http/).
- How cancelling works, and what it closes, is in
  [`time`](../../docs/reference/time/#what-cancelling-does).
