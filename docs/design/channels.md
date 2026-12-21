# Channels, and cancelling a task

Status: built, on both backends (issue #31).

## Goal

Two tasks can't pass each other a value today. Values don't change, so there's nothing for
one to write and the other to read later, and a task can only be stopped by `within`, when
its time is up. A server handling a chat needs both: one request starts a turn and another
streams its events to the browser, a third answers a question the turn waits on, and a fourth
stops it.

```duckstruct nocheck
use task::{ cancel, channel }

let events: Channel<Event> = channel()
let turn = run_turn(events)        // sends events, then closes the channel
match events.recv().await {        // Option::Some { value }, or Option::None once closed
  Option::Some { value } => stream(value),
  Option::None => done(),
}
cancel(turn).await                 // the Stop button
```

## What you'd write

| | What it does |
|---|---|
| `channel()` | a new channel, of what's said where it's kept (`let ch: Channel<Event> = ...`) |
| `ch.send(v)` | puts `v` at the back; `false` if the channel's closed |
| `ch.recv()` | a task: the value at the front, or `Option::None` once closed and empty |
| `ch.close()` | nothing more can be sent; `false` if it was closed already |
| `ch.length()` | how many values are waiting |
| `cancel(task)` | cancels `task`; ends once it has stopped: `true`, or `false` if it had ended |

`channel` and `cancel` are in `task`, beside `race`. `Channel<T>` is built in, like `Map`.

## Decisions

### 1. One value, not a mailbox on each task

Erlang gives every process a mailbox: `send(pid, msg)` and a `receive` that reads the
current one's. That needs no new type, but here:

- **It would have no type.** `Task<T>` says what a task gives, not what it takes, and a
  `receive()` of the module's couldn't say either, so a sender couldn't be checked against
  its receiver. Erlang doesn't check types.
- **Which task is "this one" isn't written.** A function with an `await` in it is a task of
  its own, which is inferred. A `receive()` in a helper would read the helper's mailbox.
- **Answering needs a place to answer.** A `/confirm` request needs the turn's mailbox, and
  the turn the request's. A channel is a value: it goes in a registry, in a struct, or in a
  request (`Ask { n, answer: Channel<number> }`), and a stream that reconnects takes over the
  same one.

So a channel is a mailbox that's a value of its own, typed by what it carries.

### 2. No `Shared<T>`

The issue asks for shared state too (a registry of running chats, a stop flag). A mutable
cell would make the language's values change. A channel doesn't: what changes is what's in
it, kept by the runtime, as a socket's unread bytes are by `net.c`. Values are copied in and
out as they are anywhere else. The rest is built with channels: a registry is a task that
owns a `Map` and answers requests over one; a stop flag is a message, or `cancel`.

### 3. `send` never waits

A channel holds as many values as are sent. That's what the issue's uses want (events a
browser takes as they come, an answer to a question), and `send` returns at once, as a
`boolean`, rather than a task. A bounded channel, whose `send` waits while it's full, could
come later.

### 4. Each value goes to one `recv`

Several tasks can wait on one channel. Each value goes to the one that has waited longest;
closing wakes them all. A `recv` that's cancelled takes nothing.

### 5. What it carries is said where it's made

`channel()` returns a `Channel<_>`: it can't know. Its type comes from where it goes: a
`let`'s type, a struct's field, a parameter. A `let` without one is an error, as nothing
could say:

```text
error[type::channel]: `replies` doesn't say what its channel carries
  = help: say it where it's kept: `let replies: Channel<string> = channel()`
```

Natively, what a channel carries decides how big a value is in it and how to free one.

### 6. A wait doesn't keep the program running

The program ends when every task has finished, but a task waiting on a channel waits for
another task to send. When none is left that could, the program ends, as JavaScript's does.
Go reports "all goroutines are asleep" instead; that needs knowing every task, which would
cost on each one.

### 7. `cancel` returns once the task has stopped

`cancel(t)` is `within(0, t)` without the value: the task stops at its `await`, closes what
its `with let`s opened, cancels what it started, and then `cancel` returns, as `within` does.
It returns `true`, or `false` when `t` had ended: with its value, or cancelled already. It
never waits for `t`'s value, which would cancel the caller if `t` was cancelled.

### 8. A channel is equal only to itself

`==` on channels compares which channel, as only that makes sense for something that
changes. It's decided when the program runs. `print` writes `Channel`, and JSON `null`.

## How it works

- **The checker.** `Ty::Channel(T)`, with `"Channel"` in annotations (or `__ds_channel`,
  where a program has a `Channel` of its own). Its built-in methods are hidden ones
  (`length`, `__send`, `__claim`, `__take`, `__closed`, `__close`, `__wait`); `send`, `recv` and `close`
  are the prelude's trait `ChannelMethods`, written with them. `recv` is:
  ```duckstruct nocheck
  f recv(self) =
    if self.__claim() { Option::Some { value: self.__take() } }
    else if self.__closed() { Option::None }
    else if self.__wait().await.ok { self.recv().await }
    else { Option::None }
  ```
  `__wait` ends when something is sent or the channel is closed, and `recv` looks again, in
  case another task took the value first. `__claim` reserves the value at the front for the
  `__take` after it: between threads, another could take it between a `length` and a
  `__take`. Its `ok` is false only on a thread whose task was
  cancelled ([threads.md](threads.md), decision 6). A channel's method never folds.
  `settle_channel` gives `channel()`'s call the type it's converted to (`convert_to`: a
  `let`'s type, a field's, a parameter's).
- **JavaScript** (`js/primitive/channel.js`): `{ items, head, closed, waiting }`, tagged with
  `Symbol.for("duckstruct.channel")` for trait calls by name. `__wait` is a promise, and in a
  program that can cancel, a `Tasks.leaf` that takes itself off the list.
- **Natively** (`channel.c`, `channels.rs`, `mir/lower/channels.rs`): `Kind::Channel(id)`,
  which records what it carries, or nothing for one made in `channel()`'s body; such a one is
  given its kind where the checker knows it (`ChannelOp::As`, the same pointer). A channel is
  a counted block holding a ring of values, moved in by `send` with a `Types` of their size
  and how to drop one, and out by `take`. `__wait` is a `net` leaf that `send` ends (the first
  waiting) and `close` ends (all), with `ds_net_hold` first, as it isn't held while it waits.
  Cancelling one takes it off the list (`ds_net_drop`, which asks `ds_chan_drop`). When the
  last reference goes, what's left is dropped.
- **`cancel`** is `task`'s leaf `__task_stop`, lowered as `__time_within` is, with no time.

## Tests

- `tests/programs/channel_messages.ds`: order, closing, `false` from a closed channel, values
  there before anyone waits, three waiting, asking and answering, equality, values left in a
  channel when it goes (memory), and a channel in a field and as an argument.
- `tests/programs/task_cancel.ds`: a task and one it started, closed from the inside out; one
  that had ended, one cancelled twice; a cancelled `recv`, after which a value is kept; and
  cancelling from another task.

## Later

- **Bounded channels**, whose `send` waits while full.
- **Between threads.** Done after: [threads.md](threads.md), decision 6. A thread shares a
  channel it captures, `recv` blocks it, and what's sent is copied.
- **Waiting on several channels at once** (`select`): `race` over their `recv`s works, but
  loses a value a cancelled `recv` would have had only if both arrive together.
- **Scopes that wait for the tasks started in them** (issue #63). Done after: `task::group`, in
  [task-groups.md](task-groups.md), built on channels and `race`.
