---
title: task
description: Tasks working together, sending each other values through channels, waiting for a group of them, waiting for whichever ends first, and cancelling one.
tableOfContents:
  maxHeadingLevel: 4
---

Tasks working together: sending each other values through a channel, waiting for a group
of them that fails as one, waiting for whichever of several ends first, and cancelling one
on demand.

```duckstruct nocheck
use task::{ cancel, channel, group, Group, race }
```

**Backends:** both.

```duckstruct
use task::{ channel }
use time::{ sleep }

f count_to(n: number, out: Channel<number>) = {
  for i in 1..n + 1 {
    sleep(10).await
    out.send(i)
  }
  out.close()
}

f total(numbers: Channel<number>, sum: number) = match numbers.recv().await {
  Option::Some { value } => total(numbers, sum + value).await,
  Option::None => sum,
}

let numbers: Channel<number> = channel()
let _ = count_to(4, numbers)
print(total(numbers, 0).await)   // 10
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`cancel`](#cancel) | Cancels `task`, and returns once it has stopped. |
| [`channel`](#channel) | Returns a new channel, empty and open. |
| [`group`](#group) | Runs `body` with a group to start tasks in, and waits for every one of them. |
| [`race`](#race) | Waits for whichever of `tasks` ends first, and returns what it returns. |

### Types

| Name | Description |
| --- | --- |
| [`Channel`](#channel-1) | Where tasks send each other values of one type, in order. |
| [`Group`](#group-1) | The tasks a [`group`](#group)'s block starts in it, whose errors are `E`. |

## Functions

### `cancel`

```duckstruct nocheck
f cancel<T>(task: Task<T>): Task<boolean>
```

Cancels `task`, and returns once it has stopped. It returns `true`, or `false` when `task`
had ended already, with its value or cancelled before.

- **It cancels as [`within`](../time/#what-cancelling-does) does:** `task` stops at the
  `await` it's waiting at, or the next one it comes to, closes what it opened with
  `with let`, and cancels the tasks it started. All of that is done before `cancel` returns.
- **It never waits for `task`'s value**, so cancelling a task twice is fine: the second time
  returns `false`.
- **Awaiting `task` afterwards** is waiting for a task that was cancelled: the task that does
  it is cancelled too, and at the top level the program stops.
- **Work that never waits can't be stopped**, as there's one thread and it's busy.

A `cancel` without `await` starts cancelling and goes on at once.

```duckstruct
use task::{ cancel }
use time::{ sleep }

struct Upload { name: string }
trait Closes { f close(self); }
impl Closes for Upload { f close(self) = print("stopped " + self.name) }

f upload(name: string) = with let u = (Upload { name }) {
  sleep(1000).await
  "sent " + name
}

let job = upload("photo.png")
print(cancel(job).await)
// stopped photo.png
// true
```

### `channel`

```duckstruct nocheck
f channel(): Channel<T>
```

Returns a new channel, empty and open. Say what it carries where it's kept: a `let`'s type, a
struct's field or a parameter.

```duckstruct
use task::{ channel }

struct Chat { events: Channel<string> }

let replies: Channel<number> = channel()
let chat = Chat { events: channel() }
```

A `let` without a type is an error, as nothing would say what the channel carries:

```duckstruct nocheck
let replies = channel()   // error: `replies` doesn't say what its channel carries
```

### `group`

```duckstruct nocheck
f group<E>(body: f(Group<E>): T): Task<Result<T, E>>
```

Runs `body` with a group to start tasks in, and waits for every one of them. It returns `Ok`
with `body`'s value once they have all ended with `Ok`, or the first `Err` one of them ends
with.

- **When one fails, the rest are cancelled first**, as [`within`](../time/#what-cancelling-does)
  cancels a task: each stops at an `await` and closes what it opened with `with let`.
  Everything else `body` started is cancelled too, in the group or not.
- **`body` says what the group's errors are**, in its parameter's type:
  `f(g: Group<FetchError>) ...`. Every task in the group fails with that type.
- **A task in the group can start more in it** when it's given `g`. The group waits for
  those too.
- **Cancelling the group cancels everything in it**: inside a `within` that runs out of time,
  for one.
- **`body` can be async or not.** It runs to its end before the group waits for the rest.
- **`body` can wait for a task's value** by putting it in the group with
  [`spawn`](#groupspawn) rather than [`start`](#groupstart).

```duckstruct
use task::{ group, Group }
use time::{ sleep }

struct FetchError { url: string }

f fetch(url: string, ms: number): Task<Result<string, FetchError>> = {
  sleep(ms).await
  if url.contains("bad") { Result::Err { error: FetchError { url } } } else {
    Result::Ok { value: "page at " + url }
  }
}

print(group(f(g: Group<FetchError>) {
  g.start(fetch("a.example", 10))
  g.start(fetch("b.example", 20))
  "both fetched"
}).await)
// Result::Ok { value: "both fetched" }

print(group(f(g: Group<FetchError>) {
  g.start(fetch("slow.example", 1000))
  g.start(fetch("bad.example", 10))
  "never"
}).await)
// Result::Err { error: FetchError { url: "bad.example" } }
```

Without a type on `body`'s parameter, the call is an error, with help saying how to write it.

### `race`

```duckstruct nocheck
f race<T>(tasks: [Task<T>]): Task<T>
```

Waits for whichever of `tasks` ends first, and returns what it returns. The others are
**cancelled**.

- **It's the first to end that wins, not the first in the array.** One that has ended already
  wins at once; of several that have, the first in the array.
- **The others are cancelled as [`within`](../time/#what-cancelling-does) cancels a task:**
  each stops at an `await`, closes what it opened with `with let`, and cancels the tasks it
  started. That's done before `race` returns its value.
- **Cancelling the race cancels them all**: one inside a `within` that runs out of time, say.
- **The tasks can return different kinds of values**: racing a `Task<number>` and a
  `Task<string>` returns a `number` or a `string`.
- **A task that ends in failure still wins.** Its `Err` is the value: `race` doesn't wait for
  the next one. To stop waiting for a slow one, put it in a `within`.

Awaiting one of the losers afterwards is waiting for a task that was cancelled: the task that
does it is cancelled too, and at the top level the program stops.

**Stops the program** when `tasks` is empty, as nothing could win.

```duckstruct
use task::{ race }
use time::{ sleep }

struct Download { from: string }
trait Closes { f close(self); }
impl Closes for Download { f close(self) = print("stopped " + self.from) }

f fetch(from: string, ms: number) = with let d = (Download { from }) {
  sleep(ms).await
  "from " + from
}

print(race([fetch("a", 100), fetch("b", 5), fetch("c", 100)]).await)
// stopped b
// stopped a
// stopped c
// from b
```

## Types

### `Channel`

```duckstruct nocheck
Channel<T>
```

Where tasks send each other values of one type, in order. It's built in, like `Map`: the
type needs no `use`, only [`channel`](#channel) to make one.

- **Values go through in the order they're sent**, each to one `recv`.
- **`send` never waits.** A channel holds as many values as are sent and not yet received.
- **Several tasks can wait on one channel.** Each value goes to the one that has waited
  longest.
- **A channel can be passed anywhere**: to a task as an argument, in a struct, in another
  channel. Every copy is the same channel, which is the one value in Duckstruct that changes.
- **Two channels are equal** (`==`) only when they're the same channel.
- **A channel can't be written as text or JSON.** `print` writes `Channel`.

A task waiting on a channel doesn't keep the program running. When every other task has
ended, the program ends, as nothing will be sent to it.

#### `Channel.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the channel: nothing more can be sent. It returns `true`, or `false` if it was closed
already.

What was sent before is still received. Once that's all gone, `recv` returns `Option::None`,
and the tasks waiting on the channel are woken to find that out.

A channel has a `close`, so `with let ch: Channel<T> = channel() { ... }` closes it when the
block ends.

#### `Channel.length`

```duckstruct nocheck
f length(self): i32
```

Returns how many values are in the channel, sent and not yet received.

#### `Channel.recv`

```duckstruct nocheck
f recv(self): Task<Option<T>>
```

Waits for the value at the front of the channel, and returns it, or `Option::None` once the
channel is closed and nothing is left. A value that's already there is returned without
waiting.

Cancelling a `recv` takes nothing: a value sent afterwards is there for the next one.

On a thread (native only), `recv` blocks the thread instead, and also returns `Option::None`
once the thread's task has been cancelled: see [`thread`'s Channels](../thread/#channels).

```duckstruct
use task::{ channel }

let words: Channel<string> = channel()
words.send("first")
words.send("second")
words.close()
print(words.recv().await)   // Option::Some { value: "first" }
print(words.recv().await)   // Option::Some { value: "second" }
print(words.recv().await)   // Option::None
```

#### `Channel.send`

```duckstruct nocheck
f send(self, value: T): boolean
```

Puts `value` at the back of the channel, and returns `true`. It returns `false` if the
channel is closed, and the value is dropped.

### `Group`

```duckstruct nocheck
Group<E>
```

The tasks a [`group`](#group)'s block starts in it, whose errors are `E`. A `group` makes
one and passes it to its block.

#### `Group.spawn`

```duckstruct nocheck
f spawn(self, task: Task<Result<V, E>>): Task<V>
```

Puts `task` in the group, as [`start`](#groupstart) does, and returns a task for its `Ok`
value, to await in the block.

- **When `task` ends with `Err`, the returned task never ends.** The group is failing then,
  and cancels the block that awaits it, so the block only has to handle success.
- **The group waits for `task` either way**, whether the returned task is awaited or not.

```duckstruct
use task::{ group, Group }
use time::{ sleep }

struct FetchError { url: string }
struct User { name: string }

f fetch_user(id: number): Task<Result<User, FetchError>> = {
  sleep(10).await
  Result::Ok { value: User { name: "Ann" } }
}

f log_visit(id: number): Task<Result<boolean, FetchError>> = {
  sleep(5).await
  Result::Ok { value: true }
}

print(group(f(g: Group<FetchError>) {
  let user = g.spawn(fetch_user(1))
  g.start(log_visit(1))
  "hello " + user.await.name
}).await)
// Result::Ok { value: "hello Ann" }
```

#### `Group.start`

```duckstruct nocheck
f start(self, task: Task<Result<V, E>>): boolean
```

Puts `task` in the group, which waits for it, and returns `true`. When the group has ended
already (it was kept past its block), `task` is cancelled instead and `start` returns `false`.

## Notes

### Asking and answering

A request can carry a channel to answer on, so a task can serve others one at a time:

```duckstruct
use task::{ channel }

struct Ask { n: number, answer: Channel<number> }

f doubler(asks: Channel<Ask>) = match asks.recv().await {
  Option::Some { value } => {
    value.answer.send(value.n * 2)
    doubler(asks).await
  },
  Option::None => "done",
}

let asks: Channel<Ask> = channel()
let worker = doubler(asks)
let answers: Channel<number> = channel()
asks.send(Ask { n: 21, answer: answers })
print(answers.recv().await)   // Option::Some { value: 42 }
asks.close()
print(worker.await)           // done
```

### A channel that holds itself

A channel's values are freed with it, when nothing holds it any more. A channel that holds
itself, sent into itself or into one it holds, is never freed natively. Values that don't
change can't do that, so channels are the only way to make such a loop.

## See also

- [`time`](../time/): `sleep`, and `within` for giving up on a task that takes too long.
