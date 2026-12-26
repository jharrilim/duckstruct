---
title: thread
description: Running a function on another thread, for work that keeps the processor busy, or tasks of its own.
tableOfContents:
  maxHeadingLevel: 4
---

Running a function on another thread, beside the tasks, for work that keeps the processor
busy: hashing, parsing, searching, or a slow call into a C library. While it runs, the tasks
go on: a server keeps answering.

```duckstruct nocheck
use thread::{ thread, Stop }
```

**Backends:** native only. See [Targets](../../cli/#targets). `thread` is a builtin module:
`use thread::...` means this one, not a `thread.ds` of your own.

[Tasks](../../async/) take turns on one thread, so one that computes for a second holds up
every other for that second. `thread` runs a function on one of a pool of threads instead,
and returns a task for what it returns. What the function captures is shared with it, not copied, so a thread can be given
something large for next to nothing. That's safe because nothing changes a value once it's made. A
channel is how they send each other more, and a [`Shared`](#shared) holds a value that all of them read
and any of them replaces. See [What a thread can use](#what-a-thread-can-use) and [Channels](#channels).

```duckstruct
use thread::{ thread }

f fib(n: number): number = if n < 2 { n } else { fib(n - 1) + fib(n - 2) }

f fibs(a: number, b: number) = {
  let x = thread(f(stop) = fib(a))
  let y = thread(f(stop) = fib(b))
  [x.await, y.await]
}

print(fibs(30, 31).await)   // [832040, 1346269]
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`processors`](#processors) | Returns how many processors the program may use. |
| [`shared`](#shared) | Returns a [`Shared`](#shared-1) holding `value`. |
| [`thread`](#thread) | Runs `work` on a thread, and returns a task for what it returns. |

### Types

| Name | Description |
| --- | --- |
| [`Shared`](#shared-1) | One value that threads and tasks read together and change in turn. |
| [`Stop`](#stop) | What a function running on a thread asks whether it should stop. |

## Functions

### `processors`

```duckstruct nocheck
f processors(): i32
```

Returns how many processors the program may use, at least 1. That's how many threads can compute at once.

On Linux it's those the program is kept to (with `taskset`, say), if it's kept to some. A container's limit on processor time isn't counted.

```duckstruct
use thread::{ processors }

print(processors() >= 1)   // true
```

### `shared`

```duckstruct nocheck
f shared<T>(value: T): Shared<T>
```

Returns a [`Shared`](#shared-1) holding `value`.

Any other `T` may take its place later, so what that is has to be known. One of an enum's variants says enough, as
any of them may follow. An empty array or map doesn't: say what it's for where it's kept.

```duckstruct
use thread::{ shared, Shared }

enum State { Idle, Busy { with: string } }

let state = shared(State::Idle)
state.set(State::Busy { with: "eggs" })
print(state.get())   // State::Busy { with: "eggs" }

let names: Shared<[string]> = shared([])
names.set(["Dot"])
print(names.get())   // ["Dot"]
```

### `thread`

```duckstruct nocheck
f thread<T>(work: f(Stop): T): Task<T>
```

Runs `work` on a thread, and returns a task for what it returns. `work` is given a
[`Stop`](#stop), to ask whether its task has been cancelled.

- **It starts at once**, unless as many as there are processors (or 4, if that's more) are computing. Then it waits
  for one of them, in the order they were started: see [How many at once](#how-many-at-once).
- **What `work` captures is shared with it**, whatever its size. The thread sees it as it was:
  `xs.push(4)` here or on the thread makes another array, as it does anywhere. The first such
  change while both hold it copies what it changes. What `work` returns is the task's.
- **`work` can wait**, and start tasks, as any async function: its thread runs them. The ones it leaves going are
  finished before the task has its value.
- **`work` can't use another thread's** tasks, connections and databases, which is an error when compiling: see
  [What a thread can use](#what-a-thread-can-use).
- **The program waits for every thread** before it ends, as it does for every task.

```duckstruct
use thread::{ thread }
use crypto::{ sha256 }

f digest(data: bytes) = thread(f(stop) = sha256(data))

print(digest("hello".to_bytes()).await.length())   // 32
```

## Types

### `Shared`

```duckstruct nocheck
pub opaque struct Shared<T>
```

One value that threads and tasks read together and change in turn. [`shared`](#shared) makes one. A copy of a
`Shared` is the same one, so a thread's function captures it, or it's a value of the program's top level.

The values themselves never change under anyone: a change puts another value in its place, and whoever has the one
before keeps it as it was.

```duckstruct
use thread::{ thread, shared, Shared }

struct Tally { words: Map<string, i32>, total: i32 }

let tally: Shared<Tally> = shared(Tally { words: [:], total: 0 })

f count(word: string) = tally.change(f(t) = {
  let seen = match t.words.get(word) { Option::Some { value } => value + 1, Option::None => 1i32 }
  (Tally { words: t.words.set(word, seen), total: t.total + 1 }, seen)
})

f counting() = {
  let some = thread(f(stop) = { count("duck"); count("egg") })
  let more = thread(f(stop) = { count("duck"); count("pond") })
  some.await
  more.await
  tally.read(f(t) = (t.total, t.words["duck"]))
}

print(counting().await)   // (4, 2)
```

#### `Shared.change`

```duckstruct nocheck
f change<R>(self, by: f(T): (T, R)): R
```

Replaces the value with the first of what `by` gives for it, and returns the second. Nothing else reads or changes it
meanwhile, so no change is lost: with `get` and then `set`, another could come between the two.

It's changed in place, if nobody was given it to keep: adding to a map of a million entries costs what
adding one does. While someone has it, from `get` or `read`, the change copies what it changes. Spell out each field
of a struct, as above, for that: a second name for the value is a second holder.

- **`by` can't wait**, with `await` or `sync`, as every other thread that wants the value would wait too. That's an
  error when compiling, unless the waiting is in a function that's only known when the program runs, such as one picked
  out of an array.
- **`by` can't use a `Shared`**, this or another: two threads could each wait for the other for ever. That
  stops the program.

#### `Shared.get`

```duckstruct nocheck
f get(self): T
```

Returns the value as it is now. It stays as it is for whoever has it, whatever's changed afterwards, so it's what to use
over a long time, or across an `await`.

#### `Shared.read`

```duckstruct nocheck
f read<R>(self, by: f(T): R): R
```

Returns what `by` gives for the value. Any number of threads can be reading at once. A change waits until they're done, and
then happens in place, where after a `get` it'd make a copy. `by` can't wait or use a `Shared`, as in [`change`](#sharedchange).

#### `Shared.set`

```duckstruct nocheck
f set(self, value: T): boolean
```

Replaces the value with `value`, whatever it was. It always returns `true`.

### `Stop`

```duckstruct nocheck
pub opaque struct Stop
```

What a function running on a thread asks whether it should stop. [`thread`](#thread) makes
one for its function.

#### `Stop.requested`

```duckstruct nocheck
f requested(self): boolean
```

Returns whether the thread's task has been cancelled. It's for a function that computes for a long time, as one that waits
is [stopped where it waits](#cancelling). It should return soon after: what cancelled it (`cancel`, a `within` whose time
is up, a failing `group`) waits until it has, and what it returns is dropped. One that never asks runs to its end.

```duckstruct
use thread::{ thread, Stop }
use task::{ cancel }
use time::{ sleep }

// Counts until it's asked to stop.
f count(stop: Stop): number = while !stop.requested() |0| |n| n + 1

f counting() = {
  let counter = thread(f(stop) = count(stop))
  sleep(10).await
  cancel(counter).await
}

print(counting().await)   // true
```

## Notes

### What a thread can use

A function on a thread can do nearly all that one anywhere can: compute, print, draw random numbers, read files,
connect, serve, use a database, wait for tasks with `within`, `race` and `group`, and start more threads. Its thread runs
the tasks it starts, in turns, as the main thread runs the program's.

```duckstruct nocheck
use thread::{ thread }
use http::{ Client }

// Asks for both at once, and reads what comes, beside whatever else the program does.
f sizes(a: string, b: string) = thread(f(stop) = {
  let first = (Client {}).get(a)
  let second = (Client {}).get(b)
  let sizes = [first.await?.body.length(), second.await?.body.length()]
  sizes
})
```

What's kept for one thread stays there, though. The compiler refuses a thread's function that captures, returns, or
reaches in any other way:

- **A task.** Await it first, and give the thread what it gave.
- **A connection, a UDP socket, a WebSocket, or a database.** Open it in the thread's function. An open
  [`File`](../file/) can go anywhere.
- **A listener that's returned, or sent on a channel.** One that's captured, or at the top level, can be used: threads can
  [accept from the same one](../net/#listener). It's closed when the thread that made it is done.
- **Other programs, stdin and signals**, which there's one of for the whole program: only its main thread can use
  those.
- **A method of an `impl` inside a block** that uses the block's names. Move the `impl` out of the block.

The program's top-level values are there before any thread is, so it can use them (but for those above), and so are a
[`Shared`](#shared-1) and channels: see [Channels](#channels).

Connections and databases that a function opened and didn't close are closed once it has returned and its tasks are done.

### Memory C can change

A [`Buffer`](../../calling-c/) is the one value that's changed where it is. One that a thread's function captures is the
same memory on both sides, so don't write to it on one while the other uses it.

### What it costs

A program that uses `thread` keeps count of who holds each value in a way that's safe between threads,
which takes about 2% longer. Programs that don't use it have none of that.

### Channels

A [channel](../task/#channel) works between threads as it does between tasks, and the same
one can be shared by both: a thread's function captures it, and the thread and the tasks
send on it and receive from it.

- **`recv().await` waits as it does anywhere**, and the thread's other tasks go on meanwhile. It returns
  `Option::None` once the channel is closed and empty.
- **What's sent is shared**, not copied, as what a thread's function captures is.
- **A thread's function that waits for a channel is an async function**, as one that does
  anywhere else is, declared `: Task<T>`. The thread's task holds what it returns either way.

```duckstruct
use thread::{ thread }
use task::{ channel }

// Squares numbers until the channel's closed, sending each back.
f squares(jobs: Channel<number>, results: Channel<number>): Task<number> = match jobs.recv().await {
  Option::Some { value } => {
    results.send(value * value)
    1 + squares(jobs, results).await
  },
  Option::None => 0,
}

f run() = {
  let jobs: Channel<number> = channel()
  let results: Channel<number> = channel()
  let worker = thread(f(stop) = squares(jobs, results).await)
  jobs.send(3)
  jobs.send(4)
  jobs.close()
  [results.recv().await, results.recv().await, worker.await]
}

print(run().await)   // [Option::Some { value: 9 }, Option::Some { value: 16 }, 2]
```

Close the channel when there's nothing more to send, or the thread waits for good, and the program with it.

### Cancelling

Cancelling a thread's task stops its function where it waits, or at the next place it does, as it does any
[task's](../task/#cancel). What it opened with `with` is closed, and the tasks it started stop too.

```duckstruct
use thread::{ thread }
use task::{ cancel }
use time::{ sleep }

struct Door { name: string }
trait Closes { f close(self); }
impl Closes for Door { f close(self) = print("closed " + self.name) }

f run() = {
  let waiting = thread(f(stop) = with let door = (Door { name: "the door" }) {
    sleep(60000).await
    print("a minute later")
  })
  sleep(20).await
  cancel(waiting).await
}

print(run().await)
// closed the door
// true
```

Nothing can stop a function while it computes. It has to ask [`Stop.requested`](#stoprequested), and return.

Whatever cancelled it waits until it has stopped:

- `task::cancel` returns once it has.
- A `time::within` whose time is up ends once it has.
- A `task::group` with a failing task returns its `Err` once the threads started in it have
  stopped.

A thread cancelled before it starts doesn't run its function at all.

### How many at once

As many functions compute at once as there are processors, or 4 if that's more. The rest wait their turn. One that's
waiting, for a channel or a client, doesn't count: 100 threads can each wait for the next. There can be 256 of those besides, or
fewer where a program may have few files open (a quarter as many as it may). Any more wait to start until one has
ended, so don't have hundreds of threads wait for others that haven't started. The threads of a
[server](../http/#serverthreads) aren't among these.

Tasks cost much less than threads. A thread for each processor, each with as many tasks as you like, is quicker than a thread for each
thing to wait for.

## See also

- [Tasks](../../async/), and [`task`](../task/) for groups and cancelling.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/threads.md), and those on
  [`Shared`](https://github.com/jharrilim/duckstruct/blob/main/docs/design/http-threads.md).
