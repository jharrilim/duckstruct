---
title: thread
description: Running a function on another thread, beside the tasks, for work that keeps the processor busy.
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
channel is how they send each other more. See [What a thread can use](#what-a-thread-can-use) and
[Channels](#channels).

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
| [`thread`](#thread) | Runs `work` on a thread, and returns a task for what it returns. |

### Types

| Name | Description |
| --- | --- |
| [`Stop`](#stop) | What a function running on a thread asks whether it should stop. |

## Functions

### `thread`

```duckstruct nocheck
f thread<T>(work: f(Stop): T): Task<T>
```

Runs `work` on a thread, and returns a task for what it returns. `work` is given a
[`Stop`](#stop), to ask whether its task has been cancelled.

- **It starts at once** if a thread of the pool is free, and otherwise when one is, in the
  order they were started. The pool has one thread for each processor, and at least 4.
- **What `work` captures is shared with it**, whatever its size. The thread sees it as it was:
  `xs.push(4)` here or on the thread makes another array, as it does anywhere. The first such
  change while both hold it copies what it changes. What `work` returns is the task's.
- **`work` can't reach what's the tasks'**, and can wait only for a channel, a file or
  `time::sleep`: see
  [What a thread can use](#what-a-thread-can-use). Using anything else is an error when
  compiling.
- **The program waits for every thread** before it ends, as it does for every task.

```duckstruct
use thread::{ thread }
use crypto::{ sha256 }

f digest(data: bytes) = thread(f(stop) = sha256(data))

print(digest("hello".to_bytes()).await.length())   // 32
```

## Types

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

Returns whether the thread's task has been cancelled. The function should then return soon:
what cancelled it (`cancel`, a `within` whose time is up, a failing `group`) waits until it
has, and what it returns is dropped. A function that never asks runs to its end.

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

Any value can be shared with a thread, except a task. But what waits, and what the system keeps, belongs to
the tasks. The compiler refuses a function on a thread, or any function it calls, that would reach
these:

- **A value of the program's top level**, other than a number, a boolean or a function: start
  the thread in a function that's given it, so the thread's function captures it.
  ```duckstruct nocheck
  let words = read_words()
  f count(words: [string]) = thread(f(stop) = words.length())
  print(count(words).await)
  ```
- **Waiting for anything but a channel, a file or `sleep`**: a task, a socket, another
  program, stdin. Await it before starting the thread, and give the thread what was waited
  for.
- **What's the tasks'**: a task, `within` and `race`, sockets, other programs, and a
  database. A thread can't be given or return a task either.
- **Another thread**: start it from the tasks.

Computing, printing, hashing, and drawing random numbers are all fine on a thread. So are
channels: see [Channels](#channels).

**`time::sleep` blocks the thread** for as long as it's asked, unless the thread's task is
cancelled first: then it wakes at once, and [`Stop.requested`](#stoprequested) returns `true`.
So a worker can tick, or wait before trying again, and still stop as soon as it's asked:

```duckstruct
use thread::{ thread, Stop }
use task::{ cancel }
use time::{ sleep }

// Wakes every 10 ms until it's asked to stop, then gives how many times it woke.
f wake_up(stop: Stop): Task<number> = while !stop.requested() |0| |n| {
  sleep(10).await
  n + 1
}

f run() = {
  let waking = thread(f(stop) = wake_up(stop).await)
  sleep(35).await
  cancel(waking).await
}

print(run().await)   // true
```

Reading and writing a file waits too, but on a thread `file`'s functions block it instead,
until the file's read or written:

```duckstruct nocheck
use thread::{ thread }
use file::{ read }

f size(path: string) = thread(f(stop) = match read(path).await {
  Result::Ok { value } => value.length(),
  Result::Err { error } => 0,
})
```

### Memory C can change

A [`Buffer`](../ffi/) is the one value that's changed where it is. One that a thread's function captures is the
same memory on both sides, so don't write to it on one while the other uses it.

### What it costs

A program that uses `thread` keeps count of who holds each value in a way that's safe between threads,
which takes about 2% longer. Programs that don't use it have none of that.

### Channels

A [channel](../task/#channel) works between threads as it does between tasks, and the same
one can be shared by both: a thread's function captures it, and the thread and the tasks
send on it and receive from it.

- **`recv().await` on a thread blocks the thread** until a value is sent, the channel is
  closed, or the thread's task is cancelled. It returns `Option::None` once the channel is
  closed and empty, or once the task's been cancelled: [`Stop.requested`](#stoprequested)
  then returns `true`.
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

A thread waiting for a channel holds its thread while it waits: close the channel when
there's nothing more to send, or the thread waits for good, and the program with it.

### Cancelling

Nothing can stop a function running on a thread from outside. Cancelling its task asks it to,
through [`Stop.requested`](#stoprequested), and whatever cancelled it waits until it has
returned:

- `task::cancel` returns once it has.
- A `time::within` whose time is up ends once it has.
- A `task::group` with a failing task returns its `Err` once the threads started in it have
  stopped.

A thread cancelled before it starts doesn't run its function at all.

### How many at once

The pool has a thread for each processor, and at least 4, so that many functions run at once,
and the rest wait their turn. A function that never returns, or waits for a channel nothing
sends to, holds its thread for good: start no more of those than the pool has threads, and
have each ask [`Stop.requested`](#stoprequested) or close its channel.

## See also

- [Tasks](../../async/), and [`task`](../task/) for groups and cancelling.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/threads.md).
