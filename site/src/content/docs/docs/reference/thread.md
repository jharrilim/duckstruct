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
one for each processor, and returns a task for what it returns. What the function captures
is copied for it, so the thread and the tasks never share a value. See
[What a thread can use](#what-a-thread-can-use).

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
  order they were started. The pool has one thread for each processor.
- **What `work` captures is copied for it**, and what it returns is handed back: the copy is
  the thread's own, and the value it returns is the task's.
- **`work` can't wait, nor reach what's the tasks'**: see
  [What a thread can use](#what-a-thread-can-use). Using one is an error when compiling.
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

The tasks' values are counted as they're used, and the counts aren't safe to change from two
threads at once. So a thread is given its own copies, and the compiler refuses a function on a
thread, or any function it calls, that would reach what the tasks hold:

- **A value of the program's top level**, other than a number, a boolean or a function: start
  the thread in a function that's given it, so the thread's function captures it and is given
  a copy.
  ```duckstruct nocheck
  let words = read_words()
  f count(words: [string]) = thread(f(stop) = words.length())
  print(count(words).await)
  ```
- **Waiting**: an `await`, or calling an async function. Await before starting the thread, and
  give it what was waited for.
- **What's the tasks'**: a channel, a task, `within` and `race`, sockets, timers, other
  programs, files, and a database. A thread can't be given or
  return a task or a channel either.
- **Another thread**: start it from the tasks.

Computing, printing, hashing, and drawing random numbers are all fine on a thread. Reading
a file isn't, as `file`'s functions are tasks: read it first, and pass the thread what was
read.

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

The pool has a thread for each processor, so that many functions run at once, and the rest
wait their turn. A function that never returns holds its thread for good: start no more of
those than there are processors, and have each ask [`Stop.requested`](#stoprequested).

## See also

- [Tasks](../../async/), and [`task`](../task/) for groups and cancelling.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/threads.md).
