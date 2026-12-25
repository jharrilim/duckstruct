# Threads: work that keeps the processor busy

Status: built, natively (issue #32), with channels between threads and tasks. Not in
JavaScript.

## Goal

Tasks take turns on one thread ([async.md](async.md)). While one computes (hashes a
password, parses a big file, searches, calls a slow C library), every other waits: a server
stops answering, a stream stops sending. A task can't be paused in the middle of a
computation, so the computation has to go somewhere else.

```duckstruct nocheck
use thread::{ thread }

f digest(data: bytes) = thread(f(stop) = sha256(data))
```

## What you'd write

| | What it does |
|---|---|
| `thread(f(stop) { ... })` | runs the function on a thread, and returns a `Task<T>` for what it returns |
| `stop.requested()` | whether the thread's task has been cancelled, so the function should return |
| `ch.recv().await` | on a thread, blocks it until a value is sent, the channel's closed, or the task's cancelled |

A `thread`'s task is a task like any other: awaited, raced, given a `within`, or put in a
`group` (`g.start(thread(...))`), which waits for it.

## Decisions

### 1. Shared, not copied

Nothing changes a value that something else holds, so a thread can be given the value itself. What its function
captures is counted once more, and what it returns is moved into its task. For that every count is changed
atomically, but only in a program that starts a thread: whether it does is known when it's compiled. See
[sharing.md](sharing.md), which has the measurements and what else was considered.

(At first each thread was given a copy of all it captured, so that counts could stay as they were. For the index of the
[vector database](vector-db.md) that took 14.5 ms, a hundred times as long as a search.)

A block freed on another thread than the one that made it joins that thread's lists. A thread
hands its free blocks over after each job (and while it takes from a channel), and one that has
none left looks there before it makes more, so memory doesn't grow where one thread makes what
another drops.

### 2. A thread waits only for a channel, a file or a sleep, and can't reach what's the tasks'

The scheduler, and the runtimes that wait for the system, are the main thread's. So a
thread's function is lowered as a blocking version, as `sync`'s are, made for threads
(`__onthread`): a channel's `recv` blocks the thread (decision 6), `file`'s reads and
writes are plain calls that block it, and `time::sleep` is a timed wait (`ds_thread_sleep`)
that cancelling the thread's task wakes, as it does a `recv`. The compiler refuses a thread's function, or any
function it calls, that:

- waits for anything else: a task, a socket, another program, stdin;
- uses a task, `within` or `race`, sockets, other programs, or a database;
- starts another thread;
- uses a method of an `impl` in a block, which is made each time the block runs, and can be called before.

At first it couldn't use the program's top level either, other than a number, a boolean or a function. But what's there is
set once, before any thread that can name it: see [http-threads.md](http-threads.md).

A thread can't be given or return a task either, nor a channel carrying one.

The top level was the hard choice then: freezing its values in a program with threads (counts
never changed, never freed) would let threads read them, but every program would lose
the memory report's check that it frees everything. Passing the value in as a parameter is
one line.

### 3. Cancelling asks, and waits

Nothing can stop a thread from outside. Cancelling its task sets a flag that `Stop.requested()`
reads, and the task ends once the function has returned (its value is dropped). Whatever
cancelled it waits that long:

- `cancel(t)` returns once it has stopped, as for any task.
- A `within` whose time is up, and a race that's been decided (`race`, and so a `group` with a
  failing task), end once the threads their cancelling asked have stopped.

So "the others are cancelled before the error is returned" stays true with threads in a group.
A thread cancelled before it starts never runs its function.

### 4. A pool, one thread per processor, and at least 4

Threads are started as they're needed, up to one for each processor and at least 4; the jobs
beyond that wait their turn, in order. A burst of `thread` calls can't start thousands of
threads. The cost: a function that never returns, or waits for a channel nothing sends to,
holds its thread for good, and enough of them hold up the rest. The 4 is for a machine with
one or two processors, where a worker waiting for a channel would otherwise leave nothing for
the rest.

### 5. Native only

JavaScript output runs in the browser, whose threads are Web Workers: each a script of its
own, with values passed as messages. The program's code would have to be split to run there.
`use thread` in a JavaScript build is the `module::native_only` error.

### 6. Channels, and what's sent on them, are shared too

The same `Channel<T>` works between tasks and threads, so a worker is a thread looping on
`recv`, and its results come back on another channel.

- **Its state is locked**, by one lock for every channel, from when the first thread starts. A
  program of tasks alone never takes it.
- **What's sent is moved in**, and moved out to who takes it.
- **A value is claimed before it's taken** (`__claim`, which `recv` calls in place of
  `length() > 0`): between threads, another could take the value between the look and the
  take.
- **A thread waiting blocks** on a condition variable, broadcast when a value is sent, a
  channel closed, or a thread's task cancelled. It wakes with `Option::None` once the channel
  is closed and empty, or its task has been cancelled (`Stop.requested()` is then true).
- **A thread that sends wakes the tasks waiting** through the pool's pipe: the tasks' leaves
  are the main thread's, so it hands them over, and the main thread ends them.

## How it works

- **`thread.c`** keeps the pool: a list of jobs, a mutex and a condition variable, threads
  started as jobs wait for one. A job that's done goes on a list, and a byte down a pipe that
  `net.c`'s wait watches, as the file and password-hashing helpers do. On the main thread,
  the program's `finish` for its kind of task ends the task, then gives up the runtime's
  reference.
- **Lowering** (`mir/lower/threads.rs`) makes an entry function for each thread function: it
  takes what was captured, makes the `Stop`, calls the function's version, and puts the result in the
  task, unless the task has been cancelled by then (`ds_thread_store` decides, under the lock,
  once). A pass over everything the entry can reach (`check_threads`) refuses what decision 2
  lists.
- **Free blocks** go between threads in lists of 32, a stack of them for each size
  (`ds_pool_give`, `more_blocks`). The pool (`runtime.rs`) asks for one only when its own list is
  empty, and only in a program with threads (`share_pool`).
- **Cancelling** (`cancel.c`, with `DS_THREADS`): a thread's task is asked to stop
  (`ds_threads_drop`), and collected while a `within` or a race cancels; their end is put off
  until every one collected has ended.
- **Counting** (`rc.rs`, `updates.rs`, and `map.c` with `DS_THREADS`): `LlvmGenerator::threads`
  says whether it's atomic.
- **Channels** (`channel.c`, with `DS_THREADS`): `ds_thread_start` has `ds_chan_threads` turn the
  lock on, the first time. `ds_chan_block` waits on the
  condition variable; `ds_chan_stir` broadcasts once a task is asked to stop; and the tasks a
  thread wakes wait on a list for `ds_chan_deliver`, which `ds_threads_done` calls. Lowering
  makes a channel's `__wait` on a thread `ChannelOp::Block`, giving the outcome itself, whose
  `ok` the prelude's `recv` reads.
- **Shared runtime state** made safe: `map.c`'s hash seed and `crypto.c`'s PSA start are made
  once, whichever thread is first; `random`'s buffer of draws is each thread's own.

## Tests

- `threads_race_nothing` (`tests/programs.rs`): every program with threads, under ThreadSanitizer.
- `tests/programs/thread_shares.ds`: every kind of value held by several threads while each makes
  its own changes to it; one whose last holder is a thread; a long list; channels within structs, within
  what's sent, and left with channels in them; and what's never counted.
- `tests/programs/thread_basics.ds`: strings, arrays, maps, structs and a
  struct that holds itself; several threads at once; one that captures nothing.
- `tests/programs/thread_cancel.ds`: `cancel`, `within`, a group waiting for its threads, a
  failing group whose thread has stopped before its `Err`, and a thread nobody waits for.
- `tests/programs/thread_channels.ds`: a worker taking jobs and sending results back, with a
  value in the channel before a thread has it, and the sender keeping its own; a task waiting for
  a thread; a thread waiting woken by closing, and by cancelling; and three threads taking
  from one channel, each value going to one of them (`__claim`).
- `tests/programs/thread_sleep.ds`: a sleep as long as asked, a worker ticking until it's
  cancelled, a minute's sleep cancelled after 10 ms, and sleeps of 0 or less.
- `tests/programs/thread_copies_and_sets.ds`: the same kinds of array given to threads and changed.
- `tests/programs/thread_memory.ds`: no more memory after thousands of jobs, whichever thread makes
  what the other drops.
- `threads_refuse_what_the_tasks_share` (`tests/programs.rs`): the compile errors of decision 2.

All of them leave nothing allocated at exit.

## Later

- Bounded channels, whose `send` waits for room.
- Web Workers in JavaScript.
- A pool size a program can set.
