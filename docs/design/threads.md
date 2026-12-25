# Threads: work that keeps the processor busy

Status: built, natively (issue #32), with channels between threads and tasks. Not in
JavaScript. Copying what a thread uses (decision 1) is to give way to sharing it: [sharing.md](sharing.md).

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

### 1. Copied in, handed back

Counts aren't atomic ([memory-management.md](memory-management.md)), so a value can't be
held by two threads. Rather than make every count atomic, which every program would pay for,
a thread never shares one (a channel aside: decision 6):

- **What the function captures is copied** on the main thread before the thread is started:
  every string, bytes, array, map and box in it, anew. The thread holds the only references
  to its copy, and drops them itself.
- **What it returns is handed back**, not copied: it was made on the thread, which holds the
  only references to it once the function has returned.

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
- reads or writes a value of the program's top level other than a number, a boolean or a
  function: the tasks share it.

A thread can't be given or return a task either, nor a channel carrying one.

The top level was the hard choice: freezing its values in a program with threads (counts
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

### 6. Channels are shared, and what's sent on them copied

The same `Channel<T>` works between tasks and threads, so a worker is a thread looping on
`recv`, and its results come back on another channel. A thread's function that captures a
channel shares it rather than copying it:

- **Its count is atomic**, for every channel: one is changed far less often than a string's,
  so every program can pay for it.
- **Its state is locked**, by one lock for every channel, but only once a thread has first
  captured one (a flag the main thread sets before the thread starts). A program of tasks
  alone never takes it.
- **What's sent on a shared channel is copied by the sender**, as a thread's captures are, so
  who takes it holds the only references to it. Those in the channel when it's first shared
  are copied then. Moving instead (when the sender's reference is the only one) could come
  later.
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
  takes the copy, makes the `Stop`, calls the function's version, and puts the result in the
  task, unless the task has been cancelled by then (`ds_thread_store` decides, under the lock,
  once). A pass over everything the entry can reach (`check_threads`) refuses what decision 2
  lists.
- **Copies** (`threads.rs`, `ds_thread_copy_<kind>`) are generated for each kind, as `==` is; maps
  are copied by `map.c` (`ds_map_copy`), each key and value then copied in place.
- **Free blocks** go between threads in lists of 32, a stack of them for each size
  (`ds_pool_give`, `more_blocks`). The pool (`runtime.rs`) asks for one only when its own list is
  empty, and only in a program with threads (`share_pool`).
- **Cancelling** (`cancel.c`, with `DS_THREADS`): a thread's task is asked to stop
  (`ds_threads_drop`), and collected while a `within` or a race cancels; their end is put off
  until every one collected has ended.
- **Channels** (`channel.c`, with `DS_THREADS`): `ds_chan_share`, from a channel's copy,
  marks it shared and turns the lock on; each `Types` (`channels.rs`) has a `copy` that
  replaces a value with its copy and drops the original. `ds_chan_block` waits on the
  condition variable; `ds_chan_stir` broadcasts once a task is asked to stop; and the tasks a
  thread wakes wait on a list for `ds_chan_deliver`, which `ds_threads_done` calls. Lowering
  makes a channel's `__wait` on a thread `ChannelOp::Block`, giving the outcome itself, whose
  `ok` the prelude's `recv` reads.
- **Shared runtime state** made safe: `map.c`'s hash seed and `crypto.c`'s PSA start are made
  once, whichever thread is first; `random`'s buffer of draws is each thread's own.

## Tests

- `tests/programs/thread_basics.ds`: copies of strings, arrays, maps, structs and a
  struct that holds itself; several threads at once; one that captures nothing.
- `tests/programs/thread_cancel.ds`: `cancel`, `within`, a group waiting for its threads, a
  failing group whose thread has stopped before its `Err`, and a thread nobody waits for.
- `tests/programs/thread_channels.ds`: a worker taking jobs and sending results back, with a
  value in the channel before it's shared and the sender keeping its own; a task waiting for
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

- Values shared rather than copied, captured or sent: [sharing.md](sharing.md).
- Bounded channels, whose `send` waits for room.
- Web Workers in JavaScript.
- A pool size a program can set.
