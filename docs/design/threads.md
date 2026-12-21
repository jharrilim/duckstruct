# Threads: work that keeps the processor busy

Status: built, natively (issue #32). Not in JavaScript.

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

A `thread`'s task is a task like any other: awaited, raced, given a `within`, or put in a
`group` (`g.start(thread(...))`), which waits for it.

## Decisions

### 1. Copied in, handed back

Counts aren't atomic ([memory-management.md](memory-management.md)), so a value can't be
held by two threads. Rather than make every count atomic, which every program would pay for,
a thread never shares one:

- **What the function captures is copied** on the main thread before the thread is started:
  every string, bytes, array, map and box in it, anew. The thread holds the only references
  to its copy, and drops them itself.
- **What it returns is handed back**, not copied: it was made on the thread, which holds the
  only references to it once the function has returned.

A block freed on another thread than the one that made it joins that thread's lists, so
memory moves between threads without a lock.

### 2. A thread can't wait, nor reach what's the tasks'

The scheduler, and the runtimes that wait for the system, are the main thread's. So the
compiler refuses a thread's function, or any function it calls, that:

- awaits, or calls an async function;
- uses a channel, a task, `within` or `race`, sockets, timers, other programs, files, or a
  database;
- starts another thread;
- reads or writes a value of the program's top level other than a number, a boolean or a
  function: the tasks share it.

A thread can't be given or return a task or a channel either.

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

### 4. A pool, one thread per processor

Threads are started as they're needed, up to one for each processor; the jobs beyond that wait
their turn, in order. A burst of `thread` calls can't start thousands of threads. The cost: a
function that never returns holds its thread for good, and enough of them hold up the rest.

### 5. Native only

JavaScript output runs in the browser, whose threads are Web Workers: each a script of its
own, with values passed as messages. The program's code would have to be split to run there.
`use thread` in a JavaScript build is the `module::native_only` error.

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
- **Copies** (`threads.rs`, `ds_copy_<kind>`) are generated for each kind, as `==` is; maps
  are copied by `map.c` (`ds_map_copy`), each key and value then copied in place.
- **Cancelling** (`cancel.c`, with `DS_THREADS`): a thread's task is asked to stop
  (`ds_threads_drop`), and collected while a `within` or a race cancels; their end is put off
  until every one collected has ended.
- **Shared runtime state** made safe: `map.c`'s hash seed and `crypto.c`'s PSA start are made
  once, whichever thread is first; `random`'s buffer of draws is each thread's own.

## Tests

- `tests/programs/thread_basics.ds`: copies of strings, arrays, maps, structs and a
  struct that holds itself; several threads at once; one that captures nothing.
- `tests/programs/thread_cancel.ds`: `cancel`, `within`, a group waiting for its threads, a
  failing group whose thread has stopped before its `Err`, and a thread nobody waits for.
- `threads_refuse_what_the_tasks_share` (`tests/programs.rs`): the compile errors of decision 2.

All of them leave nothing allocated at exit.

## Later

- Channels between threads and tasks, with values moved through them rather than copied.
- Web Workers in JavaScript.
- A pool size a program can set.
