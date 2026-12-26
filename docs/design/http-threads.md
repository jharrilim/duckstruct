# HTTP on several threads

Status: built. Step 4 of [sharing.md](sharing.md).

## Goal

A server answers requests on as many threads as it's asked to, so that one on 4 processors uses all 4. The
[vector database](vector-db.md) searches on several threads already, but one thread does all the HTTP and JSON. It answers
15,055 searches a second, and the same in Rust 21,145.

A server that doesn't ask for threads stays exactly as it is, to the last instruction.

## What was measured

On the example's server, with 20,000 vectors on 4 processors, which the program asking also runs on. The machine is shared,
and its times move by 10% or so.

**The main thread is the limit.** With 8 connections it's busy 91% of the time, some 73 µs a request. The four that search are
busy about half of it. Where the main thread's time goes:

| | |
|---|--:|
| Writing the answer as JSON | 25% |
| Tasks, and waking them | 17% |
| Handing searches to threads, and back | 15% |
| Reading the question's JSON | 14% |
| HTTP | 12% |
| Reading and writing sockets, and `poll` | 12% |
| The keeper, and the rest | 6% |

**But taking work off it isn't enough.** Searches a second, for ways to spread the work:

| | 8 connections | 32 |
|---|--:|--:|
| Now | 12,600 | 14,200 to 17,000 |
| JSON read and written on the thread that searches | 11,700 | 13,800 |
| **Four servers with one thread each**, asked at once | **19,000 to 20,500** | **19,200 to 20,700** |
| Rust with 4 threads | 20,800 to 23,000 | 20,500 to 22,700 |
| Four Rust servers with one thread each | 27,400 to 27,600 | 21,100 to 27,100 |

- Moving JSON gains nothing: as much goes into handing work over as is saved.
- Four separate servers are level with Rust's 4 threads. Each request stays on one thread, from its first byte to its last.
- Rust does better that way too. Its own 4 threads take tasks from each other, which costs it up to a quarter.

The same for a server that only says `hello`, with 32 connections: 60,000 to 65,000 a second for one of ours (Rust with one
thread: 56,000 to 58,000), and 161,000 to 179,000 for four.

**Four servers each have an index of their own, though.** One index that changes has to be asked for. Without HTTP, on 4
threads:

| | Searches a second |
|---|--:|
| The index captured by each thread | 32,000 to 33,000 |
| Asked of a keeper, on a channel, for each search | 15,900 to 16,200 |

A keeper can answer some 41,000 questions a second in all, even when all it does is hand over the index. So with only a server on
each thread, the keeper would be what holds it up, at about what the example does now. It takes both.

## Decisions

### 1. Each thread has a loop of its own, and a task stays where it was started

A function on a thread may wait for anything: sockets, tasks, `within`, `race`. While it does, its thread runs the tasks it
has started, just as the main thread does.

```duckstruct nocheck
thread(f(stop) = api(db).listen_on(listener).await)
```

Each thread gets its own list of tasks that are ready, its own sockets and timers. So nothing in there needs a lock, and a program
with one thread has what it has now.

The other way is what Rust's `tokio` does, where a task goes on wherever there's a thread free. Everything a task touches then has to
be safe from two threads: every coroutine's frame, every socket, every `within`. It's a much larger change, and the
measurements above say it'd be slower for this. What it's better at is uneven work: here, requests on one
thread wait for a slow one there, while another has nothing to do. `thread` is still there to put a slow one on.

What can't leave the loop it was made on: a task, a connection, a database. The compiler has to refuse a thread's function that
captures one, as it refuses a task now. Signals, other programs and stdin stay the main thread's.

**What stops, and when:**

- **Cancelling a thread's task stops its function at its next wait**, or the one it's in, as it does a task's: what it opened
  with `with` is closed, and nothing after the wait runs. So a `recv` or `time::sleep` on a thread no longer gives
  something special when it's cancelled. A function that only computes still has to ask `stop.requested()`.
- **Tasks it leaves going are finished first.** The thread's own task ends once they have, as a program does with those its top level
  leaves.

**What comes from other threads comes one way.** Each loop has an inbox, and one pipe that wakes it if it's waiting. A
file that's been read, a hash, a name looked up, a thread's job that's over, a channel that has a value: each is a letter to the loop that
asked for it. There were five pipes for these, each with a list and lock of its own, and all went to the main thread. One that isn't
waiting isn't woken, which saves writing to the pipe and reading it.

**As built**, what the runtimes keep is each thread's own (`PER_LOOP` in `net.c`, `files.c`, `crypto.c`, `cancel.c` and `sqlite.c`,
and the list of ready tasks) in programs that start threads, and in others it's as it was. `loop_test.c` runs six loops at once, with
ThreadSanitizer. Open files are the exception: their numbers are the
whole program's, with a lock, as one helper does what's asked of them, in order. So a `File` can go to another thread.

The example's server, the `hello` one, 20,000 files written and read, and 50,000 round trips between a thread and a task all take
what they took. Programs that wait for nothing compile to the same code.
Threads that run their loops changed little either. The example answers 17,900 searches a second with 32 connections, and 12,900 with 8,
where it was 17,600 and 13,300 on the same day. 50,000 round trips between a thread and a task take 1.46 s instead of 1.39. 20,000 files
written and read on 4 threads take 1.0 to 1.2 s, against 3.9 on one.

The first version of the pool answered only 10,400 with 32 connections. A burst of jobs started a thread for each, up to 30, and nothing
kept them all from computing at once. The limit is on how many run, for starting a thread and for taking a job.

**A thread's function is lowered as it'd be anywhere**, so one that waits is a coroutine. Its entry calls it, runs the
loop until nothing's left (`ThreadOp::Loop`), and puts the value in the thread's task, unless that's been cancelled by then. What was
opened and not closed is closed after that, connections kept for later among them.

- **Cancelling is a letter** to the loop that's running the function. All that the function starts belongs to one record
  (`ds_task_root`), and the letter cancels what's under it. That includes tasks nobody waits for (`let _ = ...`), which on the main thread
  go on whatever happens to who started them: a cancelled web server would otherwise wait for its idle connections to time out.
- **Threads that wait don't use up the pool.** It has as many places as processors, or 4, for threads that compute. One that's
  waiting in its loop gives up its place, and there can be 256 of those (fewer where a program can have few files open). When they
  wake, more can be running than there are processors, which the system shares out.
- **A thread can start threads**, whose values come back to its loop. `Stop.requested()` goes by the thread's own number, so an inner
  thread can ask the outer one's.
- **A task that waits for a channel keeps its thread's loop going**, as another thread may send. On the main thread it doesn't keep the
  program going, as before: once no thread is left, nobody will.
- **Files are read and written on the thread itself**, if it has nothing else to do meanwhile. Otherwise one helper would do it for all.
- **What's one thread's is refused by its type**: a task, and the library's `Connection`, `Listener`, `Socket`, `WebSocket`, `Db`,
  `Child`, `Reader` and `Stdin`, or anything with one in it, wherever it'd cross (captured, returned, sent, or at the top level).
- **Mbed TLS is compiled to be used by several threads** (`MBEDTLS_THREADING_C`), as its keys and random numbers are the whole program's.

### 2. A server asks for threads

```duckstruct nocheck
Server {}
  .post("/search", f(req: Request) = search(db, req).await)
  .threads(4)
  .listen("0.0.0.0:8080").await?
```

- `threads(n)` gives a server with the same `listen`, `listen_tls` and `listen_on`. Without `n`, it's one for each processor.
- It's a type of its own (`OnThreads`), so only a program that calls it has threads, and pays for counts that are safe between them.
  A setting would put them in every program with a server.
- **The first thread accepts, and gives each connection to the thread that has fewest.** With the system spreading them, or every thread
  accepting, 8 connections could well end up on 2 threads.
- These threads aren't from `thread`'s pool, which they'd fill for good. A handler can use `thread` as before, and what it returns comes
  back to the thread that asked.

What handlers capture is shared, so it has to be something that can be. A `Database` can't: one connection's transaction would have
other threads' queries in it. For that, each thread is given a server of its own making:

```duckstruct nocheck
for i in 0..4 { thread(f(stop) = with let db = open(path)? { api(db).listen_on(listener).await }) }
```

So a `Listener` can be shared, the one thing with a socket that can.

**As built**, all but the sockets is written in `http.ds`. Each thread has a channel of connections, and a `Shared` holds how many each
has. Under that:

- **Handing over a connection** takes its slot out of one loop's table and puts it in another's, with its TLS and all that has arrived
  (`send_connection`, `receive_connection` in `net.c`). What goes on the channel is a number. One that nobody takes is closed with the
  thread that sent it.
- **A listener has one handle on every thread.** The first time a thread uses it, it opens the same socket for itself, so each loop polls it
  as its own. Closing it on any thread closes it on all.
- **It can be captured, but not returned or sent.** The thread that made it is then sure to outlive those that use it, as a thread
  finishes what it started before it's done. So when it's done the listener can be closed, which a cancelled server needs.
- **A server's threads are apart from the pool** (`__thread_apart`), and used again by the next server.
- **A listener's certificate is counted** by those that use it. It was freed with the listener, though connections that were
  open still used it: with one thread too.
- **A kept connection to the program itself** is closed once a loop waits for nothing but threads. The client and the server at its
  two ends can be on different threads, and the program would run for 30 s more, until the client gave it up. (On one thread it was never
  kept.)

Requests a second for a server that only says `hello`, on 4 processors, which what asks is on too:

| | 8 connections | 32 |
|---|--:|--:|
| Without `threads` | 55,000 | 59,000 |
| `threads(1)` | 54,000 | 60,000 |
| `threads(2)` | 118,000 | 136,000 |
| `threads(4)` | 168,000 to 287,000 | 143,000 to 193,000 |
| Rust (axum), 4 threads | 110,000 to 125,000 | 151,000 to 158,000 |

With a handler that computes for some 100 µs, it's 10,000 without, and 40,000 with `threads(4)`.

### 3. `Shared`: one value that threads read together and change in turn

```duckstruct nocheck
use thread::{ shared, Shared }

let index: Shared<Index> = shared(index::empty(384))

let found = index.read(f(index) = index::search(index, wanted))
let replaced = index.change(f(index) = {
  let had = index.places.has(id)
  (index::put(index, id, vector, tags), had)
})
```

- `read` gives what the function returns. Any number of threads can be reading.
- `change` waits until none is, and is alone until it's done. The function gives the new value, and what `change` returns.
  Nothing else holds the value by then, so it's changed in place, as a keeper does now.
- `get` gives the value as it is, to keep: nothing copies it until the next change does. `set` replaces it. Rust programs
  use `ArcSwap` for that.
- **Neither function can wait**, or use any `Shared`: the first would hold a lock while other tasks run, and the second could wait for
  itself for ever. The compiler refuses the first, `sync` as well as `await`, in the function and in what it calls. (It
  can't look into a function that's only known when the program runs.) The second stops the program with an error, as it can
  depend on what's called.
- Waiting for a change blocks the thread, and so its other tasks: 0.2 ms for the example's. Rust's `RwLock` does the same.

This is state that changes, which the language has only had inside channels until now. A value still never changes under anyone: what `read`
gives a function is one value, from start to end. A keeper stays the better choice where a question has to wait, or where one change is made
of several steps.

**As built**, it's the one value in a channel of its own, with a count of who's reading (`ds_chan_enter`, `ds_chan_leave`). `read`
looks at the value where it is, and `change` takes it out, which is how it comes to be the only holder. All `Shared`s have one mutex
between them, held only while those counts change. They take turns: a change goes before those who come to read after it, and those who
waited meanwhile go before the next change, so neither can keep the other out.

**What it holds has to be known** where it's made, as something else takes its place later. `shared(State::Idle)` may be any
`State`, and `let names: Shared<[string]> = shared([])` any array of strings. The type checker gave a generic function's `T` only what
it knew of the argument: an empty array, or the one variant. Now it's what the result is declared, or any of the same enum, wherever a
channel in the result carries a `T` (`inference/carried.rs`). A `shared([])` that isn't declared is an error.

A channel that's quicker between threads was the other choice. 41,000 a second is mostly the system waking one thread for another, and
some of that can go. But one thread would still answer for all, and each search would still cross over twice.

### 4. A thread can read the program's top level, as it's set once

[threads.md](threads.md) refused it: a thread's function can't use a string, array or map of the top level. That's in the way
here, as any handler may use one. And it was worse than it looks: **a thread couldn't read JSON**, as the library has a table at its top level. The reference page says
that parsing is fine there.

It's safe if the value is set once, and before the thread starts. Both are always so:

- A `let` is set once: another of the same name is another value. Only the methods of an `impl` in a block are set
  again, each time the block runs, and those are refused.
- A function can't use a name that's set further down than itself, or be called before all it uses is there. So
  whatever a thread's function can name was set before it started.

Such values aren't counted by those who only read them already, and where they are, counts are safe between threads.

### 5. JSON is written once

`json(200, Results::to_json(...))` writes the value as text, reads that text back as a `Json`, and writes it again. With `encode`
instead, four servers answered 5 to 9% more. `http::json` takes any value, and writes it as `encode` does. That includes a `Json`, so programs
that have one don't change.

### 6. Not in this design

- **Threads that take connections from each other.** One that's given a few busy connections stays busier than the rest.
- **HTTP/2**, where one connection has many requests, which would then be on one thread.
- **More from `poll`.** It's asked about every socket each time, which costs more the more there are open. That's so on one thread as well.

## What changes

| | |
|---|---|
| `net.c`, `cancel.c`, `tasks.rs` | What's kept between calls becomes each thread's own, in programs that use this. Looking up names stays shared, with the answers going to the loop that asked |
| `thread.c`, `files.c`, `crypto.c` | A job that's done goes to the loop that started it, not always the main thread's |
| `channel.c` | A task waiting for a channel is woken on its own loop |
| `threads.rs` (lowering) | A thread's function that waits is lowered as a coroutine, which the thread runs its loop for, as `sync` does. Fewer refusals |
| `http.ds`, `net.ds` | `threads`, and giving a connection to another loop |
| New | `Shared` |

## What to expect

The example at about 20,000 searches a second with 8 connections, near Rust's 21,000. That's an estimate, from four servers that share
nothing. A search by itself should be quicker too, as it's no longer handed over: that was some 50 µs of 250.

**As built**, in turns on the same machine, best of 2: 19,900 searches a second with 8 connections, against 14,900 before and 22,800 for Rust.
At a quieter time, best of 5, it was 23,800 against Rust's 26,000. While vectors are replaced they're level. A search by itself took 230 µs
rather than 360. What's left is the work each request takes ([bench/vector-db](../../bench/vector-db/README.md)).

## Tests

- ThreadSanitizer over every program with threads, as now, with new ones: servers on several threads, tasks and `within` on a
  thread, channels between loops, `Shared` with many reading and changing.
- Every HTTP test program again with its server on threads (`servers_do_the_same_on_threads`), under ThreadSanitizer too.
- `http_threads.ds`: three requests that compute until all three have come, which they only do on three threads. `thread_listeners.ds`: a
  server and a database for each thread, on one listener.
- Break it on purpose: `Shared` without its lock, a list of ready tasks that two threads use, a channel that wakes the wrong loop.
- Programs without `threads` compile to the same machine code as before.
- The `hello` server and the example's, on 1, 2 and 4 threads.

## Steps

Each is of use by itself:

1. **Top-level values on threads, and JSON written once** (decisions 4 and 5). Small, and fixes what's documented to work. Built.
2. **`Shared`** (decision 3). Threads that search can use it as they are. Built.
3. **A loop for each thread** (decision 1). The large one, in two halves:
   1. The runtimes keep what's a loop's for each thread, with an inbox. Nothing to see from outside. Built.
   2. A thread's function that waits is a coroutine, and its thread runs its loop. What can't leave a loop is refused, from the same
      moment. Built.
4. **`Server.threads`** (decision 2), on top of it. Built.
5. **The example uses both**, and is measured against Rust again. Built.
