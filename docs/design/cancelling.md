# Cancelling tasks

Status: built, all four steps. This is phase 3 of [async.md](async.md).

## Goal

```duckstruct nocheck
use time::{ within }
use http::{ Client, Server, Timeouts }

// Gives up after two seconds, and the request stops.
let got = within(2000, client.get("/slow")).await
match got {
  Result::Ok(value) => print(value?.status),
  Result::Err(error) => print(error.message()),   // took longer than 2000 ms
}

// A handler gets ten seconds, then the client is answered with a 503.
let server = Server {}.timeouts(Timeouts { handler: 10000 })
```

A server limits every wait on its client, but not on its own handlers: one that waits for
something that never comes holds its connection for ever.

## What you'd write

| | What it does |
|---|---|
| `sleep(ms)` | a task that finishes after `ms` milliseconds |
| `within(ms, task)` | waits for `task`: `Ok` with its value, or after `ms` an `Err(TookTooLong)`, with `task` cancelled |
| `with let x = e { ... }` | runs the block with `x`, and closes `x` when the block ends, however it ends |
| `Timeouts { handler }` | how long a server's handlers may take |

`sleep` and `within` are in a new module, `time`, on both backends. `TookTooLong { ms }`
implements `Error`, so `within(2000, read(path)).await??` works: one `?` for the time, one
for the read.

There's no `cancel(task)`. The `first([...])` async.md planned came later, on the same
machinery, as `task::race` ([below](#race)).

## Decisions

### 1. `with let`, which closes what it opens

```duckstruct nocheck
f ask(address: string, question: string) =
  with let conn = connect(address).await? {
    conn.write_text(question).await?
    conn.read_line().await?
  }
```

Without something like it, cancelling would leave things open. A cancelled task stops at an
`await`, and never reaches a `conn.close()` further down.

**The problem is there today, with `?`.** Tried on Linux: 100 calls of a function like this
one, with `conn.close()` as its last line and a server that hangs up, leave 100 sockets
open. Closing before the `?` leaves none, but nothing reminds you to.

- **It closes however the block ends:** at the end, at a `?`, at a `break`, or when
  cancelled. If opening fails, there's nothing to close, and the block doesn't run.
- **It gives the block's value**, so it can be a function's body, as above.
- **Anything with a `close()` works:** a method of that name that takes nothing, whatever
  trait it's from. `Connection`, `Listener`, `Socket` and sqlite's `Db` have one already.
  A value without one is an error that says so. A union works if each member has one.
- **`close()` can't give a `Task`**, as a task that's been cancelled can't wait for it. That's
  an error too. Any other value it gives is ignored.
- **The name is only there in the block.** Nested ones close from the inside out.
- **Closing it yourself first is fine** for those four: closing again does nothing. A
  `close()` of your own should allow it.
- **`with` is still a name everywhere else.** It means this only right before `let` on the
  same line, as `opaque` does before `struct`. Programs that use it as one still work.

Your own struct can stand for something to undo, not just something to close:

```duckstruct nocheck
struct Transaction { db: Db }
trait Closes { f close(self); }
impl Closes for Transaction { f close(self) = self.db.exec("rollback") }
// After a commit there's nothing to roll back.
f begin(db: Db) = { db.exec("begin")?; Transaction { db } }

with let t = begin(db)? {
  db.run("update accounts set owed = owed - ? where id = ?", [10, 1])?
  db.exec("commit")?
}
```

The first draft of this had a `defer` statement instead. This shows what's open and for how
long, can't be put in the wrong place, and can't be forgotten half way down a function. What
it gives up is running any expression at all, and the code is one step further in.

What it can't catch: the value can still be used after it's closed, if the block gives it or
hands it to a task it lets go. For those four, that's a `Closed` error when it happens.

### 2. What cancelling a task stops

- **It stops at an `await`,** the one it's waiting at, or the next one it comes to. What's
  after it never runs, other than closing what a `with let` opened. Work that never waits
  can't be stopped: there is one thread, and it's busy.
- **The tasks it started are cancelled too,** in the same way, except those it let go:
  `let _ = log(...)`, or a call on a line of its own. Those are the ones nobody would wait
  for, and they go on, as now.
- **Other tasks aren't,** even if it's waiting for one. If a handler waits for a task the
  program started once and shares, its time running out doesn't take that away from the
  others.

So `within(2000, fetch_all())` stops the five requests `fetch_all` started, and lets the log
line it wrote finish.

### 3. Waiting for a task that was cancelled

```duckstruct nocheck
let job = work()
let first = within(100, job).await   // too long: `job` is cancelled
let again = job.await                // and now?
```

There's no value to give. The task that waits is cancelled too, and so on up. If that
reaches the top level, the program ends with status 1 and says `waited for a task that was
cancelled`. `within` is where it stops: it gives its `Err`.

The other choice is for every `await` to give a `Result`, which would make all async code
pay for a case that's nearly always a mistake.

### 4. A handler's time is unlimited unless you say

`Timeouts { handler: 0 }` is the default, unlike the other three, which limit what a client
can do to the server. A handler is the program's own, and stopping it halfway can leave
something half done. When it runs out, the answer is `503 Service Unavailable`, the
connection is closed, and the request is named on stderr, as a handler's `Err` is.

## How it works

### Stopping a task

**Natively**, an `await` is followed by a check: if the task has been cancelled,
what its `with let`s opened is closed, and it ends without a value. That's how `?` already
leaves a function, by a branch of its own, and the ownership pass already releases what's held on each branch. So a
cancelled task leaks nothing, and no new way of freeing a coroutine is needed.

A task's `done` gets a third value, cancelled, beside not done and done. What waits on it is
woken as ever, and sees which it was.

**In JavaScript**, a promise can't be stopped, so the function has to stop itself. Its
`await`s go through the runtime, which throws once the task is cancelled. Blocks and
`match`es, which are functions there, pass that on as they do for `?`, and `with let` is a
`try` with a `finally`.

**Both only in programs that can cancel.** One that never reaches `within` is compiled as it
is now: plain `await`s in JavaScript, no checks natively. Leaving it out natively works as
it does for TLS.

### Which tasks are whose

Each task knows the one that was running when it was started, and the ones it started. The
runtime keeps which is running: set when one starts or goes on, and put back when it waits.
When a task finishes, those it started that are still going pass to the one that started it,
since its value may hold them.

A call whose value isn't used is marked when it's compiled, and its task belongs to nobody.

### What a task is waiting for

Cancelling a task that's waiting on the system has to end that wait:

| Waiting for | What happens |
|---|---|
| `sleep` | forgotten |
| a read, or a connection to accept | taken off its queue; the connection is as it was, and what has arrived stays for the next read |
| a write | the same if none of it has been sent. If part has, the connection can't be used again, and every later use is `Closed` |
| a connection being made, or TLS's handshake | closed |
| a name being looked up | its answer is dropped, as when it takes too long now |
| a file | it can't be stopped once started: a write may still happen. Its answer is dropped |

A `within` gives up only when no result is on its way. Otherwise what a read had just taken from
a connection, or a connection just made, would be lost if the time was up at the same moment.

### The timer

`sleep` goes in the `net` runtime (`net.c`), which already waits for the nearest of many
deadlines. The timers are a heap, as a server with a limit on its handlers sets one for each
request. A program that uses `time` is linked with it. In JavaScript it's `setTimeout`.

That also closes the gap noted in [targets.md](targets.md): nothing on both backends gives a
task that stays unfinished for a while, so some tests of tasks only run natively.

### In `http`

- The client opens its connection in a `with let`, so a request that's cancelled closes it.
  One it keeps for the next request is already given up by then, so closing it does nothing.
- The server runs a handler, middleware included, in `within` when there's a limit.

`idle`, `request`, `response` and the client's `timeout` stay as they are: they're deadlines
in the runtime, which need no extra tasks.

## Tests

- **`with let`:** each way out of the block: the end, `?` in it and in what opens, `break`,
  nested ones, and in a loop's body each time round. With a struct of the program's own, a
  union, and something with no `close()` or one that gives a task. `with` as a name, beside
  it. The sockets counted above, left at none.
- **Cancelling**, on both backends: at the first, a middle and the last `await`; inside a
  block, a `match` and a loop; tasks started in an array, let go, shared, and held in a
  result; waiting for a cancelled one, up to the top level; one that finishes just in time.
- **Each wait in the table**, natively.
- **Memory:** `live=0` for all of them. This is what's most likely to go wrong.
- **`http`:** a handler out of time, beside others that aren't; its client's connection
  closed; a cancelled request's connection closed.
- **Speed:** a program with many `await`s, with and without `within` in it.

## Steps

Each is a branch with its tests and docs, and is useful without the next.

1. **`with let`**, on both backends, and in the client and the docs' examples. Done. It's a
   block of `let x = e`, then `Expr::Closing`, which holds the body and the call that closes
   `x`. JavaScript writes that as `try` and `finally`; natively the call is made on each way
   out, as it's lowered.
2. **`time::sleep`**, on both backends. Done. (`time::now` came later: the system's clock, which
   `sleep` and `within` don't use natively, as it can be set.)
3. **Cancelling and `within`**, natively and in JavaScript. Done. Natively it's `cancel.c`,
   which keeps a record for each running task, and `Op::Suspend`, `Op::Stopped` and
   `Op::TaskResult` in place of `Op::Await`; a program is lowered once to see whether it can
   reach `within`, and again with those if so. In JavaScript it's `js/tasks.js`. `within`
   gives its `Err` once what it cancelled has ended, so what that opened is closed by then.
   An `await` costs about 17 ns more natively in a program that can cancel.
4. **`Timeouts { handler }`.** Done. The handler and its middleware run as one task in
   `within`, when there's a limit. `http` now always contains `within`, so every server is a
   program that can cancel: that's half a microsecond more for each request without a
   limit, and a microsecond with one (100,000 requests from 50 clients in the same program:
   0.77 s before, 0.81 s, and 0.86 s).

## Later

- **`first([...])`**: the first to finish, with the rest cancelled.
- **`cancel(task)`**, if something needs to stop work for another reason than time. Done
  after: `task::cancel`, in [channels.md](channels.md).
- **Scopes that wait for the tasks started in them**, and fail if one does. Which tasks are
  whose is the part they'd need, and this builds it. Done after: `task::group`, in
  [task-groups.md](task-groups.md).

## `race`

`task::race(tasks)` waits for whichever of `tasks` ends first, gives its value, and cancels
the others (issue #62). It's in a module of its own, `task`, rather than the prelude: `first`
read as the first element as much as the first to finish.

- **It's `within` with many tasks and no timer.** It's written over one leaf,
  `__task_race(tasks)`, a task that ends when the first of them does and gives its index as
  `n`. `race` then awaits that one, which has ended, for its value.
- **A record is used again** for a later task, up to 1,024 of them on each thread: every task has one, though few are ever
  cancelled. It took `dgit` 58 for each commit it went through, and 8 to 11% of the time.
- **Natively** (`cancel.c`) the leaf is a race record: each task in it has a `racer` on its
  record. The first to end (`ds_task_ended`) takes every racer of that race off its task,
  cancels the other tasks, and queues the leaf's end with its index, so the losers go on, and
  close what they opened, before whoever waits for the race. Cancelling the leaf cancels all
  of them. A task that has ended already when it's put in wins at once, and one put in a
  race that's over is cancelled. MIR lowers the call to an `Op::Race` and an `Op::RaceAdd` for
  each element in a loop, taking the task out of a union element the way `await` on an array
  does, so tasks of different result kinds can race.
- **In JavaScript** (`js/tasks.js`) it's a leaf that settles when the first promise does; it
  cancels the others' tasks and waits for those with code of their own to end, for the same
  order.
- **With no tasks** nothing could win: the program ends with a message, as `__stop` does.
- **In a blocking version** (`sync`) the tasks are values already, and the first wins.

## Converted tasks

Natively, a task whose result has another kind than where it's kept (a `Task<i32>` in a
`Task<number>` field) is wrapped in one that waits for it and converts its value. Cancelling
the wrapper used to leave the task it waits for running, as that wasn't one it had started:
`http`'s streamed bodies ran into it. The wrapper now adopts that task when it starts
(`ds_task_adopt` in `cancel.c`), so cancelling it cancels the task it stands for.
`tests/programs/cancel_converted_task.ds` races and times out one.
