---
title: Async
description: Tasks, await and sync.
---

Reading a file takes time. Duckstruct lets a program wait for it without stopping
everything else, using tasks.

## Tasks and `await`

Calling an async function starts its work and gives a `Task`: a value that will be
ready later. `await` pauses until it is, and gives the value:

```duckstruct
use file::{ read, write }

(await write("note.txt", "  remember the milk  "))?
let text = (await read("note.txt"))?
print(text.trim())
```

Reading and writing can fail, so their values are `Result`s, and `?` takes them apart
(see [Errors](../errors/)). The [`file`](../reference/file/) reference has the
details of `read`, `write` and their errors.

You don't mark functions as async. A function that uses `await` is async, and calling it
gives a task too:

```duckstruct
use file::{ read, write }

f load(path) {
  let text = (await read(path))?
  text.trim()
}

(await write("name.txt", " Ada "))?
print("hello, " + (await load("name.txt"))?)
```

One `await` gives one task's value. A function that awaits something, and then ends with a task it
doesn't await, gives a task of that task, so end it with `.await` when its callers want the value:

```duckstruct
use time::{ sleep }

f work(n: number) = { sleep(1).await; n * 2 }
f started(n: number) = { sleep(1).await; work(n) }
f finished(n: number) = { sleep(1).await; work(n).await }

print(started(4).await)         // Task
print(started(4).await.await)   // 8
print(finished(4).await)        // 8
```

Annotations write a task's type as `Task<T>`. An async function's result annotation is
what its calls give, so `load` above would be declared
`f load(path: string): Task<Result<string, FileError>>`.

`await` also comes after a value, as `.await`, which reads left to right in a chain:
`read(path).await?.trim()` waits for the file, takes its contents out of the `Result`,
then trims them. The two forms mean the same thing; the rest of this page uses `.await`.

Using a task where its value is needed is an error that suggests `await`:

```duckstruct fails
use file::{ read }

let shout = read("name.txt") + "!"
```

## Waiting for several at once

Each call starts its task straight away, so starting several before awaiting them lets
them run at the same time. `await` on an array (or object) of tasks waits for all of
them, however deep in it they are, and gives their values in the same shape:

```duckstruct
use file::{ read, write }

write("a.txt", "first").await?
write("b.txt", "second").await?
let [a, b] = await [read("a.txt"), read("b.txt")]
let both = await { a: read("a.txt"), b: read("b.txt") }
print(a? + " " + b? + " " + both.b?)
```

To wait for only the first of them to finish, use [`race`](../reference/task/), from the
`task` module. The others are cancelled:

```duckstruct
use task::{ race }
use time::{ sleep }

f answer(from: string, ms: number) = { sleep(ms).await; "from " + from }
print(race([answer("east", 50), answer("west", 5)]).await)   // from west
```

To wait for a time rather than for work, use [`sleep`](../reference/time/), from the `time`
module.

## Giving up on a task

[`within`](../reference/time/#within), also from `time`, waits for a task, but only so long.
After that the task is cancelled: it stops at its next `await`, what it opened with `with let`
is closed, and the tasks it started stop too:

```duckstruct
use file::{ read }
use time::{ within }

match within(2000, read("big.txt")).await {
  Result::Ok(value) => print(value?.length()),
  Result::Err(error) => print(error.message()),   // took longer than 2000 ms
}
```

To stop a task for another reason, a Stop button say, [`cancel`](../reference/task/#cancel)
from `task` cancels it the same way, and returns once it has stopped:

```duckstruct
use task::{ cancel }
use time::{ sleep }

f work() = {
  sleep(1000).await
  print("never printed")
}

let job = work()
print(cancel(job).await)   // true
```

## Waiting for a group of tasks

[`group`](../reference/task/#group) runs a block that starts tasks in a group, and waits for
all of them. If one ends with an `Err`, the rest are cancelled and that `Err` is what the
group returns. The block says what the group's errors are, in its parameter's type:

```duckstruct
use task::{ group, Group }
use time::{ sleep }

struct Failed { step: string }

f step(name: string): Task<Result<string, Failed>> = {
  sleep(10).await
  Result::Ok(name)
}

print(group(f(g: Group<Failed>) {
  g.start(step("download"))
  g.start(step("resize"))
  "all done"
}).await)   // Result::Ok("all done")
```

When the block needs a task's value, [`spawn`](../reference/task/#groupspawn) puts the task in
the group and returns a task for its `Ok` value. If it fails, the group fails, so the block
only handles success:

```duckstruct nocheck
print(group(f(g: Group<Failed>) {
  let file = g.spawn(step("download"))
  "resized " + file.await
}).await)   // Result::Ok("resized download")
```

## Sending values between tasks

A [channel](../reference/task/#channel-1) is where tasks send each other values: one task
`send`s, and another waits for them with `recv`, in the order they were sent. `recv` returns
`Option::None` once the channel is closed and empty. Say what a channel carries where it's
kept:

```duckstruct
use task::{ channel }
use time::{ sleep }

f ticks(out: Channel<string>) = {
  for word in ["tick", "tock"] {
    sleep(10).await
    out.send(word)
  }
  out.close()
}

let clock: Channel<string> = channel()
let _ = ticks(clock)
print(clock.recv().await)   // Option::Some("tick")
print(clock.recv().await)   // Option::Some("tock")
print(clock.recv().await)   // Option::None
```

## Fire and forget

Leaving out `await` starts the work and carries on without waiting for it. The program
ends only once every task has finished, so the work isn't cut short:

```duckstruct
use file::{ write }

let _ = write("log.txt", "saved in the background")
print("carrying on")
```

Nothing looks at the `Result` of work left running like this, so a failure would go
unnoticed: `let _ =` says that's intended (without it, there's a warning).

## Running async code blocking with `sync`

`sync` runs an async call to completion before going on, and gives its value directly,
not a task. It works on any async function, including your own, so there's no need for
blocking copies of them:

```duckstruct
use file::{ read, write }

f load(path) {
  let text = read(path).await?
  text.trim()
}

(sync write("config.txt", " debug "))?
let config = (sync load("config.txt"))?
print(config)
```

Tasks started in the call's arguments are run the same way, so `sync f(g())` works when `f`
takes a task. With the JavaScript backend, that's as far as it goes: nothing else can happen
during a `sync` call, so it can't wait for a task that's already running. Use `await` for
that:

```duckstruct nocheck
let job = work(1)
print(sync double(work(1)))   // fine: `work(1)` is started by this call
print(sync double(job))       // an error in JavaScript: `job` is already running
print(double(job).await)      // fine
```

## How tasks run

Tasks run one at a time on a single thread, taking turns while they wait, so they never
run in parallel and can't interfere with each other. (On the LLVM backend, the reading
and writing itself happens on a helper thread when other tasks are waiting, so they run meanwhile.)

So a task that computes for a long time without waiting holds up every other. In a native
build, [`thread`](../reference/thread/) runs a function on another thread instead, beside
the tasks, and returns a task for what it returns:

```duckstruct
use thread::{ thread }

f fib(n: number): number = if n < 2 { n } else { fib(n - 1) + fib(n - 2) }
f fib_on_a_thread(n: number) = thread(f(stop) = fib(n))

print(fib_on_a_thread(25).await)   // 75025
```

The function shares what it captures, and can wait and start tasks, which are its own thread's. It can't use another
thread's tasks and connections: see [What a thread can use](../reference/thread/#what-a-thread-can-use). Threads and tasks
send each other values on channels: see [`thread`'s Channels](../reference/thread/#channels).
