# Async: tasks, `await` and `sync`

Status: phase 1 (files) done on both backends: syntax, the checker (`Task`, inferred
async-ness, `await` on arrays and objects, `sync`), JavaScript (async functions, blocking
`name__sync` versions, `fs/promises`), and on LLVM, async functions as coroutines, the
scheduler, blocking versions for `sync`, and file reads and writes on a helper thread.
Next: phase 2 (network), planned in [net.md](net.md), after `bytes` ([bytes.md](bytes.md)).

## Goal

Let programs wait for slow operations (files first, the network later) without blocking
everything else, on both backends. Programs should also be able to run any of these
operations synchronously when that's simpler, without the API existing twice.

## The model at a glance

```duckstruct
use file::{ read }

f load_config(path) {
  let text = read(path).await?      // pauses here until the file is read
  text.trim()
}

let config = await load_config("app.cfg")         // a Task, awaited
let job = read("big.txt")                         // started now; a Task of a Result
let [a, b] = await [read("a.txt"), read("b.txt")] // wait for both
let quick = sync load_config("other.cfg")         // the same function, run blocking
let big = await job
```

- **`Task<T>`** is a running piece of work that will produce a `T`. Calling an async
  function starts it at once (eager, as in C# and JavaScript) and gives its task.
- **`await`** marks every point where code pauses. It gives the task's value. It comes
  before the value (`await x`) or after it (`x.await`, for chains:
  `read(p).await.trim()`); the two mean the same.
- **Functions aren't marked async.** A function is async when its body contains an
  `await`; the checker infers it, as it infers parameter types. Callers see a `Task`.
- **Leaving out `await` is fire-and-forget**: the work still runs.
- **`sync`** runs an async call to completion, blocking, and gives its value directly.
- **One thread** runs every task: they take turns, never in parallel.
- **The program ends when every task has finished**, as Node does, so fire-and-forget
  work isn't cut off.

## Why this model

- **Both backends.** JavaScript can only pause inside `async` functions, so pausing
  anywhere (Go, Haskell's green threads) would mean compiling every function as async.
  State machines (C#, Rust, JavaScript engines internally) map onto JavaScript's own
  `async`/`await` directly, and onto LLVM as a transform in MIR.
- **Visible pauses.** Every pause is a written `await`. Since calling without `await`
  means fire-and-forget, the two must look different anyway.
- **No colouring by hand.** In C# or JavaScript, using `await` means marking the function
  `async`, and then every caller. Here async-ness is inferred and propagates by itself;
  only the pauses are written.
- **Eager, not lazy.** Rust's futures do nothing until polled, so an unawaited call never
  runs. Eager tasks make fire-and-forget natural and match JavaScript.
- **One thread.** Reference counts stay plain integers (see
  [memory-management.md](memory-management.md)), and there are no data races to reason
  about. With immutable values, tasks share almost nothing anyway. Work that keeps the processor busy
  goes to the `thread` module instead, natively, which copies what it's given
  ([threads.md](threads.md)).

## Types

- `Task<T>` is a built-in type, PascalCase because it's an object with state rather than a
  primitive value. It's written like any generic type (`x: Task<string>`, `f wait<T>(t:
  Task<T>): Task<T>`) and usually inferred. An async function's result annotation is what
  its calls give (`f load(p): Task<string>`); annotating it with the value's type is an
  error suggesting `Task<...>`. Its runtime form stays built in (a promise; LLVM's task
  block), rather than a struct.
- A function whose body contains an `await` is async: calling it gives `Task<R>`, where
  `R` is its body's type. Its callers become async only if they `await` it.
- `await e`: `e` must be a `Task<T>`; the result is `T`. It takes off one task and no more: an async
  function that ends with a task it doesn't await gives a `Task<Task<T>>`, whose `await` gives the
  `Task<T>`.
  - `await` on an array of tasks waits for all of them and gives an array of their
    values, in order; on an object, an object of their values under the
    same keys. Arrays and objects in it are waited for too, however deep; a struct or a tuple
    isn't. Values that aren't tasks pass through unchanged.
  - `await` on something that can't be a task warns: "this isn't a `Task`; `await` does
    nothing here", pointing at the value.
- Using a `Task<T>` where a `T` is needed (`read(p).trim()`, `read(p) + "!"`) is an error
  with help: "add `await` to wait for the value".
- A `Task` whose result is discarded is fine (fire-and-forget); no warning.
- `await` is allowed at the top level: the program's top level is the first task.

## `sync`: running async code blocking

`sync e` evaluates the call `e` blocking and gives its value, not a task.

- Functions are already compiled once per combination of argument types. `sync` adds a
  blocking variant: in it, every `await` is a direct call to the blocking variant of what
  it awaits, and calls without `await` run to completion before the next line (there's
  nothing to run them alongside), and give a task that's done: so a function gives the same however
  it's run.
- Built-in I/O functions declare both implementations, waiting and blocking. Files have
  both on both backends. Something with no blocking form (a network request on
  JavaScript) makes `sync` an error naming the call that can't block.
- `sync` on a call that isn't async warns, as `await` does.
- Tasks made in the call's arguments (`sync f(g())`) are run blocking too. One that's
  already running can only be waited for natively, where the blocking version runs the
  scheduler until it's done. In JavaScript giving one to the call is an error
  (`type::sync`), and one it gets from elsewhere (a global) ends the program, checked at
  each `await` in a blocking version.

## Errors

Reading and writing give `Result`s (`Task<Result<string, FileError>>`), designed in
`docs/design/errors.md`. A fire-and-forget task's `Result` is ignored, which warns unless
written `let _ = ...`. Scopes that wait for and fail with their tasks are still open.

## JavaScript

- An async function is emitted as `async function`; `await` as `await`.
- A promise can't give another, or anything with a function `then`: it waits for that and gives what
  that does. So where an async function may return one, it returns a `Kept` of it (`kept` in
  `js/values.js`), which what awaits it takes the value out of (`given`). Which places those are goes by
  the type, so a function that returns a number, say, is written as ever.
- `await` on an array is `await Promise.all([...])`; on an object, the same over its
  values, rebuilt under the same keys.
- Top-level `await` needs the output to be an ES module, or a top-level
  `(async () => { ... })()` wrapper in CommonJS. The wrapper keeps the current output
  format; Node keeps running until pending work finishes, so "the program ends when every
  task has finished" holds.
- `file::read` and `file::write` use `fs/promises`; their blocking variants
  `readFileSync`/`writeFileSync`. This is the JavaScript backend's first real file I/O:
  today `read` is a stub returning `""`, and `use file::{ read }` emits a call to an
  undefined `read`.
- The blocking variant of a function is a second emitted function (`name__sync`) when a
  program uses `sync` on it (a module emits one for each of its async functions). Only a
  named top-level function has one: running an async function *value* (a parameter, a
  closure) blocking throws when the program runs.
- **What pauses is written as statements** (`statements` in `js/mod.rs`): a block, `if`, `match` or loop whose value is
  returned, named or given to another of those. Elsewhere such an expression is a function that's called at once, and
  JavaScript only has `await` in the function itself. An `async` one that's awaited did, but going on after it takes another
  turn, so programs printed in another order than natively. It also took nearly twice as long.
- **Inside another expression**, as in `g(if c { f().await } else { 0 })`, it still has to be a function. Then it's a
  generator, which the one it's in goes through with `yield*`, and that takes no turn. The one it's in is a generator too,
  and `Values.task` awaits what it gives. That takes some 7 times as long for a call, so it's only done there.
- **An array or object of tasks** is awaited one after another, as natively (`Values.waitEach`). `Promise.all` takes as
  many turns for two tasks as for ten.
- In a program that can cancel tasks (`time::within`, `task::race`), an `await` takes two turns in JavaScript, and what
  ends a `within` comes sooner than natively. So their output can still differ in order.
- The file leaves are module-private built-ins of `file` (`__io_read`, `__io_write`),
  which `read` and `write` await; backends implement them by name.

## LLVM

### Async functions as coroutines

An async function version is an **LLVM coroutine** (`llvm.coro.*`, switched-resume
lowering, as C++20 coroutines and Swift use), marked in MIR (`Function::coroutine`). LLVM's
coroutine passes, part of the optimization pipeline, do the state-machine transform: a
heap frame holding what lives across each suspension, and a resume function that switches
on the suspension point. MIR stays straight-line code, so the ownership pass needs only
two rules: a coroutine owns its parameters (its caller carries on once it first suspends),
and `await`'s result is read out of the task, so it's `dup`ed like a field.

- **Calling** a coroutine creates its task (count 2: one for the caller, one the
  coroutine keeps until it finishes, so fire-and-forget work completes), runs the body to
  its first suspension, and returns the task. The task is also the coroutine's *promise*
  (a frame slot LLVM treats as escaping); otherwise LLVM would assume, on the path that
  resumes, that nothing else could have changed it.
- **`await t`** (`Op::Await`) always gives other tasks a turn, as JavaScript's does: it
  registers the coroutine on `t`, or queues it at once if `t` is done, and suspends. Once
  resumed it reads `t`'s result. This also makes output order match JavaScript.
- **Finishing**: the body's value is stored in the task, which is marked done, its
  waiters are queued in the order they came, and the coroutine releases its reference and frees its frame.
- **Ending with itself**: `keep(asks, next).await`, last of all in `keep`, goes back to the
  function's start with those arguments (`loop_awaits` in `mir/recursion.rs`), in any build. As a
  call it left a task and its frame waiting in every round, so one that answers a channel for as
  long as the program runs took more memory for each answer. It has to be the function itself: two
  that end with each other still do, and so does any in JavaScript. All the rounds are one task, so
  it ends without a turn for each of them, which JavaScript's takes.
- `await` on an array or object awaits each task in it, one after another (a loop over an
  array of tasks; each field of an object). Tasks whose results have different layouts, or
  an array mixing tasks with other values, give an array of the join of the results.

### Tasks and the scheduler

- A `Task` (`Kind::Task`) is a counted block whose payload is `{ done, waiters, result }`;
  dropping the last reference drops the result (`llvm::tasks`).
- A built-in **scheduler** (generated into the program, no external dependency) is a
  queue of coroutine handles ready to resume. A top level that awaits is itself a
  coroutine (`ds_top`); `main` starts it, then runs the queue until it's empty (`ds_run`),
  so the program ends when every task has.
- **What the system has finished** (timers, reads) is handed over one at a time, and the queue runs in between. Of two
  timers that are due, all that the first one's code does at once comes before the second's, as in JavaScript.
- **`sync`** calls the blocking version of an async function (`name__sync`), lowered with
  `await` taking values directly, as on JavaScript. A task that reaches blocking code
  anyway (from a non-async function that returns one) is waited for by running the queue
  until it's done (`ds_run_until`).

### File I/O

Operating systems can't wait on regular files (`epoll` always reports them ready), so,
as libuv does, file operations go to a **helper thread** that does the blocking call
(`llvm::io`). In async code, `file::read`/`file::write` (`Op::ReadFileAsync`,
`Op::WriteFileAsync`) create a task and hand the helper a job holding the path, contents
and task. The helper starts with the first job (`pthread_create`) and runs the stdlib's
blocking `f_read`/`f_write`; a mutex guards the job lists, and condition variables wake
the helper (work to do) and the main thread (work done). When nothing is ready to run,
the scheduler waits for finished jobs (`ds_io_wait`), puts each result in its task and
finishes it, waking what waits on it.

Reference counts are only changed on the main thread: it takes references to the path,
contents and task for a job and releases them when the job is done, so the helper only
reads (and the strings, held twice, are never updated in place). The helper's read
allocates its string; the memory report's counters are atomic for that.

The blocking variants (for `sync`) call the C library directly.

## Phases

1. **Files.** `Task`, `await` (including arrays and objects), inferred async-ness, `sync`,
   top-level `await`; async and blocking `file::read`/`file::write` on both backends;
   the MIR state-machine transform, scheduler and file helper thread.
2. **Network.** Sockets in the scheduler (`epoll` on Linux, `kqueue` on macOS), and an
   API (connections first, HTTP later). Revisit whether to link libuv into the runtime
   then.
3. **Later, with error handling:** scopes that wait for the tasks started in them, a
   "first to finish" (`first([...])`, built as `task::race`, see
   [cancelling.md](cancelling.md#race)), and `for await` over streams.

## Decisions

- **`Task`**, PascalCase: lowercase names are for primitive values.
- **Prefix `await`**, not postfix `.await`.
- **Inferred async**, no `async` keyword on functions.
- **Eager tasks**; fire-and-forget by leaving out `await`.
- **`sync`** for blocking calls, rather than a blocking `wait()` on tasks (impossible on
  JavaScript, and reentrant on LLVM) or a `_sync` twin of every function.
- **One thread**; the program ends when all tasks have.
- **No external dependency** in phase 1: a built-in scheduler and file helper thread.
- **Errors** are out of scope for now.
