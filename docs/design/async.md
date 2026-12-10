# Async: tasks, `await` and `sync`

Status: phase 1 in progress. Done: syntax, the checker (`Task`, inferred async-ness,
`await` on arrays and objects, `sync`), JavaScript (async functions, blocking
`name__sync` versions, `fs/promises`), and the `file` module on both backends. Until
LLVM has state machines and a scheduler, it runs a task to completion when it starts:
`Task<T>` is `T`'s kind, and `await` and `sync` give the value as it is.

## Goal

Let programs wait for slow operations (files first, the network later) without blocking
everything else, on both backends. Programs should also be able to run any of these
operations synchronously when that's simpler, without the API existing twice.

## The model at a glance

```duckstruct
use file::{ read }

f load_config(path) {
  let text = await read(path)        // pauses here until the file is read
  text.trim()
}

let config = await load_config("app.cfg")         // a Task, awaited
let job = read("big.txt")                         // started now; a Task<string>
let [a, b] = await [read("a.txt"), read("b.txt")] // wait for both
let quick = sync load_config("other.cfg")         // the same function, run blocking
let big = await job
```

- **`Task<T>`** is a running piece of work that will produce a `T`. Calling an async
  function starts it at once (eager, as in C# and JavaScript) and gives its task.
- **`await`** (prefix) marks every point where code pauses. It gives the task's value.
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
  about. With immutable values, tasks share almost nothing anyway.

## Types

- `Task<T>` is a built-in type, PascalCase because it's an object with state rather than a
  primitive value. Structs don't take type parameters, so `Task<...>` is built-in only for
  now; it's usually inferred, and appears in hovers and error messages.
- A function whose body contains an `await` is async: calling it gives `Task<R>`, where
  `R` is its body's type. Its callers become async only if they `await` it.
- `await e`: `e` must be a `Task<T>`; the result is `T`.
  - `await` on an array of tasks waits for all of them and gives an array of their
    values, in order (`Promise.all`); on an object, an object of their values under the
    same keys. Values that aren't tasks pass through unchanged.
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
  nothing to run them alongside).
- Built-in I/O functions declare both implementations, waiting and blocking. Files have
  both on both backends. Something with no blocking form (a network request on
  JavaScript) makes `sync` an error naming the call that can't block.
- `sync` on a call that isn't async warns, as `await` does.

## Errors

Duckstruct has no error values yet. In this design a failed operation behaves as it does
today (`file::read` of a missing file gives `""`). Error handling (result values, what a
failed fire-and-forget task does, scopes that wait for and fail with their tasks) is a
separate design.

## JavaScript

- An async function is emitted as `async function`; `await` as `await`.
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
- An immediately-called function the output uses to evaluate statements inside an
  expression (a block, `match`, `for`) is `async` and awaited when its body pauses.
- The file leaves are module-private built-ins of `file` (`__io_read`, `__io_write`),
  which `read` and `write` await; backends implement them by name.

## LLVM

### Async functions as state machines

An async function version is lowered in MIR to:

- a **frame**: a counted heap block holding its state number, its parameters, and every
  variable live across an `await`;
- a **resume function** `(frame) -> poll`: it switches on the state number to continue
  after the last `await`, runs to the next `await` or the end, and either records the new
  state and returns "pending", or stores the result and returns "done".

The transform runs on MIR after lowering: `await` becomes a terminator that splits the
block; liveness (already computed for the ownership pass) says which variables move into
the frame. The frame is reference counted like any other value, and its fields are
`dup`ed and `drop`ped by kind, so the ownership pass covers tasks without special cases.

### Tasks and the scheduler

- A `Task` is a counted block: its frame, a done flag, its result, and the tasks waiting
  on it.
- A built-in **scheduler** (generated into the program, no external dependency) keeps a
  queue of ready tasks. `main` runs the top-level task, then loops: run ready tasks, and
  when none are ready, wait for I/O to complete. It exits when no tasks remain.
- `await t` on a finished task continues immediately; otherwise the current task
  registers itself on `t` and returns pending; finishing `t` makes its waiters ready.

### File I/O

Operating systems can't wait on regular files (`epoll` always reports them ready), so,
as libuv does, file operations go to a **helper thread** that does the blocking call and
posts the result back to the scheduler's queue (a pipe the scheduler waits on). Only the
helper's own buffers cross threads; reference counts are only touched on the scheduler's
thread.

The blocking variants call the C library directly, as `file::read` does today.

## Phases

1. **Files.** `Task`, `await` (including arrays and objects), inferred async-ness, `sync`,
   top-level `await`; async and blocking `file::read`/`file::write` on both backends;
   the MIR state-machine transform, scheduler and file helper thread.
2. **Network.** Sockets in the scheduler (`epoll` on Linux, `kqueue` on macOS), and an
   API (connections first, HTTP later). Revisit whether to link libuv into the runtime
   then.
3. **Later, with error handling:** scopes that wait for the tasks started in them, a
   "first to finish" (`first([...])`), and `for await` over streams.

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
