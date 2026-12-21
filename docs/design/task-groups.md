# Task groups: a scope that waits for its tasks

Status: built, on both backends (issue #63).

## Goal

A task started and not awaited goes on until it ends, whoever started it. A request handler
that starts two jobs has no way to say "wait for both, and if one fails, stop the other and
clean up". `within` cancels what it started, and `race` cancels the losers, but nothing waits
for a set of tasks and fails as one.

```duckstruct nocheck
use task::{ group, Group }

match group(f(g: Group<FetchError>) {
  g.start(fetch(a))
  g.start(fetch(b))
  "both"
}).await {
  Result::Ok { value } => print(value),    // both ended with `Ok`
  Result::Err { error } => print(error),   // one failed: the other was cancelled first
}
```

## What you'd write

| | What it does |
|---|---|
| `group(f(g: Group<E>) { ... })` | runs the block, then waits for every task started in `g` |
| `g.start(task)` | puts a `Task<Result<_, E>>` in the group: `true`, or `false` once it has ended |
| `g.spawn(task)` | puts it in the group, and returns a `Task<V>` for its `Ok` value, to await in the block |

`group` returns a `Task<Result<T, E>>`: `Ok` with the block's value once every task has ended
with `Ok`, or the first `Err` one ends with.

## Decisions

### 1. The block is the scope

Everything the block starts, in the group or not, is started inside the group's own task.
So when one fails, cancelling that one task cancels all of it, the way `within` and `race`
already cancel what a task started ([cancelling.md](cancelling.md#which-tasks-are-whose)).
Nothing new is needed to know which tasks are whose.

### 2. Only `Result`s go in, of one error type

`start` takes a `Task<Result<_, E>>`, and every task in the group has the same `E`. That's
what makes "the first `Err`" a value the group can return. A task that gives something
else has no way to fail, so there's nothing to put it in a group for: it can be started in
the block, and is cancelled with the rest if one fails.

### 3. The block says the error type

`group(f(g: Group<FetchError>) { ... })`. Nothing else can say it: the tasks are started
inside the block, after the group exists. Without it, `g`'s type is learned from its uses,
and the call is refused with help that says how to write it:

```text
error[type::argument]: this argument doesn't fit `group`'s `body` parameter
  = help: say what `g` is, as its uses don't: `f(g: Group<...>) ...`
```

### 4. First error wins, after the rest are cancelled

When a task ends with `Err`, the rest are cancelled, each closing what its `with let`s opened,
before `group` returns the `Err`. That's the same order as `race` and `within`.

### 5. Tasks can start more tasks in the group

A task in the group can be handed `g` and start more in it. The group waits for those too: it
counts what's been started each time one ends, and ends when none is left.

### 6. Starting after the end cancels the task

`g` can be kept past the group's end (returned from the block, say). `start` then returns
`false` and cancels the task, as nothing would wait for it.

### 7. A spawned task's handle gives its value, never its error

`g.spawn(task)` returns a task for `task`'s `Ok` value. On `Err` that task never ends: the
group is failing, and cancels the block that waits on it, as Kotlin's `async` does inside a
`coroutineScope`. So the block only handles success; the group's `Err` is where the error goes.
A handle that gave the task's `Result` would make the block match on an error the group
already handles, and would be no more than `g.start(task)` then `task.await`.

### 8. Cancelling the group cancels everything in it

A `group` inside a `within` that runs out of time, inside a `race` that's lost, or given to
`cancel` stops the block and every task it started.

## How it works

`group` is written in Duckstruct, in `task`, with channels and `race`:

- A `Group<E>` holds three channels: one counting what's started, one for each `Ok`, and one
  for the errors.
- `start` counts the task and starts a watcher, which awaits it and sends to the `Ok` or the
  error channel.
- `spawn` starts it the same way, and returns a second task awaiting it. On `Err` that one waits
  on a channel nothing sends to, until it's cancelled with the block.
- The block runs in a task of its own. When the block ends, that task waits until as many
  `Ok`s have come as tasks were started (`__settle`), then gives `Ok` with the block's value.
- `group` races that task against one waiting for the first error. Whichever loses is
  cancelled: an error cancels the block's task, and with it everything started under it.
- **Natively**, a channel needs to know what it carries where it's made, but inside `group`'s
  own code `E` isn't known. The error channel is made by a leaf, `__task_errors(body)`, which
  takes its type from the block's annotated parameter. In JavaScript it's an ordinary
  channel.
- A channel made without a type can now be converted to one with a type natively, for struct
  values built from one.

## Tests

`tests/programs/task_group.ds`, on both backends:
- all tasks succeed;
- one fails: the others are cancelled and closed before the `Err`;
- an empty group;
- a task in the group starting more in it;
- a task's own children cancelled with it;
- nested groups;
- the group cancelled by a `within`;
- starting after the end;
- `spawn`: values of two types awaited, a failing one, one never awaited, and one after the end.

A checker test covers the help for an unannotated block.

## Later

- `g.spawn(task)`, returning a handle to await inside the block. Done after: `Group.spawn`,
  returning a task for the value (decision 7).
- Threads (#32) in a group, joined when it ends. Done after: `thread::thread`'s task is a task
  like any other, and a failing group waits for its threads to stop ([threads.md](threads.md)).
