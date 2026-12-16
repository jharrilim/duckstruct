---
title: time
description: What time it is, waiting for a while, and giving up on a task that takes too long.
---

The `time` module is for waiting, for not waiting too long, and for asking what time it is. It works with both backends.

```duckstruct
use time::{ sleep }

f countdown(from: number) = for n in 0..from |0| |done| {
  print(from - n)
  sleep(10).await
  done + 1
}

countdown(3).await   // 3, 2, 1, a hundredth of a second apart
print("lift off")
```

## `now`

`now()` gives the time as a number: how many milliseconds have passed since 1970 began, in
UTC. Take one from another to see how long something took:

```duckstruct
use time::{ now, sleep }

let start = now()
sleep(50).await
let took = now() - start
print(took >= 45 && took < 5000)   // true
```

- It's a whole number of milliseconds, the same as JavaScript's `Date.now()`. Divide by 1000
  for the seconds most other systems count in.
- It's the system's clock, which can be set, or corrected, while a program runs. So a later
  `now()` can be a little smaller than an earlier one. To wait, use `sleep` or `within`, which
  that doesn't affect in a native program.
- It's an ordinary call, with no `await`.

## `sleep`

`sleep(ms)` gives a [task](../../async/) that finishes `ms` milliseconds from now, and gives
nothing. Await it to wait; other tasks go on meanwhile:

```duckstruct
use time::{ sleep }

f after(ms: number, name: string) = {
  sleep(ms).await
  print(name)
}

// All three wait at the same time, so this takes 30 milliseconds and not 60.
[after(30, "third"), after(10, "first"), after(20, "second")].await
```

- It never finishes early, and can be late: a task goes on when the one that's running next
  waits.
- Timers due at the same time finish in the order they were started.
- `sleep(0)`, or less, finishes on the next turn, after the tasks that are ready now.
- The program runs until its last `sleep` is over, waited for or not.
- `sync sleep(ms)` stops everything for that long. In JavaScript that keeps the processor
  busy, and a page doesn't respond meanwhile.

## `within`

`within(ms, task)` waits for a task, but no longer than `ms` milliseconds. It gives a task of
a `Result`: `Ok` with the task's value, or `Err` with a `TookTooLong`, and then the task has
been **cancelled**.

```duckstruct
use time::{ sleep, within }

f cook(minutes: number) = {
  sleep(minutes * 10).await
  "${minutes} minutes"
}

for minutes in [1, 50] {
  match within(100, cook(minutes)).await {
    Result::Ok { value } => print(value),             // 1 minutes
    Result::Err { error } => print(error.message()),  // took longer than 100 ms
  }
}
```

`TookTooLong { ms }` implements `Error`. For a task that gives a `Result` of its own, use one
`?` for the time and one for the task: `within(2000, read(path)).await??`.

The task has to give a value. One that ends in `print(...)` doesn't; end it with another, such
as `true`.

### What cancelling does

- **The task stops at an `await`**: the one it's at, or the next one it comes to. Work that
  never waits can't be stopped.
- **What it opened with [`with let`](../../syntax/#closing-what-you-open-with-let) is closed**, before
  `within` gives its `Err`. Nothing else after that `await` runs, so use `with let` for
  anything that has to be closed or undone.
- **The tasks it started are cancelled too**, and close what they opened first.
- **A task it let go isn't**: `let _ = save(note)`, or a call on a line of its own. Nor is a
  task that was started elsewhere, even if it's waiting for it.

```duckstruct
use time::{ sleep, within }

struct Job { name: string }
trait Closes { f close(self); }
impl Closes for Job { f close(self) = print("stopped " + self.name) }

f work(name: string) = with let job = (Job { name }) {
  sleep(1000).await
  print("never printed")
  1
}
f both() = with let job = (Job { name: "both" }) {
  let parts = [work("left"), work("right")]
  parts.await
}

match within(20, both()).await {
  Result::Ok { value } => print("done"),
  Result::Err { error } => print(error.message()),
}
// stopped left
// stopped right
// stopped both
// took longer than 20 ms
```

**Waiting for a task that was cancelled** cancels the one that waits, as there's no value to
go on with. At the top level, the program ends with status 1 and says `waited for a task that
was cancelled`.

What becomes of something a cancelled task was waiting for, in a native program:

| Waiting for | What happens |
|---|---|
| `read`, `accept`, `receive` | The connection is as it was. What arrives later is there for the next one. |
| `write` | The same, if none of it has been sent. If some has, the connection can't be used again: later uses give `Closed`. |
| `connect` | The connection is closed. |
| a file | It can't be stopped once it has started, so a write may still happen. |

In a function called with `sync`, there are no tasks, so `within` has no limit to enforce: it
always gives `Ok`.
