---
title: time
description: Waiting for a while.
---

The `time` module is for waiting. It works with both backends.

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
