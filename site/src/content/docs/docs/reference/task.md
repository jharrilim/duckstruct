---
title: task
description: Waiting for whichever of several tasks ends first, with the rest cancelled.
tableOfContents:
  maxHeadingLevel: 4
---

Waiting on several tasks together.

```duckstruct nocheck
use task::{ race }
```

**Backends:** both.

```duckstruct
use task::{ race }
use time::{ sleep }

f mirror(name: string, ms: number) = {
  sleep(ms).await
  name
}

print(race([mirror("far", 200), mirror("near", 10), mirror("farther", 300)]).await)   // near
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`race`](#race) | Waits for whichever of `tasks` ends first, and returns what it returns. |

## Functions

### `race`

```duckstruct nocheck
f race<T>(tasks: [Task<T>]): Task<T>
```

Waits for whichever of `tasks` ends first, and returns what it returns. The others are
**cancelled**.

- **It's the first to end that wins, not the first in the array.** One that has ended already
  wins at once; of several that have, the first in the array.
- **The others are cancelled as [`within`](../time/#what-cancelling-does) cancels a task:**
  each stops at an `await`, closes what it opened with `with let`, and cancels the tasks it
  started. That's done before `race` returns its value.
- **Cancelling the race cancels them all**: one inside a `within` that runs out of time, say.
- **The tasks can return different kinds of values**: racing a `Task<number>` and a
  `Task<string>` returns a `number` or a `string`.
- **A task that ends in failure still wins.** Its `Err` is the value: `race` doesn't wait for
  the next one. To give up on a slow one, put it in a `within`.

Awaiting one of the losers afterwards is waiting for a task that was cancelled: the task that
does it is cancelled too, and at the top level the program stops.

**Stops the program** when `tasks` is empty, as nothing could win.

```duckstruct
use task::{ race }
use time::{ sleep }

struct Download { from: string }
trait Closes { f close(self); }
impl Closes for Download { f close(self) = print("stopped " + self.from) }

f fetch(from: string, ms: number) = with let d = (Download { from }) {
  sleep(ms).await
  "from " + from
}

print(race([fetch("a", 100), fetch("b", 5), fetch("c", 100)]).await)
// stopped b
// stopped a
// stopped c
// from b
```

## See also

- [`time`](../time/): `sleep`, and `within` for giving up on a task that takes too long.
