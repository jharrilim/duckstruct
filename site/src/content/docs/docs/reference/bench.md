---
title: bench
description: Timing your own code, without the compiler working out the answer ahead of time.
tableOfContents:
  maxHeadingLevel: 4
---

Timing your own code, without the compiler working out the answer ahead of time.

```duckstruct nocheck
use bench::{ hidden }
```

**Backends:** both. In JavaScript, [`hidden`](#hidden) does nothing.

```duckstruct
use bench::{ hidden }
use time::{ monotonic }

let started = monotonic()
for _ in 0..1000 { let sorted = hidden(hidden([5, 3, 1, 4, 2]).sort()) }
let took = monotonic() - started
print("${took * 1000.0} ns a round")   // e.g. 15.4 ns a round
```

Build what you time with `--release`, as `ds run --release` does.

## Index

### Functions

| Name | Description |
| --- | --- |
| [`hidden`](#hidden) | Returns `value`, with nothing known about it. |

## Functions

### `hidden`

```duckstruct nocheck
f hidden<T>(value: T): T
```

Returns `value`, with nothing known about it. The compiler works out [what it
can](../../concepts/compile-time-evaluation/) while it compiles, and leaves out work whose result
nothing uses. That makes a program quick, and a timing of it mean nothing. Three uses keep the
work there:

- **Around what goes in:** `hidden([5, 3, 1]).sort()` is sorted as the program runs, where
  `[5, 3, 1].sort()` is `[1, 3, 5]` before it starts.
- **Around what comes out:** `hidden(total(xs))` counts as using the total, so it's added up.
- **Around what stays the same from one round of a loop to the next:** `total(hidden(xs))` is
  added up in each round, where `total(xs)` may be added up once, ahead of the loop. For a function,
  `hidden(body)()` does this for everything `body` captured.

Only the value is hidden. The work of making it still counts: `hidden([5, 3, 1])` in a loop makes
an array in each round.

A number written without a type gets the one it has on its own, so `hidden(2)` is an `i32`. Write
`hidden(2.0)` for an `f64`. For an enum, which variant it is is hidden too.

```duckstruct
use bench::{ hidden }

print([5, 3, 1].sort())           // [1, 3, 5]
print(hidden([5, 3, 1]).sort())   // [1, 3, 5]
```

## See also

- [`time::monotonic`](../time/#monotonic), the clock to time with.
- [Compile-time evaluation](../../concepts/compile-time-evaluation/), for what's worked out ahead of time.
