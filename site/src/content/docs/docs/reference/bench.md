---
title: bench
description: Benchmarks, and timing code without the compiler working out the answer ahead of time.
tableOfContents:
  maxHeadingLevel: 4
---

Benchmarks, and timing code without the compiler working out the answer ahead of time.

```duckstruct nocheck
use bench::{ hidden, case, group, after }
```

**Backends:** both, so that a file with benchmarks in it still compiles for a page. `ds bench` only runs native
programs, and in JavaScript [`hidden`](#hidden) does nothing. See [Targets](../../cli/#targets).

Most benchmarks are written `bench "name" { ... }`, with only `hidden` from here. [Benchmarking](../../benchmarking/)
is about writing and running them.

```duckstruct
use bench::{ hidden, case, group }

bench "sort five" { hidden([5, 3, 1, 4, 2]).sort() }

bench group("sort", f() {
  let xs = for i in 0..1000 { i * 7919 % 1000 }
  case("a thousand", f() = xs.sort())
})
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`after`](#after) | Calls `body` once the group's benchmarks are done. |
| [`case`](#case) | Adds a benchmark that times `body`. |
| [`group`](#group) | Adds a group of benchmarks, which `body` adds. |
| [`hidden`](#hidden) | Returns `value`, with nothing known about it. |

## Functions

### `after`

```duckstruct nocheck
f after(body: f(): _)
```

Calls `body` once the group's benchmarks are done. The last one added runs first. It isn't timed, and can wait for
tasks. It returns nothing.

Use it to clean up what a [`group`](#group) made, rather than `with let`, which would close its value before the
benchmarks had run.

### `case`

```duckstruct nocheck
f case(name: string, body: f(): _)
```

Adds a benchmark that times `body`. It runs once the function that adds it is done, so `case` returns nothing.

It does what `bench "name" { ... }` does, from inside a [`group`](#group) or a function of your own. What `body`
captured is hidden in each round, and so is what it returns, as if by [`hidden`](#hidden).

If `body` stops the program, or returns `Result::Err` or `Option::None`, the benchmark fails.

**Stops the program** when it's called by a benchmark that's running, inside `with let`, or by a test.

```duckstruct
use bench::{ case, hidden }

f sizes(name: string, body: f(_): _) {
  for n in [10, 1000] {
    let xs = for i in 0..n { i * 7919 % 1000 }
    case("${name} of ${n}", f() = body(xs))
  }
}

bench sizes("sort", f(xs) = xs.sort())
```

### `group`

```duckstruct nocheck
f group(name: string, body: f(): _)
```

Adds a group of benchmarks, which `body` adds. `body` is called when the group's turn comes, and can wait for
tasks. Its benchmarks run after it, named `group > case`. Nothing in `body` itself is timed, so it's the place to
make what they share. `group` returns nothing.

**Stops the program** when it's called by a benchmark that's running, or inside `with let`.

```duckstruct
use bench::{ group, case, after }

bench group("lookup", f() {
  let squares = for i in 0..1000 |[:]| |m| m.set("${i}", i * i)
  after(f() { print("done") })
  case("there", f() = squares.get_or("500", 0))
  case("missing", f() = squares.get_or("none", 0))
})
```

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

`ds bench` does the last two for you. In a loop of your own, all three are needed:

```duckstruct
use bench::{ hidden }
use time::{ monotonic }

let started = monotonic()
for _ in 0..1000 { let sorted = hidden(hidden([5, 3, 1, 4, 2]).sort()) }
let took = monotonic() - started
print("${took * 1000.0} ns a round")   // e.g. 15.4 ns a round
```

Build a program that times itself with `--release`, as `ds run --release` does.

## See also

- [Benchmarking](../../benchmarking/), for `ds bench` and what its times mean.
- [`time::monotonic`](../time/#monotonic), the clock to time something yourself with.
- [Compile-time evaluation](../../concepts/compile-time-evaluation/), for what's worked out ahead of time.
