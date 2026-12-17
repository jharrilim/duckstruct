# Random values: the `random` module

Status: built.

Asked for in [jharrilim/duckstruct#10](https://github.com/jharrilim/duckstruct/issues/10), for
random bytes and UUIDs; built with the few things nearly every program that wants randomness
needs on top of them. The user docs are `site/src/content/docs/docs/reference/random.md`.

## The API

```duckstruct nocheck
use random::{ bytes, uuid, int, float, choice, shuffle }

bytes(n: i32): bytes
uuid(): string                      // version 4, lowercase, with hyphens
int(low: i32, high: i32): i32       // low up to, not including, high
float(): f64                        // 0 up to, not including, 1
choice<T>(xs: [T]): Option<T>
shuffle<T>(xs: [T]): [T]
```

## Decisions

- **One source, the system's secure one, and no seeding.** `getentropy` natively (as the
  runtime's WebSocket masking and map seeding already use), `crypto.getRandomValues` in the
  browser. With nothing weaker on offer, an id or a salt can't be made with the wrong one by
  mistake. A seeded generator, if tests ever want one, would be a separate value
  (`Rng::seeded(n)`) with the same functions, not a switch on this one.
- **`uuid()` is in `random`,** not a `uuid` module: it's a few lines over `bytes(16)`. A
  `uuid` module makes sense if other versions (v7, for ids that sort by time) are wanted.
- **`int` leaves out `high`,** as `low..high` does, so `int(0, xs.length())` is a position.
  It gives an `i32`, the type of lengths and positions. An empty range stops the program, as
  indexing past the end does: there's no value to give, and `Option` would make every die
  roll a `match`.
- **`choice` gives an `Option`,** since an empty array is an ordinary input.
- **No bias anywhere.** `int` draws 32 bits and draws again above the largest multiple of the
  range's size; `float` takes 53 bits; `shuffle` is Fisher-Yates.
- **`shuffle` works on positions in a map.** Arrays can't be changed in place, so the swaps
  are recorded in a map of the positions that moved, and the result is read through it.
- **Written in duckstruct over two leaves.** `__random_bytes(n)` reads `n` bytes straight
  from the system, for `bytes`. `__random_u32()` gives 32 bits from a small buffer of the
  same, refilled as it runs out (256 bytes natively, as `arc4random` and `websocket.c` do;
  4096 in the browser): a draw a call took about 2 µs, and a million `int`s now take about
  0.03 s natively and 0.3 s in the browser. Either leaf says when the system gave nothing,
  and the module stops the program, rather than give values that aren't random.
- **Never worked out when compiling.** The leaves are unknown to the checker, so nothing
  drawn folds, and two calls stay two calls. `programs.rs`'s
  `random_is_never_worked_out_when_compiling` checks that with every argument written out.

## Later

- `sample(xs, k)`, weighted choice, and ranges of other number types, when a program needs
  them: each is a few lines over `int`.
- A seeded generator, as above.
