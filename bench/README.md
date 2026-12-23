# Duckstruct against Rust

The same programs written in both languages, timed side by side.

```bash
runt bench                               # everything: about a minute, once built
runt bench -- --only sort,fib            # some
runt bench -- --rounds 15 --json out.json   # more careful, keeping every time measured
```

`runt bench` builds `ds` with its LLVM backend first, which needs LLVM 22. With a `ds` built
already, `python3 bench/run.py --ds path/to/ds` does the rest.

## What's compared

Each benchmark is `duckstruct/<name>.ds` and `rust/src/bin/<name>.rs`:

| Benchmark | Mostly measures |
|---|---|
| `fib` | Calls |
| `collatz` | 64-bit integers in a loop |
| `mandelbrot` | Floats in a loop |
| `nqueens` | Bitwise operators and recursion |
| `nbody` | Float arithmetic on an array of structs |
| `spectral_norm` | A small function called in an inner loop, and float division |
| `matmul` | Arrays of arrays |
| `levenshtein` | Building arrays with `push`, and reading them by index |
| `sort` | The standard library's sort |
| `map_counts` | The standard library's map, with number keys |
| `map_text` | The same, with string keys |
| `map_update` | The same, with number keys and `update` |
| `words` | Building and splitting strings, and a map with string keys |
| `pipeline` | Going through an array in steps, a loop for each |
| `tally` | Counting in a loop, two things at once |
| `totals` | Adding up an array's numbers, some of them, and one array by another |
| `prices` | Making new arrays of numbers from others |
| `binary_trees` | Many small allocations |

The Rust columns:

- **Rust** is `cargo build --release` as it comes, against `ds compile` as it comes.
- **Rust, checked** is the same with `overflow-checks` on. A Duckstruct program always stops at
  an integer overflow, and a released Rust one by default doesn't, so the difference between
  the two columns is what that promise costs, and what's left against this one is the compiler's
  and the runtime's.
- **vs idiomatic** rows: `<name>.rs` does the same work as the Duckstruct program, step by step,
  as with a new row for each step of `levenshtein`. Where Rust would normally be written another
  way, changing things in place or borrowing, `<name>_idiomatic.rs` is that. It's what the
  language's immutable values cost, where the main row is how well they're compiled. The
  geometric means only count main rows.

## What keeps it fair

- Every version of a benchmark must print the same results, or the run fails.
- The size is a command-line argument, so neither compiler can work the answer out ahead of time.
- Both build for any processor of the machine's architecture, as both do by default
  (no `target-cpu=native`).
- The programs take turns, round by round, so a slow spell of the machine falls on all of them.
  The best time of each is used, as anything else running only ever adds time. Those whose middle
  run was over 10% slower are listed: close other programs and use more `--rounds`.
- Times are of the whole program, from start to exit.

Both standard libraries' maps hash with SipHash, keyed at random. Rust's doesn't keep the order
keys were added in, and Duckstruct's does.

## Results

Measured on 2026-12-23, with loops that feed each other merged, with rustc 1.97.0 (LLVM 22.1.6), on
a cloud machine (Intel Xeon, 2.30 GHz) shared with others. Its times move by 10% or so between runs,
and those of `map_counts`, `binary_trees` and `collatz` by more (`collatz` has taken from 210 to 320 ms,
with the same instructions in its loop). Compare them with a run of your own, not with each other
across machines.

| Benchmark | Duckstruct | Rust | Rust, checked | vs Rust | vs checked | Memory: Duckstruct | Rust |
|---|--:|--:|--:|--:|--:|--:|--:|
| fib | 194 ms | 187 ms | 370 ms | 1.04x | 0.52x | 2 MB | 2 MB |
| collatz | 284 ms | 140 ms | 229 ms | 2.03x | 1.24x | 2 MB | 2 MB |
| mandelbrot | 270 ms | 264 ms | 270 ms | 1.02x | 1.00x | 2 MB | 2 MB |
| nqueens | 202 ms | 162 ms | 178 ms | 1.25x | 1.14x | 2 MB | 2 MB |
| nbody | 171 ms | 163 ms | 163 ms | 1.04x | 1.05x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 171 ms | 137 ms | 137 ms | 1.25x | 1.25x | 2 MB | 2 MB |
| spectral_norm | 117 ms | 91 ms | 110 ms | 1.28x | 1.06x | 2 MB | 2 MB |
| matmul | 264 ms | 261 ms | 259 ms | 1.01x | 1.02x | 16 MB | 22 MB |
| levenshtein | 251 ms | 251 ms | 251 ms | 1.00x | 1.00x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 251 ms | 315 ms | 126 ms | 0.80x | 1.99x | 2 MB | 2 MB |
| sort | 54 ms | 65 ms | 65 ms | 0.83x | 0.82x | 47 MB | 25 MB |
| map_counts | 145 ms | 81 ms | 120 ms | 1.80x | 1.21x | 8 MB | 5 MB |
| &nbsp;&nbsp;vs idiomatic | 145 ms | 69 ms | 72 ms | 2.09x | 2.00x | 8 MB | 5 MB |
| map_text | 122 ms | 150 ms | 156 ms | 0.81x | 0.78x | 3 MB | 3 MB |
| &nbsp;&nbsp;vs idiomatic | 122 ms | 101 ms | 102 ms | 1.21x | 1.20x | 3 MB | 3 MB |
| map_update | 108 ms | 105 ms | 108 ms | 1.03x | 1.00x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 108 ms | 83 ms | 89 ms | 1.30x | 1.22x | 2 MB | 2 MB |
| words | 81 ms | 146 ms | 150 ms | 0.55x | 0.54x | 27 MB | 95 MB |
| &nbsp;&nbsp;vs idiomatic | 81 ms | 67 ms | 68 ms | 1.20x | 1.19x | 27 MB | 15 MB |
| pipeline | 134 ms | 121 ms | 122 ms | 1.11x | 1.10x | 6 MB | 9 MB |
| &nbsp;&nbsp;vs idiomatic | 134 ms | 84 ms | 91 ms | 1.61x | 1.48x | 6 MB | 4 MB |
| binary_trees | 136 ms | 212 ms | 216 ms | 0.64x | 0.63x | 62 MB | 50 MB |

Geometric mean vs Rust: 1.04x

Geometric mean vs Rust, checked: 0.91x

What's behind the larger gaps:

- **`collatz`**: the checks for integer overflow keep LLVM from working out both arms of its `if`, and
  which one is next can't be guessed. The table is from before the compiler did that itself (see
  [cheaper-checks.md](../docs/design/cheaper-checks.md)). On another machine, it went from 306 ms to 179,
  where Rust takes 148.
- **`fib` and `binary_trees`, against checked Rust**: their last call is a loop here (see
  [range-analysis.md](../docs/design/range-analysis.md)), and isn't in Rust where additions are checked.
- **`nqueens`**: the overflow checks, then the frame pointers that backtraces are read with, which
  every function that calls another keeps. Without them it's about 12% quicker, and
  `binary_trees` 4%. `fib`, `collatz` and `spectral_norm` are no different.
- **`map_counts`**: mostly waiting for memory. A lookup reads a slot, then an entry somewhere else,
  where Rust's map, which doesn't keep the order keys were added in, has them closer together.
- **`words`, the other way**: the loop over them makes each word as it comes to it (see
  [split-loops.md](../docs/design/split-loops.md)), where the first Rust version makes an array of
  them all. The idiomatic one makes no strings at all, only slices of the text, so it's the one to
  compare with.
- **`pipeline`**: the table is from before a loop with a `where` was merged with the one that reads it
  (see [effects.md](../docs/design/effects.md)). Now none of its three arrays is made, as none is by
  Rust's iterators. On another machine, it went from 208 ms to 136 ms.
- **`prices`** isn't in the table, being newer than it. On another machine it takes 43 ms, where
  Rust takes 38, and 246 with overflow checks, for the same reason as `totals`. (With arrays of
  20,000 Rust took longer than `ds`, but only as its allocator gave their memory back each time.)
- **`totals`** isn't in the table, being newer than it. On another machine it takes 41 ms, where
  Rust takes 35, and 302 with overflow checks. The numbers' sizes are looked at, and the check is
  made after each 1,024. That also finds that prices and counts are small, which makes multiplying
  them quicker than Rust can.
- **`tally`** isn't in the table, being newer than it. On another machine it takes 26 ms, as Rust does,
  and Rust with overflow checks 571 ms. The check is made once, before the loop (see
  [cheaper-checks.md](../docs/design/cheaper-checks.md)).
- **`spectral_norm`**: the table is from before its checks were made once too, for the first round and
  the last. On another machine, it went from 121 ms to 91 ms, where Rust takes 96.
- **`sort`, the other way**: integers go by a radix sort (`sort.c`), where Rust's sort compares
  them. That takes as much memory again as the array while it runs.
- **`levenshtein`, idiomatic**: Rust's own two builds differ by more than twice, the *checked* one
  being faster. The gap between Rust and Rust isn't Duckstruct's to explain, so don't read much
  into this row.

## Adding one

Write `duckstruct/<name>.ds` and `rust/src/bin/<name>.rs`, reading the size as the others do and
printing something that depends on all of the work, then give `<name>` a size in `run.py`'s
`SIZES`: one that takes a few tenths of a second.
