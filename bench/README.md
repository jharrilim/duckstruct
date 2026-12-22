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

Measured on 2026-12-22 at `bb7f6a4`, with rustc 1.97.0 (LLVM 22.1.6), on a cloud machine (Intel
Xeon, 2.30 GHz) shared with others. Its times move by 10% or so between runs, and those of
`map_counts`, `binary_trees` and `collatz` by more (`collatz` took from 210 to 320 ms that day, with
the same instructions in its loop). Compare them with a run of your own, not with each other across machines.

| Benchmark | Duckstruct | Rust | Rust, checked | vs Rust | vs checked | Memory: Duckstruct | Rust |
|---|--:|--:|--:|--:|--:|--:|--:|
| fib | 246 ms | 201 ms | 403 ms | 1.23x | 0.61x | 2 MB | 2 MB |
| collatz | 308 ms | 152 ms | 262 ms | 2.03x | 1.18x | 2 MB | 2 MB |
| mandelbrot | 285 ms | 281 ms | 286 ms | 1.02x | 1.00x | 2 MB | 2 MB |
| nqueens | 215 ms | 177 ms | 190 ms | 1.21x | 1.13x | 2 MB | 2 MB |
| nbody | 191 ms | 175 ms | 186 ms | 1.09x | 1.02x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 191 ms | 148 ms | 148 ms | 1.29x | 1.28x | 2 MB | 2 MB |
| spectral_norm | 125 ms | 96 ms | 117 ms | 1.29x | 1.06x | 2 MB | 2 MB |
| matmul | 313 ms | 299 ms | 286 ms | 1.05x | 1.10x | 16 MB | 22 MB |
| levenshtein | 266 ms | 265 ms | 268 ms | 1.01x | 0.99x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 266 ms | 332 ms | 131 ms | 0.80x | 2.04x | 2 MB | 2 MB |
| sort | 58 ms | 72 ms | 71 ms | 0.82x | 0.83x | 48 MB | 25 MB |
| map_counts | 151 ms | 86 ms | 128 ms | 1.77x | 1.18x | 8 MB | 5 MB |
| &nbsp;&nbsp;vs idiomatic | 151 ms | 77 ms | 77 ms | 1.97x | 1.97x | 8 MB | 5 MB |
| map_text | 129 ms | 162 ms | 166 ms | 0.80x | 0.78x | 3 MB | 3 MB |
| &nbsp;&nbsp;vs idiomatic | 129 ms | 107 ms | 109 ms | 1.20x | 1.19x | 3 MB | 3 MB |
| map_update | 116 ms | 113 ms | 117 ms | 1.02x | 1.00x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 116 ms | 89 ms | 94 ms | 1.31x | 1.24x | 2 MB | 2 MB |
| words | 137 ms | 156 ms | 160 ms | 0.88x | 0.85x | 125 MB | 95 MB |
| &nbsp;&nbsp;vs idiomatic | 137 ms | 71 ms | 73 ms | 1.92x | 1.89x | 125 MB | 15 MB |
| binary_trees | 148 ms | 234 ms | 244 ms | 0.63x | 0.61x | 62 MB | 50 MB |

Geometric mean vs Rust: 1.08x

Geometric mean vs Rust, checked: 0.93x

What's behind the larger gaps:

- **`collatz`**: mostly the checks for integer overflow, which keep LLVM from working out both arms
  of its `if` and choosing one.
- **`fib` and `binary_trees`, against checked Rust**: their last call is a loop here (see
  [range-analysis.md](../docs/design/range-analysis.md)), and isn't in Rust where additions are checked.
- **`nqueens`**: the overflow checks, then the frame pointers that backtraces are read with, which
  every function that calls another keeps. Without them it's about 12% quicker, and
  `binary_trees` 4%. `fib`, `collatz` and `spectral_norm` are no different.
- **`map_counts`**: mostly waiting for memory. A lookup reads a slot, then an entry somewhere else,
  where Rust's map, which doesn't keep the order keys were added in, has them closer together.
- **`sort`, the other way**: integers go by a radix sort (`sort.c`), where Rust's sort compares
  them. That takes as much memory again as the array while it runs.
- **`levenshtein`, idiomatic**: Rust's own two builds differ by more than twice, the *checked* one
  being faster. The gap between Rust and Rust isn't Duckstruct's to explain, so don't read much
  into this row.

## Adding one

Write `duckstruct/<name>.ds` and `rust/src/bin/<name>.rs`, reading the size as the others do and
printing something that depends on all of the work, then give `<name>` a size in `run.py`'s
`SIZES`: one that takes a few tenths of a second.
