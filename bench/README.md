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

Measured on 2026-12-22 at `88eb33a`, with rustc 1.97.0 (LLVM 22.1.6), on a cloud machine (Intel
Xeon, 2.30 GHz) shared with others. Its times move by 10% or so between runs, and those of
`map_counts` and `binary_trees` by more (`binary_trees` took from 0.9x to 1.2x as long as Rust's
that day). Compare them with a run of your own, not with each other across machines.

| Benchmark | Duckstruct | Rust | Rust, checked | vs Rust | vs checked | Memory: Duckstruct | Rust |
|---|--:|--:|--:|--:|--:|--:|--:|
| fib | 432 ms | 199 ms | 441 ms | 2.17x | 0.98x | 2 MB | 2 MB |
| collatz | 225 ms | 157 ms | 248 ms | 1.44x | 0.91x | 2 MB | 2 MB |
| mandelbrot | 284 ms | 298 ms | 297 ms | 0.96x | 0.96x | 2 MB | 2 MB |
| nqueens | 216 ms | 171 ms | 187 ms | 1.26x | 1.15x | 2 MB | 2 MB |
| nbody | 182 ms | 174 ms | 176 ms | 1.05x | 1.04x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 182 ms | 144 ms | 146 ms | 1.26x | 1.25x | 2 MB | 2 MB |
| spectral_norm | 124 ms | 97 ms | 117 ms | 1.28x | 1.07x | 2 MB | 2 MB |
| matmul | 282 ms | 283 ms | 282 ms | 1.00x | 1.00x | 17 MB | 22 MB |
| levenshtein | 266 ms | 267 ms | 266 ms | 1.00x | 1.00x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 266 ms | 335 ms | 134 ms | 0.80x | 1.99x | 2 MB | 2 MB |
| sort | 73 ms | 82 ms | 81 ms | 0.89x | 0.89x | 47 MB | 25 MB |
| map_counts | 165 ms | 91 ms | 150 ms | 1.81x | 1.10x | 8 MB | 5 MB |
| &nbsp;&nbsp;vs idiomatic | 165 ms | 78 ms | 81 ms | 2.11x | 2.04x | 8 MB | 5 MB |
| map_text | 129 ms | 163 ms | 169 ms | 0.79x | 0.77x | 3 MB | 3 MB |
| &nbsp;&nbsp;vs idiomatic | 129 ms | 109 ms | 109 ms | 1.19x | 1.19x | 3 MB | 3 MB |
| map_update | 118 ms | 116 ms | 117 ms | 1.01x | 1.00x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 118 ms | 89 ms | 96 ms | 1.32x | 1.22x | 2 MB | 2 MB |
| words | 149 ms | 170 ms | 174 ms | 0.88x | 0.86x | 125 MB | 95 MB |
| &nbsp;&nbsp;vs idiomatic | 149 ms | 73 ms | 74 ms | 2.05x | 2.02x | 125 MB | 15 MB |
| binary_trees | 423 ms | 341 ms | 353 ms | 1.24x | 1.20x | 62 MB | 50 MB |

Geometric mean vs Rust: 1.15x

Geometric mean vs Rust, checked: 0.99x

What's behind the larger gaps:

- **`fib` and `collatz`**: mostly the checks for integer overflow, as the checked column shows.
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
