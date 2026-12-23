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
  (no `target-cpu=native`). `ds` has some loops again for x86-64 processors with AVX2 and with AVX-512,
  and the program picks as it runs. `cargo` doesn't do that by default.
- `ds`'s programs ask Linux for large pages for blocks of 4 MB or more, which Rust's don't. Here only `sort`
  and `words` have any (see [large-pages.md](../docs/design/large-pages.md)).
- The programs take turns, round by round, so a slow spell of the machine falls on all of them.
  The best time of each is used, as anything else running only ever adds time. Those whose middle
  run was over 10% slower are listed: close other programs and use more `--rounds`.
- Times are of the whole program, from start to exit.

Both standard libraries' maps hash with SipHash, keyed at random. Rust's doesn't keep the order
keys were added in, and Duckstruct's does.

## Results

Measured on 2026-12-23, best of 13 rounds, with rustc 1.97.0 (LLVM 22.1.6), on a cloud machine (Intel
Xeon, 2.10 GHz, with AVX-512) shared with others. Its times move by 10% or so between runs, and those of
`map_counts`, `binary_trees` and `collatz` by more (`collatz` depends on where its loop lands in memory
too). Compare them with a run of your own, not with each other across machines.

| Benchmark | Duckstruct | Rust | Rust, checked | vs Rust | vs checked | Memory: Duckstruct | Rust |
|---|--:|--:|--:|--:|--:|--:|--:|
| fib | 265 ms | 295 ms | 527 ms | 0.90x | 0.50x | 2 MB | 2 MB |
| collatz | 223 ms | 179 ms | 303 ms | 1.25x | 0.74x | 2 MB | 2 MB |
| mandelbrot | 394 ms | 381 ms | 379 ms | 1.04x | 1.04x | 2 MB | 2 MB |
| nqueens | 251 ms | 227 ms | 243 ms | 1.11x | 1.03x | 2 MB | 2 MB |
| nbody | 222 ms | 222 ms | 220 ms | 1.00x | 1.01x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 222 ms | 181 ms | 185 ms | 1.23x | 1.20x | 2 MB | 2 MB |
| spectral_norm | 117 ms | 121 ms | 149 ms | 0.97x | 0.79x | 2 MB | 2 MB |
| matmul | 331 ms | 325 ms | 329 ms | 1.02x | 1.01x | 22 MB | 22 MB |
| levenshtein | 333 ms | 334 ms | 328 ms | 1.00x | 1.02x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 333 ms | 443 ms | 164 ms | 0.75x | 2.03x | 2 MB | 2 MB |
| sort | 53 ms | 82 ms | 82 ms | 0.65x | 0.65x | 48 MB | 25 MB |
| map_counts | 104 ms | 102 ms | 153 ms | 1.02x | 0.68x | 6 MB | 5 MB |
| &nbsp;&nbsp;vs idiomatic | 104 ms | 91 ms | 93 ms | 1.15x | 1.12x | 6 MB | 5 MB |
| map_text | 153 ms | 203 ms | 210 ms | 0.76x | 0.73x | 3 MB | 3 MB |
| &nbsp;&nbsp;vs idiomatic | 153 ms | 137 ms | 135 ms | 1.12x | 1.14x | 3 MB | 3 MB |
| map_update | 123 ms | 136 ms | 141 ms | 0.90x | 0.87x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 123 ms | 110 ms | 118 ms | 1.12x | 1.05x | 2 MB | 2 MB |
| words | 96 ms | 188 ms | 185 ms | 0.51x | 0.52x | 28 MB | 95 MB |
| &nbsp;&nbsp;vs idiomatic | 96 ms | 93 ms | 94 ms | 1.03x | 1.02x | 28 MB | 15 MB |
| pipeline | 117 ms | 150 ms | 156 ms | 0.78x | 0.75x | 4 MB | 9 MB |
| &nbsp;&nbsp;vs idiomatic | 117 ms | 108 ms | 118 ms | 1.08x | 0.99x | 4 MB | 4 MB |
| tally | 15 ms | 25 ms | 592 ms | 0.61x | 0.03x | 3 MB | 3 MB |
| totals | 27 ms | 41 ms | 382 ms | 0.66x | 0.07x | 4 MB | 4 MB |
| prices | 33 ms | 48 ms | 304 ms | 0.68x | 0.11x | 2 MB | 2 MB |
| binary_trees | 178 ms | 298 ms | 299 ms | 0.60x | 0.59x | 62 MB | 50 MB |

Geometric mean vs Rust: 0.83x

Geometric mean vs Rust, checked: 0.50x

`tally`, `totals` and `prices` are of what Duckstruct does best against checked Rust. Without those three,
the means are 0.87x and 0.77x.

What's behind the larger gaps:

- **`tally`, `totals` and `prices`**: whether anything overflowed is asked once ahead of a loop, or after each
  1,024 rounds, and not in each round as checked Rust does. So several rounds are done at a time (see
  [cheaper-checks.md](../docs/design/cheaper-checks.md)). Against Rust without the checks, what's quicker is
  that long loops are also built for processors with AVX2 or AVX-512, and the program goes to those where
  it can (see
  [wide-loops.md](../docs/design/wide-loops.md)). Built for only
  processors with AVX2, Rust is about as quick as this.
- **`collatz`**: both arms of its `if` are worked out, as which is next can't be guessed, but there's still a
  question in each round of whether they overflowed.
- **`fib`**: how fast it is depends on where its loop starts in memory. At eight places 8 bytes apart it took from
  261 ms to 347 ms, and `matmul` from 336 ms to 356 ms. Innermost loops start a cache line in `ds`'s programs,
  which was the quickest place for both. Rust starts them at multiples of 16 bytes, so its times are partly luck.
- **`fib` and `binary_trees`, against checked Rust**: their last call is a loop here (see
  [range-analysis.md](../docs/design/range-analysis.md)), and isn't in Rust where additions are checked.
- **`nqueens`**: the overflow checks, then the frame pointers that backtraces are read with, which
  every function that calls another keeps. Without them it's about 12% quicker, and
  `binary_trees` 4%. `fib`, `collatz` and `spectral_norm` are no different.
- **`map_counts`**: a map is laid out as Rust's is, with the order keys were added in kept beside it (see
  [map-layout.md](../docs/design/map-layout.md)). It looks each key up once, where the first Rust version does
  twice, as the idiomatic one doesn't. Adding keys to a large map takes longer than in Rust.
- **`words`, the other way**: the loop over them makes each word as it comes to it (see
  [split-loops.md](../docs/design/split-loops.md)), where the first Rust version makes an array of
  them all. The idiomatic one makes no strings at all, only slices of the text, so it's the one to
  compare with.
- **`pipeline`, the other way**: its steps are made one loop, so none of its three arrays is made (see
  [effects.md](../docs/design/effects.md)). None is by the iterators of the idiomatic Rust either.
- **`sort`, the other way**: integers go by a radix sort (`sort.c`), where Rust's sort compares
  them. That takes as much memory again as the array while it runs.
- **`levenshtein`, idiomatic**: Rust's own two builds differ by more than twice, the *checked* one
  being faster. The gap between Rust and Rust isn't Duckstruct's to explain, so don't read much
  into this row.

## Adding one

Write `duckstruct/<name>.ds` and `rust/src/bin/<name>.rs`, reading the size as the others do and
printing something that depends on all of the work, then give `<name>` a size in `run.py`'s
`SIZES`: one that takes a few tenths of a second.
