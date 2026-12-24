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
| `nbody` | Float arithmetic on an array of structs, whose elements are set |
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
| `knapsack` | Setting elements of an array, over and over |
| `binary_trees` | Many small allocations |
| `expressions` | Matching on a tree of an enum, and reading what it holds |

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

Measured on 2026-12-24, best of 13 rounds, with rustc 1.97.0 (LLVM 22.1.6), on a cloud machine (Intel
Xeon, 2.10 GHz, with AVX-512) shared with others. Its times move by 10% or so between runs, and those of
`map_counts`, `binary_trees` and `collatz` by more (`collatz` depends on where its loop lands in memory
too). Compare them with a run of your own, not with each other across machines.

| Benchmark | Duckstruct | Rust | Rust, checked | vs Rust | vs checked | Memory: Duckstruct | Rust |
|---|--:|--:|--:|--:|--:|--:|--:|
| fib | 297 ms | 324 ms | 571 ms | 0.92x | 0.52x | 2 MB | 2 MB |
| collatz | 170 ms | 195 ms | 339 ms | 0.87x | 0.50x | 2 MB | 2 MB |
| mandelbrot | 427 ms | 416 ms | 419 ms | 1.02x | 1.02x | 2 MB | 2 MB |
| nqueens | 239 ms | 254 ms | 266 ms | 0.94x | 0.90x | 2 MB | 2 MB |
| nbody | 198 ms | 204 ms | 201 ms | 0.97x | 0.99x | 2 MB | 2 MB |
| spectral_norm | 135 ms | 134 ms | 165 ms | 1.01x | 0.82x | 2 MB | 2 MB |
| matmul | 368 ms | 368 ms | 375 ms | 1.00x | 0.98x | 22 MB | 22 MB |
| levenshtein | 380 ms | 385 ms | 384 ms | 0.99x | 0.99x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 380 ms | 562 ms | 183 ms | 0.68x | 2.07x | 2 MB | 2 MB |
| sort | 59 ms | 91 ms | 91 ms | 0.65x | 0.65x | 48 MB | 25 MB |
| map_counts | 119 ms | 120 ms | 183 ms | 1.00x | 0.65x | 6 MB | 5 MB |
| &nbsp;&nbsp;vs idiomatic | 119 ms | 109 ms | 111 ms | 1.09x | 1.07x | 6 MB | 5 MB |
| map_text | 184 ms | 235 ms | 261 ms | 0.78x | 0.70x | 3 MB | 3 MB |
| &nbsp;&nbsp;vs idiomatic | 184 ms | 158 ms | 162 ms | 1.16x | 1.14x | 3 MB | 3 MB |
| map_update | 152 ms | 166 ms | 180 ms | 0.92x | 0.85x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 152 ms | 137 ms | 134 ms | 1.11x | 1.14x | 2 MB | 2 MB |
| words | 116 ms | 218 ms | 222 ms | 0.53x | 0.52x | 27 MB | 95 MB |
| &nbsp;&nbsp;vs idiomatic | 116 ms | 111 ms | 113 ms | 1.04x | 1.03x | 27 MB | 15 MB |
| pipeline | 138 ms | 176 ms | 178 ms | 0.78x | 0.78x | 4 MB | 9 MB |
| &nbsp;&nbsp;vs idiomatic | 138 ms | 132 ms | 144 ms | 1.04x | 0.96x | 4 MB | 4 MB |
| tally | 18 ms | 29 ms | 684 ms | 0.64x | 0.03x | 3 MB | 3 MB |
| totals | 32 ms | 51 ms | 460 ms | 0.63x | 0.07x | 4 MB | 4 MB |
| prices | 38 ms | 58 ms | 442 ms | 0.64x | 0.08x | 2 MB | 2 MB |
| knapsack | 169 ms | 188 ms | 214 ms | 0.90x | 0.79x | 2 MB | 2 MB |
| binary_trees | 189 ms | 412 ms | 421 ms | 0.46x | 0.45x | 62 MB | 50 MB |
| expressions | 478 ms | 371 ms | 384 ms | 1.29x | 1.24x | 3 MB | 3 MB |

Geometric mean vs Rust: 0.82x

Geometric mean vs Rust, checked: 0.51x

`tally`, `totals` and `prices` are of what Duckstruct does best against checked Rust. Without those three,
the means are 0.86x and 0.75x. `expressions` is new, and the largest gap there is: without it
alone, they're 0.80x and 0.48x.

What's behind the larger gaps:

- **`tally`, `totals` and `prices`**: whether anything overflowed is asked once ahead of a loop, or after each
  1,024 rounds, and not in each round as checked Rust does. So several rounds are done at a time (see
  [cheaper-checks.md](../docs/design/cheaper-checks.md)). Against Rust without the checks, what's quicker is
  that long loops are also built for processors with AVX2 or AVX-512, and the program goes to those where
  it can (see
  [wide-loops.md](../docs/design/wide-loops.md)). Built for only
  processors with AVX2, Rust is about as quick as this.
- **`collatz`, the other way**: both work out both arms of its `if`, as which is next can't be guessed. Here that has
  one question of whether they overflowed, always guessed right (see
  [cheaper-checks.md](../docs/design/cheaper-checks.md)). Why it's quicker than Rust, which asks nothing, isn't
  known. It's by where the loop is in memory: at some places it's slower than Rust. Checked Rust has a branch, and
  guesses it wrong about half the time.
- **`fib`**: how fast it is depends on where its loop starts in memory. At eight places 8 bytes apart it took from
  261 ms to 347 ms, and `matmul` from 336 ms to 356 ms. Innermost loops start a cache line in `ds`'s programs,
  which was the quickest place for both. Rust starts them at multiples of 16 bytes, so its times are partly luck.
- **`fib` and `binary_trees`, against checked Rust**: their last call is a loop here (see
  [range-analysis.md](../docs/design/range-analysis.md)), and isn't in Rust where additions are checked.
- **`nbody` and `knapsack`, the other way**: both change their arrays in place, as Rust does (see
  [array-set.md](../docs/design/array-set.md)). In `nbody`, both bodies of a pair are
  read before either is written, so LLVM works out two of their numbers at a time. Rust's reads and
  writes take turns, and are done one by one.
- **`expressions`**: a value of an enum has room for each of its variants here, so an `Expr` is five words, which
  every call is passed, and a node holds two. In Rust the variants share their room, and a call is passed a
  pointer. Neither counts anything (see [memory-management.md](../docs/design/memory-management.md)).
- **`nqueens`, the other way**: the count so far is passed to each call (see
  [range-analysis.md](../docs/design/range-analysis.md)), where Rust keeps it across the call and adds after it.
  That's more than what's still paid for: the frame pointers that backtraces are read with, which every
  function that calls another keeps.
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
