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
| `rules` | A struct of twelve fields, given to a function that calls itself |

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
| fib | 275 ms | 312 ms | 546 ms | 0.88x | 0.50x | 2 MB | 2 MB |
| collatz | 157 ms | 175 ms | 303 ms | 0.90x | 0.52x | 2 MB | 2 MB |
| mandelbrot | 398 ms | 382 ms | 384 ms | 1.04x | 1.04x | 2 MB | 2 MB |
| nqueens | 223 ms | 231 ms | 249 ms | 0.97x | 0.90x | 2 MB | 2 MB |
| nbody | 189 ms | 192 ms | 197 ms | 0.99x | 0.96x | 2 MB | 2 MB |
| spectral_norm | 123 ms | 127 ms | 164 ms | 0.97x | 0.75x | 2 MB | 2 MB |
| matmul | 364 ms | 370 ms | 365 ms | 0.98x | 1.00x | 22 MB | 22 MB |
| levenshtein | 360 ms | 343 ms | 348 ms | 1.05x | 1.04x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 360 ms | 494 ms | 181 ms | 0.73x | 1.99x | 2 MB | 2 MB |
| sort | 55 ms | 94 ms | 87 ms | 0.59x | 0.63x | 48 MB | 25 MB |
| map_counts | 135 ms | 139 ms | 229 ms | 0.97x | 0.59x | 6 MB | 5 MB |
| &nbsp;&nbsp;vs idiomatic | 135 ms | 111 ms | 142 ms | 1.22x | 0.95x | 6 MB | 5 MB |
| map_text | 204 ms | 297 ms | 267 ms | 0.69x | 0.76x | 3 MB | 3 MB |
| &nbsp;&nbsp;vs idiomatic | 204 ms | 182 ms | 164 ms | 1.12x | 1.25x | 3 MB | 3 MB |
| map_update | 133 ms | 145 ms | 150 ms | 0.92x | 0.89x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 133 ms | 122 ms | 129 ms | 1.09x | 1.03x | 2 MB | 2 MB |
| words | 114 ms | 224 ms | 244 ms | 0.51x | 0.47x | 29 MB | 95 MB |
| &nbsp;&nbsp;vs idiomatic | 114 ms | 106 ms | 110 ms | 1.08x | 1.03x | 29 MB | 15 MB |
| pipeline | 128 ms | 168 ms | 186 ms | 0.76x | 0.69x | 4 MB | 9 MB |
| &nbsp;&nbsp;vs idiomatic | 128 ms | 135 ms | 136 ms | 0.95x | 0.94x | 4 MB | 4 MB |
| tally | 19 ms | 30 ms | 653 ms | 0.63x | 0.03x | 3 MB | 3 MB |
| totals | 30 ms | 51 ms | 445 ms | 0.59x | 0.07x | 4 MB | 4 MB |
| prices | 35 ms | 50 ms | 325 ms | 0.70x | 0.11x | 2 MB | 2 MB |
| knapsack | 127 ms | 178 ms | 175 ms | 0.71x | 0.73x | 2 MB | 2 MB |
| binary_trees | 145 ms | 316 ms | 332 ms | 0.46x | 0.44x | 62 MB | 50 MB |
| expressions | 315 ms | 347 ms | 340 ms | 0.91x | 0.93x | 2 MB | 3 MB |
| rules | 530 ms | 521 ms | 492 ms | 1.02x | 1.08x | 2 MB | 2 MB |

Geometric mean vs Rust: 0.80x

Geometric mean vs Rust, checked: 0.52x

`tally`, `totals` and `prices` are of what Duckstruct does best against checked Rust. Without those three,
the means are 0.83x and 0.74x. `rules` is new: without it alone,
they're 0.79x and 0.50x.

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
- **`expressions`, the other way**: an `Expr` is two words, which each call is passed in registers. Rust passes a
  pointer to one, and reads it from memory (see [enum-layout.md](../docs/design/enum-layout.md)). Neither counts
  anything (see [memory-management.md](../docs/design/memory-management.md)).
- **`rules`**: an order is passed by pointer, as in Rust (see [large-values.md](../docs/design/large-values.md)). As its
  fields, it was 1.24x.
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
