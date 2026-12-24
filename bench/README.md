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
| fib | 247 ms | 205 ms | 380 ms | 1.21x | 0.65x | 2 MB | 2 MB |
| collatz | 157 ms | 155 ms | 265 ms | 1.01x | 0.59x | 2 MB | 2 MB |
| mandelbrot | 327 ms | 280 ms | 306 ms | 1.17x | 1.07x | 2 MB | 2 MB |
| nqueens | 190 ms | 172 ms | 206 ms | 1.11x | 0.92x | 2 MB | 2 MB |
| nbody | 135 ms | 153 ms | 148 ms | 0.88x | 0.91x | 2 MB | 2 MB |
| spectral_norm | 99 ms | 116 ms | 139 ms | 0.85x | 0.72x | 2 MB | 2 MB |
| matmul | 319 ms | 324 ms | 303 ms | 0.99x | 1.05x | 22 MB | 22 MB |
| levenshtein | 168 ms | 258 ms | 319 ms | 0.65x | 0.53x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 168 ms | 343 ms | 158 ms | 0.49x | 1.07x | 2 MB | 2 MB |
| sort | 58 ms | 72 ms | 73 ms | 0.81x | 0.80x | 48 MB | 25 MB |
| map_counts | 113 ms | 109 ms | 162 ms | 1.03x | 0.70x | 6 MB | 5 MB |
| &nbsp;&nbsp;vs idiomatic | 113 ms | 102 ms | 103 ms | 1.11x | 1.10x | 6 MB | 5 MB |
| map_text | 131 ms | 178 ms | 189 ms | 0.74x | 0.69x | 3 MB | 3 MB |
| &nbsp;&nbsp;vs idiomatic | 131 ms | 120 ms | 115 ms | 1.09x | 1.14x | 3 MB | 3 MB |
| map_update | 117 ms | 136 ms | 129 ms | 0.86x | 0.90x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 117 ms | 106 ms | 100 ms | 1.10x | 1.17x | 2 MB | 2 MB |
| words | 86 ms | 144 ms | 171 ms | 0.60x | 0.51x | 28 MB | 95 MB |
| &nbsp;&nbsp;vs idiomatic | 86 ms | 69 ms | 74 ms | 1.25x | 1.17x | 28 MB | 15 MB |
| pipeline | 112 ms | 135 ms | 156 ms | 0.82x | 0.71x | 4 MB | 9 MB |
| &nbsp;&nbsp;vs idiomatic | 112 ms | 92 ms | 114 ms | 1.21x | 0.98x | 4 MB | 4 MB |
| tally | 14 ms | 23 ms | 472 ms | 0.63x | 0.03x | 3 MB | 3 MB |
| totals | 34 ms | 40 ms | 358 ms | 0.85x | 0.09x | 4 MB | 4 MB |
| prices | 32 ms | 41 ms | 252 ms | 0.78x | 0.13x | 2 MB | 2 MB |
| knapsack | 117 ms | 133 ms | 144 ms | 0.88x | 0.81x | 2 MB | 2 MB |
| binary_trees | 161 ms | 293 ms | 308 ms | 0.55x | 0.52x | 62 MB | 50 MB |
| expressions | 306 ms | 282 ms | 249 ms | 1.08x | 1.23x | 2 MB | 3 MB |
| rules | 430 ms | 479 ms | 391 ms | 0.90x | 1.10x | 2 MB | 2 MB |

Geometric mean vs Rust: 0.86x

Geometric mean vs Rust, checked: 0.55x

`tally`, `totals` and `prices` are of what Duckstruct does best against checked Rust. Without those three,
the means are 0.88x and 0.77x.

This run was a noisy one: most programs' middle run was over 10% slower than their best. Of these, only
`levenshtein` compiles to anything else than it did for the table before, so the other rows, and the means,
moved with the machine.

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
- **`levenshtein`**: each cell needs the one to its left, which the round before pushed. It's kept in a register,
  not read back from the array (see [last-pushed.md](../docs/design/last-pushed.md)). Rust's first version reads
  it back, in both builds.
- **`levenshtein`, idiomatic**: that Rust keeps the cell in a variable. It's quick with checks. Without them,
  LLVM makes branches of its `min`s, which are guessed wrong often, so the *checked* build is the one to compare
  with. In runs of only these it was about 1.25x quicker than Duckstruct, more than in this table: each cell
  here also asks whether the row has room, whether another holds it, and whether the row above is long enough.

## Adding one

Write `duckstruct/<name>.ds` and `rust/src/bin/<name>.rs`, reading the size as the others do and
printing something that depends on all of the work, then give `<name>` a size in `run.py`'s
`SIZES`: one that takes a few tenths of a second.
