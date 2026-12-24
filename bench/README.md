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
| fib | 283 ms | 319 ms | 563 ms | 0.89x | 0.50x | 2 MB | 2 MB |
| collatz | 165 ms | 194 ms | 323 ms | 0.85x | 0.51x | 2 MB | 2 MB |
| mandelbrot | 425 ms | 414 ms | 416 ms | 1.03x | 1.02x | 2 MB | 2 MB |
| nqueens | 233 ms | 244 ms | 260 ms | 0.96x | 0.90x | 2 MB | 2 MB |
| nbody | 183 ms | 198 ms | 198 ms | 0.92x | 0.92x | 2 MB | 2 MB |
| spectral_norm | 129 ms | 132 ms | 160 ms | 0.98x | 0.81x | 2 MB | 2 MB |
| matmul | 352 ms | 353 ms | 352 ms | 1.00x | 1.00x | 22 MB | 22 MB |
| levenshtein | 358 ms | 354 ms | 356 ms | 1.01x | 1.01x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 358 ms | 473 ms | 177 ms | 0.76x | 2.02x | 2 MB | 2 MB |
| sort | 58 ms | 91 ms | 90 ms | 0.64x | 0.65x | 48 MB | 25 MB |
| map_counts | 119 ms | 113 ms | 168 ms | 1.06x | 0.71x | 6 MB | 5 MB |
| &nbsp;&nbsp;vs idiomatic | 119 ms | 99 ms | 109 ms | 1.21x | 1.10x | 6 MB | 5 MB |
| map_text | 167 ms | 220 ms | 225 ms | 0.76x | 0.74x | 3 MB | 3 MB |
| &nbsp;&nbsp;vs idiomatic | 167 ms | 147 ms | 147 ms | 1.13x | 1.13x | 3 MB | 3 MB |
| map_update | 137 ms | 153 ms | 157 ms | 0.90x | 0.88x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 137 ms | 123 ms | 130 ms | 1.11x | 1.06x | 2 MB | 2 MB |
| words | 109 ms | 203 ms | 204 ms | 0.53x | 0.53x | 28 MB | 95 MB |
| &nbsp;&nbsp;vs idiomatic | 109 ms | 102 ms | 103 ms | 1.06x | 1.05x | 28 MB | 15 MB |
| pipeline | 128 ms | 166 ms | 173 ms | 0.77x | 0.74x | 4 MB | 9 MB |
| &nbsp;&nbsp;vs idiomatic | 128 ms | 121 ms | 131 ms | 1.05x | 0.98x | 4 MB | 4 MB |
| tally | 18 ms | 28 ms | 640 ms | 0.63x | 0.03x | 3 MB | 3 MB |
| totals | 30 ms | 44 ms | 412 ms | 0.67x | 0.07x | 4 MB | 4 MB |
| prices | 35 ms | 52 ms | 327 ms | 0.68x | 0.11x | 2 MB | 2 MB |
| knapsack | 132 ms | 170 ms | 191 ms | 0.78x | 0.69x | 2 MB | 2 MB |
| binary_trees | 194 ms | 321 ms | 337 ms | 0.61x | 0.58x | 62 MB | 50 MB |

Geometric mean vs Rust: 0.81x

Geometric mean vs Rust, checked: 0.50x

`tally`, `totals` and `prices` are of what Duckstruct does best against checked Rust. Without those three,
the means are 0.84x and 0.74x.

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
