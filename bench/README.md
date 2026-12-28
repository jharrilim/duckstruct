# Duckstruct against Rust

The same programs written in both languages, timed side by side. Each of these does one thing;
[vector-db/](vector-db/README.md) times a whole server, and
[language-model/](language-model/README.md) a small network learning.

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
| `layers` | The `tensor` module, against [`ndarray`](https://crates.io/crates/ndarray): mostly multiplying matrices |
| `weights` | The `simd` module, against the processor's instructions by name (`std::arch`): bytes times weights of 4 bits |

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

The site's benchmarks page reads this table, the one of what each benchmark measures, and the sentence below as it's
built (`site/src/components/benchmarks/results.ts`), so it shows what's here.

Measured on 2026-12-28, best of 13 rounds, with rustc 1.100.1 (LLVM 23.1.5), on a cloud machine (Intel
Xeon, 2.30 GHz, with AVX-512) shared with others. Its times move by 10% or so between runs, and those of
`map_counts`, `binary_trees` and `collatz` by more (`collatz` depends on where its loop lands in memory
too). Compare them with a run of your own, not with each other across machines.

| Benchmark | Duckstruct | Rust | Rust, checked | vs Rust | vs checked | Memory: Duckstruct | Rust |
|---|--:|--:|--:|--:|--:|--:|--:|
| fib | 210 ms | 211 ms | 417 ms | 1.00x | 0.50x | 2 MB | 2 MB |
| collatz | 143 ms | 147 ms | 241 ms | 0.97x | 0.59x | 2 MB | 2 MB |
| mandelbrot | 284 ms | 279 ms | 284 ms | 1.02x | 1.00x | 2 MB | 2 MB |
| nqueens | 173 ms | 175 ms | 188 ms | 0.98x | 0.92x | 2 MB | 2 MB |
| nbody | 136 ms | 144 ms | 144 ms | 0.94x | 0.94x | 2 MB | 2 MB |
| spectral_norm | 96 ms | 96 ms | 116 ms | 1.00x | 0.83x | 2 MB | 2 MB |
| matmul | 277 ms | 274 ms | 272 ms | 1.01x | 1.02x | 22 MB | 22 MB |
| levenshtein | 132 ms | 262 ms | 262 ms | 0.50x | 0.50x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 132 ms | 217 ms | 132 ms | 0.61x | 1.00x | 2 MB | 2 MB |
| sort | 51 ms | 70 ms | 70 ms | 0.73x | 0.74x | 51 MB | 25 MB |
| map_counts | 81 ms | 84 ms | 126 ms | 0.96x | 0.64x | 8 MB | 5 MB |
| &nbsp;&nbsp;vs idiomatic | 81 ms | 75 ms | 76 ms | 1.08x | 1.07x | 8 MB | 5 MB |
| map_text | 105 ms | 164 ms | 165 ms | 0.64x | 0.64x | 3 MB | 3 MB |
| &nbsp;&nbsp;vs idiomatic | 105 ms | 108 ms | 110 ms | 0.98x | 0.95x | 3 MB | 3 MB |
| map_update | 97 ms | 112 ms | 116 ms | 0.86x | 0.84x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 97 ms | 90 ms | 92 ms | 1.08x | 1.05x | 2 MB | 2 MB |
| words | 81 ms | 155 ms | 153 ms | 0.53x | 0.53x | 32 MB | 95 MB |
| &nbsp;&nbsp;vs idiomatic | 81 ms | 67 ms | 70 ms | 1.22x | 1.17x | 32 MB | 15 MB |
| pipeline | 95 ms | 128 ms | 130 ms | 0.74x | 0.73x | 4 MB | 9 MB |
| &nbsp;&nbsp;vs idiomatic | 95 ms | 91 ms | 103 ms | 1.04x | 0.92x | 4 MB | 4 MB |
| tally | 13 ms | 21 ms | 463 ms | 0.64x | 0.03x | 3 MB | 3 MB |
| totals | 20 ms | 33 ms | 321 ms | 0.62x | 0.06x | 4 MB | 4 MB |
| prices | 23 ms | 37 ms | 260 ms | 0.62x | 0.09x | 2 MB | 2 MB |
| knapsack | 96 ms | 31 ms | 55 ms | 3.08x | 1.75x | 2 MB | 2 MB |
| binary_trees | 133 ms | 248 ms | 259 ms | 0.53x | 0.51x | 62 MB | 50 MB |
| expressions | 225 ms | 235 ms | 229 ms | 0.96x | 0.98x | 2 MB | 3 MB |
| rules | 375 ms | 402 ms | 383 ms | 0.93x | 0.98x | 2 MB | 2 MB |
| layers | 254 ms | 405 ms | 454 ms | 0.63x | 0.56x | 4 MB | 4 MB |
| &nbsp;&nbsp;vs idiomatic | 254 ms | 401 ms | 410 ms | 0.63x | 0.62x | 4 MB | 4 MB |
| weights | 142 ms | 125 ms | 127 ms | 1.14x | 1.12x | 2 MB | 2 MB |

Geometric mean vs Rust: 0.84x

Geometric mean vs Rust, checked: 0.55x

`tally`, `totals` and `prices` are of what Duckstruct does best against checked Rust. Without those three,
the means are 0.88x and 0.77x. Without `layers` they'd be 0.85x and 0.55x, and without `knapsack` 0.79x and 0.52x.

No program's middle run was over 10% slower than its best this time.

What's behind the larger gaps:

- **`knapsack`, where Rust is three times as quick**: each round sets an element only if that's worth more. Since LLVM 23, which this `rustc` has, 8 rounds
  are done at a time all the same, and only the elements that change are written. `ds` has LLVM 22, and does them one by one. Rust with that
  took 116 ms to our 92, when these were last measured.
- **`weights`**: both do the same work, with much the same instructions. What's left is a few ns around each row of the matrix, for checks that Rust's version,
  which is `unsafe`, doesn't have (see [simd.md](../docs/design/simd.md#step-5-as-built)). It was 1.3x until
  [large arrays started at a cache line](../docs/design/aligned-arrays.md).
- **`layers`**: most of it is `matmul`, which here uses AVX-512 where the processor has it, and `ndarray` AVX2. With AVX2 alone
  the two would be about as quick (see [tensors.md](../docs/design/tensors.md#step-1-as-built)). `ndarray` can also be built with a
  BLAS library, which isn't how it comes. Changing things in place, as the idiomatic version does, gains Rust little.
- **`tally`, `totals` and `prices`**: whether anything overflowed is asked once ahead of a loop, or after each
  1,024 rounds, and not in each round as checked Rust does. So several rounds are done at a time (see
  [cheaper-checks.md](../docs/design/cheaper-checks.md)). Against Rust without the checks, what's quicker is
  that long loops are also built for processors with AVX2 or AVX-512, and the program goes to those where
  it can (see
  [wide-loops.md](../docs/design/wide-loops.md)). Built for only
  processors with AVX2, Rust is about as quick as this.
- **`collatz`, against checked Rust**: both work out both arms of its `if`, as which is next can't be guessed. Here that has
  one question of whether they overflowed, always guessed right (see
  [cheaper-checks.md](../docs/design/cheaper-checks.md)). So it's about as quick as Rust that asks nothing,
  a little more or less by where the loop is in memory. Checked Rust has a branch, and
  guesses it wrong about half the time.
- **`fib`**: how fast it is depends on where its loop starts in memory. At eight places 8 bytes apart it took from
  261 ms to 347 ms, and `matmul` from 336 ms to 356 ms. Innermost loops start a cache line in `ds`'s programs,
  which was the quickest place for both. Rust starts them at multiples of 16 bytes, so its times are partly luck.
  The code here is what it was when `fib` was 0.97x.
- **`fib` and `binary_trees`, against checked Rust**: their last call is a loop here (see
  [range-analysis.md](../docs/design/range-analysis.md)), and isn't in Rust where additions are checked.
- **`nbody`, the other way**: it changes its arrays in place, as Rust does (see
  [array-set.md](../docs/design/array-set.md)). Both bodies of a pair are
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
- **`map_text`, against idiomatic Rust**: about the same, taking turns 90 times (126 ms, 125 ms, and 126 ms with
  checks). Neither counts the array of names to read one, though the one that's a key here is counted, where Rust
  borrows it.
- **`words`, the other way**: the loop over them makes each word as it comes to it (see
  [split-loops.md](../docs/design/split-loops.md)), where the first Rust version makes an array of
  them all. The idiomatic one makes no strings at all, only slices of the text, so it's the one to
  compare with.
- **`pipeline`, the other way**: its steps are made one loop, so none of its three arrays is made (see
  [effects.md](../docs/design/effects.md)). None is by the iterators of the idiomatic Rust either.
- **`sort`, the other way**: integers go by a radix sort (`sort.c`), where Rust's sort compares
  them. That takes as much memory again as the array while it runs.
- **`levenshtein`**: each cell needs the one to its left, which the round before pushed. It's kept in a register,
  not read back from the array (see [last-pushed.md](../docs/design/last-pushed.md)), and the row is made at its
  full size, so a cell doesn't ask whether there's room (see [room-ahead.md](../docs/design/room-ahead.md)). Rust's
  first version does both, in both builds.
- **`levenshtein`, idiomatic**: that Rust keeps the cell in a variable, and is as quick with checks. Without them,
  LLVM makes branches of its `min`s, which are guessed wrong often, so the *checked* build is the one to compare
  with.

## Adding one

Write `duckstruct/<name>.ds` and `rust/src/bin/<name>.rs`, reading the size as the others do and
printing something that depends on all of the work, then give `<name>` a size in `run.py`'s
`SIZES`: one that takes a few tenths of a second.
