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

Measured on 2026-12-22 at `1ad4bf8`, with rustc 1.97.0 (LLVM 22.1.6), on a cloud machine (Intel
Xeon, 2.30 GHz) shared with others. Its times move by 10% or so between runs, and `map_counts`'s
by more: another run gave it 4.1x and 2.7x. Compare them with a run of your own, not with each
other across machines.

| Benchmark | Duckstruct | Rust | Rust, checked | vs Rust | vs checked | Memory: Duckstruct | Rust |
|---|--:|--:|--:|--:|--:|--:|--:|
| fib | 450 ms | 198 ms | 434 ms | 2.27x | 1.03x | 2 MB | 2 MB |
| collatz | 322 ms | 151 ms | 274 ms | 2.13x | 1.17x | 2 MB | 2 MB |
| mandelbrot | 288 ms | 289 ms | 290 ms | 1.00x | 0.99x | 2 MB | 2 MB |
| nqueens | 221 ms | 172 ms | 187 ms | 1.29x | 1.18x | 2 MB | 2 MB |
| nbody | 197 ms | 185 ms | 186 ms | 1.07x | 1.06x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 197 ms | 159 ms | 154 ms | 1.24x | 1.28x | 2 MB | 2 MB |
| spectral_norm | 577 ms | 116 ms | 126 ms | 4.97x | 4.58x | 2 MB | 2 MB |
| matmul | 307 ms | 306 ms | 311 ms | 1.00x | 0.99x | 16 MB | 22 MB |
| levenshtein | 282 ms | 275 ms | 266 ms | 1.02x | 1.06x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 282 ms | 339 ms | 136 ms | 0.83x | 2.07x | 2 MB | 2 MB |
| sort | 366 ms | 72 ms | 72 ms | 5.08x | 5.11x | 109 MB | 25 MB |
| map_counts | 641 ms | 91 ms | 150 ms | 7.08x | 4.28x | 7 MB | 5 MB |
| &nbsp;&nbsp;vs idiomatic | 641 ms | 80 ms | 84 ms | 8.03x | 7.62x | 7 MB | 5 MB |
| words | 245 ms | 162 ms | 166 ms | 1.51x | 1.47x | 125 MB | 95 MB |
| &nbsp;&nbsp;vs idiomatic | 245 ms | 74 ms | 74 ms | 3.32x | 3.30x | 125 MB | 15 MB |
| binary_trees | 231 ms | 255 ms | 263 ms | 0.91x | 0.88x | 62 MB | 50 MB |

Geometric mean vs Rust: 1.86x

Geometric mean vs Rust, checked: 1.56x

What's behind the larger gaps:

- **`spectral_norm`**: LLVM doesn't inline the small function `a`, as each of its checked
  operations brings the code that stops the program. With `a` written out in the loops by hand,
  the Duckstruct program takes under a quarter of the time, close to Rust's.
- **`sort`**: numbers of any type are copied into pairs of an `f64` and a position, which are
  merge sorted, and the elements are then gathered in that order (`sort.c`). That's also where
  its memory goes.
- **`map_counts`**: most of the time is in hashing and the map's own functions (`map.c`), which
  are called rather than inlined.
- **`levenshtein`, idiomatic**: Rust's own two builds differ by more than twice, the *checked* one
  being faster. The gap between Rust and Rust isn't Duckstruct's to explain, so don't read much
  into this row.

## Adding one

Write `duckstruct/<name>.ds` and `rust/src/bin/<name>.rs`, reading the size as the others do and
printing something that depends on all of the work, then give `<name>` a size in `run.py`'s
`SIZES`: one that takes a few tenths of a second.
