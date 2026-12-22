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

Measured on 2026-12-22 at `8707901`, with rustc 1.97.0 (LLVM 22.1.6), on a cloud machine (Intel
Xeon, 2.30 GHz) shared with others. Its times move by 10% or so between runs, and those of
`map_counts` and `binary_trees` by more. Compare them with a run of your own, not with each
other across machines.

| Benchmark | Duckstruct | Rust | Rust, checked | vs Rust | vs checked | Memory: Duckstruct | Rust |
|---|--:|--:|--:|--:|--:|--:|--:|
| fib | 499 ms | 204 ms | 394 ms | 2.44x | 1.27x | 2 MB | 2 MB |
| collatz | 211 ms | 148 ms | 242 ms | 1.42x | 0.87x | 2 MB | 2 MB |
| mandelbrot | 288 ms | 285 ms | 295 ms | 1.01x | 0.98x | 2 MB | 2 MB |
| nqueens | 216 ms | 172 ms | 189 ms | 1.26x | 1.14x | 2 MB | 2 MB |
| nbody | 185 ms | 174 ms | 175 ms | 1.06x | 1.06x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 185 ms | 146 ms | 146 ms | 1.27x | 1.27x | 2 MB | 2 MB |
| spectral_norm | 126 ms | 97 ms | 121 ms | 1.31x | 1.04x | 2 MB | 2 MB |
| matmul | 307 ms | 312 ms | 326 ms | 0.98x | 0.94x | 16 MB | 22 MB |
| levenshtein | 320 ms | 268 ms | 266 ms | 1.19x | 1.20x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 320 ms | 401 ms | 140 ms | 0.80x | 2.29x | 2 MB | 2 MB |
| sort | 63 ms | 82 ms | 83 ms | 0.77x | 0.76x | 47 MB | 25 MB |
| map_counts | 209 ms | 115 ms | 129 ms | 1.82x | 1.61x | 7 MB | 5 MB |
| &nbsp;&nbsp;vs idiomatic | 209 ms | 75 ms | 80 ms | 2.80x | 2.62x | 7 MB | 5 MB |
| map_text | 172 ms | 165 ms | 168 ms | 1.04x | 1.02x | 3 MB | 3 MB |
| &nbsp;&nbsp;vs idiomatic | 172 ms | 111 ms | 113 ms | 1.54x | 1.52x | 3 MB | 3 MB |
| map_update | 226 ms | 118 ms | 121 ms | 1.92x | 1.86x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 226 ms | 98 ms | 97 ms | 2.30x | 2.33x | 2 MB | 2 MB |
| words | 190 ms | 174 ms | 171 ms | 1.09x | 1.11x | 125 MB | 95 MB |
| &nbsp;&nbsp;vs idiomatic | 190 ms | 73 ms | 73 ms | 2.61x | 2.60x | 125 MB | 15 MB |
| binary_trees | 293 ms | 285 ms | 270 ms | 1.03x | 1.09x | 62 MB | 50 MB |

Geometric mean vs Rust: 1.25x

Geometric mean vs Rust, checked: 1.11x

What's behind the larger gaps:

- **`fib` and `collatz`**: mostly the checks for integer overflow, as the checked column shows.
- **`map_counts` and `map_update`**: a key is found once however it's counted, but hashing and the
  map's own functions (`map.c`) are called rather than inlined, for each kind of key
  (docs/design/map-speed.md, step 4). `map_counts`'s time is also mostly waiting for memory.
- **`sort`, the other way**: integers go by a radix sort (`sort.c`), where Rust's sort compares
  them. That takes as much memory again as the array while it runs.
- **`levenshtein`, idiomatic**: Rust's own two builds differ by more than twice, the *checked* one
  being faster. The gap between Rust and Rust isn't Duckstruct's to explain, so don't read much
  into this row.

## Adding one

Write `duckstruct/<name>.ds` and `rust/src/bin/<name>.rs`, reading the size as the others do and
printing something that depends on all of the work, then give `<name>` a size in `run.py`'s
`SIZES`: one that takes a few tenths of a second.
