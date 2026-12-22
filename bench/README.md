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

Measured on 2026-12-22 at `f9bb2d6`, with rustc 1.97.0 (LLVM 22.1.6), on a cloud machine (Intel
Xeon, 2.30 GHz) shared with others. Its times move by 10% or so between runs, and those of
`map_counts` and `binary_trees` by more. Compare them with a run of your own, not with each
other across machines.

| Benchmark | Duckstruct | Rust | Rust, checked | vs Rust | vs checked | Memory: Duckstruct | Rust |
|---|--:|--:|--:|--:|--:|--:|--:|
| fib | 508 ms | 210 ms | 408 ms | 2.42x | 1.24x | 2 MB | 2 MB |
| collatz | 308 ms | 151 ms | 245 ms | 2.04x | 1.26x | 2 MB | 2 MB |
| mandelbrot | 286 ms | 280 ms | 286 ms | 1.02x | 1.00x | 2 MB | 2 MB |
| nqueens | 213 ms | 172 ms | 189 ms | 1.24x | 1.12x | 2 MB | 2 MB |
| nbody | 188 ms | 176 ms | 176 ms | 1.07x | 1.07x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 188 ms | 156 ms | 147 ms | 1.21x | 1.28x | 2 MB | 2 MB |
| spectral_norm | 572 ms | 98 ms | 119 ms | 5.84x | 4.79x | 2 MB | 2 MB |
| matmul | 323 ms | 320 ms | 334 ms | 1.01x | 0.97x | 16 MB | 22 MB |
| levenshtein | 282 ms | 266 ms | 266 ms | 1.06x | 1.06x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 282 ms | 337 ms | 133 ms | 0.84x | 2.12x | 2 MB | 2 MB |
| sort | 394 ms | 84 ms | 88 ms | 4.66x | 4.45x | 109 MB | 25 MB |
| map_counts | 298 ms | 100 ms | 143 ms | 2.98x | 2.08x | 7 MB | 5 MB |
| &nbsp;&nbsp;vs idiomatic | 298 ms | 98 ms | 93 ms | 3.05x | 3.20x | 7 MB | 5 MB |
| map_text | 184 ms | 175 ms | 167 ms | 1.05x | 1.10x | 3 MB | 3 MB |
| &nbsp;&nbsp;vs idiomatic | 184 ms | 119 ms | 118 ms | 1.55x | 1.56x | 3 MB | 3 MB |
| map_update | 219 ms | 114 ms | 116 ms | 1.91x | 1.89x | 2 MB | 2 MB |
| &nbsp;&nbsp;vs idiomatic | 219 ms | 91 ms | 95 ms | 2.41x | 2.30x | 2 MB | 2 MB |
| words | 204 ms | 174 ms | 167 ms | 1.17x | 1.22x | 125 MB | 95 MB |
| &nbsp;&nbsp;vs idiomatic | 204 ms | 79 ms | 80 ms | 2.60x | 2.56x | 125 MB | 15 MB |
| binary_trees | 386 ms | 323 ms | 352 ms | 1.20x | 1.10x | 62 MB | 50 MB |

Geometric mean vs Rust: 1.70x

Geometric mean vs Rust, checked: 1.48x

What's behind the larger gaps:

- **`spectral_norm`**: LLVM doesn't inline the small function `a`, as each of its checked
  operations brings the code that stops the program. With `a` written out in the loops by hand,
  the Duckstruct program takes under a quarter of the time, close to Rust's.
- **`sort`**: numbers are copied into pairs of a key, an `f64` or 64-bit integer, and a position, which are
  merge sorted, and the elements are then gathered in that order (`sort.c`). That's also where
  its memory goes.
- **`map_counts` and `map_update`**: a key is found once however it's counted, but hashing and the
  map's own functions (`map.c`) are called rather than inlined, for each kind of key
  (docs/design/map-speed.md, step 4). `map_counts`'s time is also mostly waiting for memory.
- **`levenshtein`, idiomatic**: Rust's own two builds differ by more than twice, the *checked* one
  being faster. The gap between Rust and Rust isn't Duckstruct's to explain, so don't read much
  into this row.

## Adding one

Write `duckstruct/<name>.ds` and `rust/src/bin/<name>.rs`, reading the size as the others do and
printing something that depends on all of the work, then give `<name>` a size in `run.py`'s
`SIZES`: one that takes a few tenths of a second.
