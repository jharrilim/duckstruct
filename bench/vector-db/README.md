# A whole server against Rust

[`examples/vector-db`](../../examples/vector-db/README.md), a vector database of some 1,400 lines with its tests, and the same
program in Rust. The programs in [`bench/`](../README.md) each do one thing. This times how HTTP, JSON, state that
changes, files and arithmetic add up.

```bash
runt bench-vector-db                        # about three minutes, once built
runt bench-vector-db -- --rounds 2          # a quicker look
runt bench-vector-db -- --count 100000      # more vectors
```

It needs LLVM 22 to build `ds` with, and the first time crates.io for Rust's dependencies. With a `ds` built already,
`python3 bench/vector-db/run.py --ds path/to/ds` does the rest.

## What's compared

- **The index by itself** (`engine.ds`, `rust/src/bin/engine.rs`): building it, 1,000 searches of each kind, saving and
  loading, with nothing around it.
- **The server,** as `rust/src/bin/load.rs` finds it: a `PUT` for each vector, one after another, then 1,000 searches
  one after another, and then searches over several connections at once: alone, and while one more connection replaces
  vectors. The same Rust program asks both servers.

Times are the middle one, and the one that 1 in 100 takes longer than.

## What keeps it fair

- **The Rust is what a Rust programmer would write:** `axum`, `serde` and `tokio`, the index behind an `RwLock`, and
  `cargo build --release` as it comes. It has `dot`'s 16 running sums, as anyone who timed it would add some.
- **Both build the same graph,** from the same made-up vectors and seed. `run.py` stops if they don't find the same
  vectors with the same scores, or if the files they save differ in one byte.
- **Threads:** Duckstruct's server searches on several, and does the rest on one. The last column is the one to compare it with:
  Rust's with a thread for each core, which is how it would run. The other is Rust's with one thread for everything.
- They take turns, round by round, and the best of each is kept.
- Compiling is timed for the server alone, with Rust's dependencies built before, and the C that `ds` links programs
  with. `ds` compiles its HTTP and JSON libraries each time, as they're Duckstruct too.

## Results

Measured on 2026-12-25, best of 5 rounds, 20,000 vectors of 128 numbers in 1,000 clusters, with rustc 1.97.0, on
4 cores of a cloud machine (Intel Xeon, 2.10 GHz) shared with others. Its times move by 10% or so between runs.

The index by itself. Both found 9,999 of the 10,000 nearest:

| | Duckstruct | Rust |
|---|--:|--:|
| Building the index, ms | 3,622 | 3,116 |
| A search, µs | 102 | 95.5 |
| One in 100 takes longer than, µs | 156 | 143 |
| A search for a tag 1 in 4 have, µs | 1,204 | 1,096 |
| An exact search, µs | 579 | 542 |
| Saving, ms | 28.6 | 24 |
| Loading, ms | 19.5 | 14.1 |

The server:

| | Duckstruct | Rust | Rust, 4 threads |
|---|--:|--:|--:|
| `PUT`, µs | 337 | 297 | 368 |
| One in 100 takes longer than, µs | 609 | 542 | 691 |
| `POST /search`, µs | 273 | 176 | 205 |
| One in 100 takes longer than, µs | 462 | 246 | 427 |
| Searches a second, 8 connections | 15,055 | 7,011 | 21,145 |
| The same, while vectors are replaced | 7,559 | 5,519 | 10,439 |
| Vectors replaced a second meanwhile | 1,107 | 690 | 1,259 |
| The most memory held, MB | 34.1 | 35.9 | 38.6 |

Compiling the server takes `ds` 8.0 s, and `cargo` 3.7 s once its dependencies are built. (Timed later than the tables, in
turns with the compiler before it, which took 11.7 s.)

What's behind the gaps:

- **A search by itself is 1.07 times as long.** Both spend most of it in `dot`, waiting for vectors to come from memory.
  The rest is the walk's own bookkeeping: `Walk` is taken apart and made again for each vector met, where Rust changes
  it where it is.
- **With 4 threads Rust answers 1.4 times as many.** Each of its threads does all of a request. Ours searches on
  several, but one does the HTTP, JSON and scores as text for all of them.
- **A request by itself adds 171 µs to the search,** and 80 to 110 in Rust. Going to a thread and back is 20 to 35 of
  that: ours always does, as a slow search would otherwise hold up every other request. The server also sleeps between
  requests that come one at a time, and starts each with less of what it needs in the processor's caches, of which we use more.
- **Compiling** is mostly LLVM's work on the server and the libraries it uses, all of it done again each time
  ([optimized-builds.md](../../docs/design/optimized-builds.md)).
