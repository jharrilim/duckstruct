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
  one after another, and then searches over several connections at once. The same Rust program asks both servers.

Times are the middle one, and the one that 1 in 100 takes longer than.

## What keeps it fair

- **The Rust is what a Rust programmer would write:** `axum`, `serde` and `tokio`, the index behind an `RwLock`, and
  `cargo build --release` as it comes. It has `dot`'s 16 running sums, as anyone who timed it would add some.
- **Both build the same graph,** from the same made-up vectors and seed. `run.py` stops if they don't find the same
  vectors with the same scores, or if the files they save differ in one byte.
- **One thread each.** Duckstruct's server has the one, so Rust's is given one too. The last column is Rust's with a
  thread for each core, which is how it would run.
- They take turns, round by round, and the best of each is kept.
- Compiling is timed for the server alone, with Rust's dependencies built before. `ds` compiles its HTTP and JSON
  libraries each time, as they're Duckstruct too.

## Results

Measured on 2026-12-25, best of 5 rounds, 20,000 vectors of 128 numbers in 1,000 clusters, with rustc 1.97.0, on
4 cores of a cloud machine (Intel Xeon, 2.10 GHz) shared with others. Its times move by 10% or so between runs.

The index by itself. Both found 9,999 of the 10,000 nearest:

| | Duckstruct | Rust |
|---|--:|--:|
| Building the index, ms | 4,008 | 3,401 |
| A search, µs | 119 | 103 |
| One in 100 takes longer than, µs | 203 | 153 |
| A search for a tag 1 in 4 have, µs | 1,343 | 1,055 |
| An exact search, µs | 556 | 594 |
| Saving, ms | 34.9 | 24.8 |
| Loading, ms | 24.7 | 15.7 |

The server:

| | Duckstruct | Rust | Rust, 4 threads |
|---|--:|--:|--:|
| `PUT`, µs | 368 | 314 | 512 |
| One in 100 takes longer than, µs | 726 | 727 | 961 |
| `POST /search`, µs | 327 | 206 | 428 |
| One in 100 takes longer than, µs | 602 | 401 | 699 |
| Searches a second, 8 connections | 4,461 | 5,999 | 18,947 |
| The most memory held, MB | 46.2 | 34.3 | 35.5 |

Compiling the server takes `ds` 11.9 s, and `cargo` 3.7 s once its dependencies are built.

What's behind the gaps:

- **A search by itself is 1.15 times as long.** Both spend most of it in `dot`, waiting for vectors to come from memory.
  The rest is the walk's own bookkeeping: `Walk` is taken apart and made again for each vector met, where Rust changes
  it where it is.
- **A request adds 208 µs to that, and 103 in Rust.** With 8 connections, where the server never sleeps, it's about
  105 and 64: HTTP, JSON, and writing scores as text, at about 1 µs each. The rest only shows when requests come
  one at a time. The server then sleeps between them, and starts each with less of what it needs in the processor's
  caches, of which we use more.
- **With 4 threads Rust answers 4 times as many.** Our index can't be shared between threads
  ([why](../../docs/design/vector-db.md#threads)).
- **Memory:** each vector's text and what's made on its way are allocated in between the vectors that are kept.
- **Compiling** is mostly LLVM going over the HTTP library.
