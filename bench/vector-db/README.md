# A whole server against Rust

[`examples/vector-db`](../../examples/vector-db/README.md), a vector database of some 1,400 lines with its tests, and the same
program in Rust. The programs in [`bench/`](../README.md) each do one thing. This times how HTTP, JSON, state that
changes, files and arithmetic add up.

```bash
runt bench-vector-db                        # about six minutes, once built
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
- **Threads:** both servers answer requests on as many threads as `THREADS` says. A thread for each core is how either would run, and
  one thread shows what a request costs. (Duckstruct's has one more, which only accepts connections.)
- **State:** a `Shared` in Duckstruct and an `RwLock` in Rust: many can search at once, and a change is alone.
- They take turns, round by round, and the best of each is kept.
- Compiling is timed for the server alone, with Rust's dependencies built before, and the C that `ds` links programs
  with. `ds` compiles its HTTP and JSON libraries each time, as they're Duckstruct too.

## Results

Measured on 2026-12-25, best of 5 rounds, 20,000 vectors of 128 numbers in 1,000 clusters, with rustc 1.97.0, on
4 cores of a cloud machine (Intel Xeon, 2.30 GHz) shared with others. Its times move by 10% or so between runs, and
at bad moments by a third.

**These are from before the example kept its vectors in a [`Rows`](../../docs/design/rows.md),** which made its searches about a third quicker.
They're to be made again once the Rust does the same.

The index by itself. Both found 9,999 of the 10,000 nearest:

| | Duckstruct | Rust |
|---|--:|--:|
| Building the index, ms | 2,711 | 2,354 |
| A search, µs | 80 | 73 |
| One in 100 takes longer than, µs | 139 | 124 |
| A search for a tag 1 in 4 have, µs | 1,030 | 816 |
| An exact search, µs | 426 | 433 |
| Saving, ms | 26.2 | 22.1 |
| Loading, ms | 18.2 | 12.9 |

The server:

| | Duckstruct, 1 thread | Rust, 1 thread | Duckstruct, 4 threads | Rust, 4 threads |
|---|--:|--:|--:|--:|
| `PUT`, µs | 265 | 230 | 265 | 273 |
| One in 100 takes longer than, µs | 485 | 430 | 498 | 624 |
| `POST /search`, µs | 229 | 143 | 229 | 166 |
| One in 100 takes longer than, µs | 306 | 226 | 330 | 316 |
| Searches a second, 8 connections | 5,644 | 7,183 | 23,790 | 26,046 |
| The same, while vectors are replaced | 4,651 | 5,933 | 13,575 | 13,478 |
| Vectors replaced a second meanwhile | 601 | 742 | 1,295 | 1,607 |
| The most memory held, MB | 32.4 | 35.8 | 34.1 | 38.8 |

Compiling the server takes `ds` 6.3 s, and `cargo` 3.6 s once its dependencies are built.

What's behind the gaps:

- **A search by itself is 1.10 times as long.** Both spend most of it in `dot`, waiting for vectors to come from memory.
  The rest is the walk's own bookkeeping: `Walk` is taken apart and made again for each vector met, where Rust changes
  it where it is.
- **With 4 threads it answers 91% of what Rust does,** and as many while vectors are replaced. It was 71% when only searches were on
  several threads, and one did the HTTP and JSON for all. The same machine, in turns: 14,900 a second before, 19,900 now.
- **A request takes more work:** some 180 µs of a processor's time, and 140 in Rust, as counted while both were busy. The search is 7
  of those 40. The system calls are as many. So the rest is in reading JSON, writing scores as text (1 µs each)
  and HTTP. That's why it's 79% of Rust's with one thread.
- **Scores are written 20 times as fast since these tables were made** ([number-text.md](../../docs/design/number-text.md)). With 300
  vectors, so that a request is mostly HTTP and JSON, a search for 10 took 71 µs of the processor's time before, 57 now, and 38 in Rust
  (the middle of 7 runs, in turns). The tables are to be made again on a quieter machine: in two tries, Rust's own times were up to twice
  as long as here.
- **A request by itself adds 149 µs to the search,** and 70 to 93 in Rust. The server sleeps between requests that come one at a time,
  and starts each with less of what it needs in the processor's caches, of which we use more.
- **Compiling** is mostly LLVM's work on the server and the libraries it uses, all of it done again each time
  ([optimized-builds.md](../../docs/design/optimized-builds.md)).
