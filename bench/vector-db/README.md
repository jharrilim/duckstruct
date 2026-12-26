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
- **Both keep their vectors together, and ask ahead.** Duckstruct's are in a [`Rows`](../../docs/design/rows.md). Rust's are in one
  `Vec<f32>` (`rust/src/rows.rs`), and it asks the processor for each some 16 before it's compared, as `Rows` does.
- **Both build the same graph,** from the same made-up vectors and seed. `run.py` stops if they don't find the same
  vectors with the same scores, or if the files they save differ in one byte.
- **Threads:** both servers answer requests on as many threads as `THREADS` says. A thread for each core is how either would run, and
  one thread shows what a request costs. (Duckstruct's has one more, which only accepts connections.)
- **State:** a `Shared` in Duckstruct and an `RwLock` in Rust: many can search at once, and a change is alone.
- They take turns, round by round, and the best of each is kept.
- Compiling is timed for the server alone, with Rust's dependencies built before, and the C that `ds` links programs
  with. `ds` compiles its HTTP and JSON libraries each time, as they're Duckstruct too.

## Results

Measured on 2026-12-26, best of 5 rounds, vectors of 128 numbers in clusters of 20, with rustc 1.97.0, on 4 cores of a
cloud machine (Intel Xeon, 2.30 GHz) shared with others. Its times move by 10% or so between runs, and at bad moments by
a third. Each size is a run of its own, so compare the two languages within one, rather than one size with the other.

### 20,000 vectors

The index by itself. Both found 9,999 of the 10,000 nearest:

| | Duckstruct | Rust |
|---|--:|--:|
| Building the index, ms | 2,921 | 2,017 |
| A search, µs | 65 | 54.6 |
| One in 100 takes longer than, µs | 126 | 106 |
| A search for a tag 1 in 4 have, µs | 1,026 | 918 |
| An exact search, µs | 439 | 401 |
| Saving, ms | 25.5 | 24.2 |
| Loading, ms | 19.6 | 14.3 |

The server:

| | Duckstruct, 1 thread | Rust, 1 thread | Duckstruct, 4 threads | Rust, 4 threads |
|---|--:|--:|--:|--:|
| `PUT`, µs | 231 | 171 | 227 | 215 |
| One in 100 takes longer than, µs | 425 | 351 | 427 | 492 |
| `POST /search`, µs | 160 | 113 | 139 | 136 |
| One in 100 takes longer than, µs | 232 | 176 | 230 | 208 |
| Searches a second, 8 connections | 7,928 | 9,678 | 29,165 | 28,888 |
| The same, while vectors are replaced | 6,445 | 7,821 | 17,973 | 15,399 |
| Vectors replaced a second meanwhile | 949 | 977 | 2,008 | 1,783 |
| The most memory held, MB | 31.7 | 35.7 | 33 | 39 |

### 100,000 vectors

| | Duckstruct | Rust |
|---|--:|--:|
| Building the index, ms | 22,914 | 20,279 |
| A search, µs | 129 | 101 |
| One in 100 takes longer than, µs | 223 | 181 |
| A search for a tag 1 in 4 have, µs | 1,163 | 752 |
| An exact search, µs | 6,465 | 6,530 |
| Saving, ms | 153 | 152 |
| Loading, ms | 109 | 81 |

| | Duckstruct, 1 thread | Rust, 1 thread | Duckstruct, 4 threads | Rust, 4 threads |
|---|--:|--:|--:|--:|
| `PUT`, µs | 329 | 280 | 322 | 345 |
| One in 100 takes longer than, µs | 706 | 542 | 647 | 714 |
| `POST /search`, µs | 242 | 185 | 244 | 240 |
| One in 100 takes longer than, µs | 369 | 317 | 395 | 470 |
| Searches a second, 8 connections | 5,009 | 6,359 | 20,966 | 22,839 |
| The same, while vectors are replaced | 4,000 | 5,021 | 10,662 | 10,090 |
| Vectors replaced a second meanwhile | 605 | 628 | 1,249 | 1,195 |
| The most memory held, MB | 145 | 154 | 147 | 157 |

Compiling the server takes `ds` 4.9 s, and `cargo` 3.6 s once its dependencies are built.

### What's behind the gaps

- **A search by itself is 1.19 times as long with 20,000 vectors, and 1.28 with 100,000.** With 1,000, which all fit in the
  processor's caches, it's 1.06 times (23.3 µs and 21.9). So it isn't the walk's own bookkeeping, but something that grows with how many
  there are. A part is the array of which vectors a walk has met, made new for each layer: Rust clears it in one `memset`, and we
  write it in a loop, 2.6 to 3.6 µs for 100,000 where Rust takes 1.6 to 1.8. That's a third of the gap at most. The rest hasn't been found.
- **An exact search is as quick,** within 10%. It's all `dot`, and waiting for memory.
- **A search for a tag takes 1.1 to 1.5 times as long.** It asks for the tags of each good match, and those are a map for each vector.
- **Building takes 1.13 to 1.45 times as long,** as it's mostly searches.
- **A request takes more work.** With 300 vectors, so that it's mostly HTTP and JSON, a search for 10 took 77 µs of a processor's time,
  and 50 in Rust (the middle of 5 runs, in turns). That's why one thread answers 79 to 82% of what Rust's does.
- **With 4 threads it's about level:** 101% with 20,000 vectors and 92% with 100,000. While vectors are replaced it answers more, 117% and 106%,
  and replaces more, 113% and 105%.
- **A request by itself adds 95 µs to the search,** and 58 in Rust, with one thread and 20,000 vectors. The server sleeps between requests that
  come one at a time, and starts each with less of what it needs in the processor's caches, of which we use more.
- **It holds less memory,** 6 to 15%.
- **Compiling** is mostly LLVM's work on the server and the libraries it uses
  ([optimized-builds.md](../../docs/design/optimized-builds.md)).
