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
| Building the index, ms | 2,347 | 2,011 |
| A search, µs | 61.7 | 57.1 |
| One in 100 takes longer than, µs | 106 | 101 |
| A search for a tag 1 in 4 have, µs | 964 | 765 |
| An exact search, µs | 407 | 374 |
| Saving, ms | 23 | 22.5 |
| Loading, ms | 19.3 | 12.6 |

The server:

| | Duckstruct, 1 thread | Rust, 1 thread | Duckstruct, 4 threads | Rust, 4 threads |
|---|--:|--:|--:|--:|
| `PUT`, µs | 187 | 162 | 182 | 173 |
| One in 100 takes longer than, µs | 381 | 317 | 371 | 328 |
| `POST /search`, µs | 129 | 112 | 129 | 118 |
| One in 100 takes longer than, µs | 167 | 149 | 170 | 156 |
| Searches a second, 8 connections | 8,754 | 10,621 | 38,739 | 36,240 |
| The same, while vectors are replaced | 7,272 | 8,428 | 20,846 | 19,225 |
| Vectors replaced a second meanwhile | 996 | 1,054 | 2,265 | 2,216 |
| The most memory held, MB | 32.2 | 36 | 34 | 40.4 |

### 100,000 vectors

| | Duckstruct | Rust |
|---|--:|--:|
| Building the index, ms | 16,670 | 15,635 |
| A search, µs | 88.4 | 85.2 |
| One in 100 takes longer than, µs | 140 | 140 |
| A search for a tag 1 in 4 have, µs | 719 | 475 |
| An exact search, µs | 2,765 | 2,428 |
| Saving, ms | 103 | 114 |
| Loading, ms | 86.1 | 64 |

| | Duckstruct, 1 thread | Rust, 1 thread | Duckstruct, 4 threads | Rust, 4 threads |
|---|--:|--:|--:|--:|
| `PUT`, µs | 262 | 234 | 259 | 256 |
| One in 100 takes longer than, µs | 504 | 433 | 504 | 476 |
| `POST /search`, µs | 167 | 152 | 168 | 168 |
| One in 100 takes longer than, µs | 220 | 207 | 223 | 237 |
| Searches a second, 8 connections | 6,823 | 7,278 | 31,446 | 28,601 |
| The same, while vectors are replaced | 5,547 | 5,946 | 15,084 | 14,209 |
| Vectors replaced a second meanwhile | 749 | 742 | 1,842 | 1,691 |
| The most memory held, MB | 145 | 155 | 148 | 159 |

Compiling the server takes `ds` 4.6 s, and `cargo` 3.0 s once its dependencies are built.

### What's behind the gaps

- **A search by itself is 1.08 times as long with 20,000 vectors, and 1.04 with 100,000.** It was 1.19 and 1.28 until the walk was gone through with
  a profiler ([rows.md](../../docs/design/rows.md#the-gap-that-was-left)). What's left is spread out: each step makes an array of
  the vectors to compare with and one of their scores, which Rust doesn't need.
- **An exact search takes 1.09 to 1.14 times as long.** It's all `dot`, and waiting for memory.
- **A search for a tag takes 1.3 to 1.5 times as long.** It asks for the tags of each good match, and those are a map for each vector.
- **Building takes 1.07 to 1.17 times as long,** as it's mostly searches.
- **A request takes more work.** With 300 vectors, so that it's mostly HTTP and JSON, a search for 10 took 57 µs of a processor's time,
  and 38 in Rust (the middle of 5 runs, in turns). That's why one thread answers 82 to 94% of what Rust's does: the more vectors, the
  less of it that is.
- **With 4 threads it answers more than Rust's:** 107% with 20,000 vectors and 110% with 100,000. While vectors are replaced it's 108% and 106%,
  and it replaces 102% and 109% as many.
- **A request by itself adds 67 µs to the search,** and 55 in Rust, with one thread and 20,000 vectors. The server sleeps between requests that
  come one at a time, and starts each with less of what it needs in the processor's caches, of which we use more.
- **It holds less memory,** 6 to 16%.
- **Compiling** is mostly LLVM's work on the server and the libraries it uses
  ([optimized-builds.md](../../docs/design/optimized-builds.md)).

With 1,000 vectors or so, a search says little about the graph: it gives up once it has met an eighth of them, and compares with them all.
