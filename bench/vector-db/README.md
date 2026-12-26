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
  `cargo build --release` as it comes. Its `dot` has as many running sums as ours, and uses AVX2 or AVX-512 where the processor has them, as anyone who
  timed it would end up doing. That's 100 lines there, some of them `unsafe`, and `a.dot(b)` here.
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

Measured on 2026-12-26, best of 10 rounds, vectors of 128 numbers in clusters of 20, with rustc 1.97.0, on 4 cores of a
cloud machine (Intel Xeon, 2.30 GHz) shared with others. Its times move by 10% or so between runs, and at bad moments by
a third, so the rounds are of two whole runs, and each figure is the best of both. Each size is timed by itself, so compare the two
languages within one, rather than one size with the other.

Numbers are sent as Rust writes an `f32`, with 9 digits at most. Python, say, has no `f32`, and writes the same vectors with up to
17: one row is for those.

### 20,000 vectors

The index by itself. Both found 9,999 of the 10,000 nearest:

| | Duckstruct | Rust |
|---|--:|--:|
| Building the index, ms | 1,828 | 1,649 |
| A search, µs | 46.5 | 43.4 |
| One in 100 takes longer than, µs | 90.6 | 86.3 |
| A search for a tag 1 in 4 have, µs | 554 | 541 |
| An exact search, µs | 345 | 340 |
| Saving, ms | 15.8 | 15.6 |
| Loading, ms | 15.6 | 10.9 |

The server:

| | Duckstruct, 1 thread | Rust, 1 thread | Duckstruct, 4 threads | Rust, 4 threads |
|---|--:|--:|--:|--:|
| `PUT`, µs | 149 | 131 | 149 | 147 |
| One in 100 takes longer than, µs | 294 | 253 | 293 | 268 |
| `POST /search`, µs | 99.6 | 87.8 | 99.7 | 98.8 |
| One in 100 takes longer than, µs | 134 | 123 | 136 | 135 |
| Searches a second, 8 connections | 11,659 | 13,298 | 49,233 | 38,828 |
| The same, with numbers of 17 digits | 11,585 | 13,523 | 42,905 | 37,323 |
| Searches a second, while vectors are replaced | 9,758 | 10,771 | 24,401 | 22,284 |
| Vectors replaced a second meanwhile | 1,294 | 1,345 | 2,878 | 2,554 |
| The most memory held, MB | 26.4 | 36.7 | 28.5 | 41 |

### 100,000 vectors

| | Duckstruct | Rust |
|---|--:|--:|
| Building the index, ms | 12,953 | 11,981 |
| A search, µs | 62.6 | 60.4 |
| One in 100 takes longer than, µs | 109 | 108 |
| A search for a tag 1 in 4 have, µs | 305 | 290 |
| An exact search, µs | 1,722 | 1,750 |
| Saving, ms | 76.5 | 85 |
| Loading, ms | 75.5 | 60.1 |

| | Duckstruct, 1 thread | Rust, 1 thread | Duckstruct, 4 threads | Rust, 4 threads |
|---|--:|--:|--:|--:|
| `PUT`, µs | 187 | 171 | 187 | 192 |
| One in 100 takes longer than, µs | 370 | 333 | 368 | 359 |
| `POST /search`, µs | 120 | 111 | 121 | 121 |
| One in 100 takes longer than, µs | 161 | 150 | 165 | 170 |
| Searches a second, 8 connections | 9,547 | 10,509 | 38,885 | 32,411 |
| The same, with numbers of 17 digits | 9,359 | 10,050 | 37,905 | 31,907 |
| Searches a second, while vectors are replaced | 7,939 | 8,348 | 20,414 | 17,797 |
| Vectors replaced a second meanwhile | 1,040 | 1,041 | 2,395 | 2,089 |
| The most memory held, MB | 117 | 155 | 120 | 160 |

Compiling the server takes `ds` 3.9 s, and `cargo` 2.5 s once its dependencies are built.

### What's behind the gaps

- **A search by itself is 1.07 times as long with 20,000 vectors, and 1.04 times with 100,000.** It was 1.19 and 1.28 until the walk was gone through with
  a profiler ([rows.md](../../docs/design/rows.md#the-gap-that-was-left)). What's left is spread out: each step makes an array of
  the vectors to compare with and one of their scores, which Rust doesn't need.
- **An exact search takes about as long,** 0.98 to 1.01 times. It's all `dot`, and waiting for memory.
- **A search for a tag takes 1.02 to 1.05 times as long.** It was 1.3 to 1.5: it waits for the tags of each good match, which are a map for each
  vector, and maps of a few keys now take two cache lines that come together ([rows.md](../../docs/design/rows.md#tags)).
- **Building takes 1.08 to 1.11 times as long,** as it's mostly searches.
- **A request takes more work.** With 300 vectors, so that it's mostly HTTP and JSON, a search for 10 took 48 µs of a processor's time,
  and 38 in Rust, and 52 and 42 with numbers of 17 digits (the middle of 5 runs, in turns). It was 52, and 62, until headers' names were made lower case
  without looking each letter up in Unicode's table, and long numbers read without `strtod`
  ([number-text.md](../../docs/design/number-text.md#reading-one)). What's left is spread over reading HTTP, writing the answer, and memory.
- **One thread answers 88% of what Rust's does with 20,000 vectors, and 91% with 100,000:** the more vectors, the less of it that is.
- **With 4 threads it answers more than Rust's:** 127% with 20,000 vectors and 120% with 100,000. While vectors are replaced it's 109% and 115%,
  and it replaces 113% and 115% as many.
- **A request by itself adds 53 µs to the search,** and 44 in Rust, with one thread and 20,000 vectors. The server sleeps between requests that
  come one at a time, and starts each with less of what it needs in the processor's caches, of which we use more.
- **It holds less memory,** 25 to 30%. It was 6 to 16% before maps of a few keys were made smaller.
- **Compiling** is mostly LLVM's work on the server and the libraries it uses
  ([optimized-builds.md](../../docs/design/optimized-builds.md)).

With 1,000 vectors or so, a search says little about the graph: it gives up once it has met an eighth of them, and compares with them all.
