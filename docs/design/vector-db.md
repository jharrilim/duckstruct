# A vector database, as an example

Status: built. How it does against Rust is [below](#against-rust). The other measurements are of prototypes, on
4 cores, best of 9 in turns unless it says otherwise.

## Goal

A program of a realistic size, in `examples/vector-db`, that does what one in use would: files, a server,
JSON, state that changes, and a lot of arithmetic. It's there to

- show how a larger program is laid out,
- find what the language lacks, and what's slow, that programs of 30 lines don't, and
- be measured against the same program in Rust.

The benchmarks in `bench/` each time one thing. This times how they add up.

## What it does

It keeps vectors, each with an id and some metadata, and finds the ones nearest to another. It doesn't make
the vectors: they come from whatever model the caller uses.

| Request | Does |
|---|---|
| `PUT /vectors/:id` | Adds or replaces one: `{"vector": [...], "tags": {"lang": "en"}}` |
| `GET /vectors/:id` | Gives it back |
| `DELETE /vectors/:id` | Removes it |
| `POST /search` | `{"vector": [...], "k": 10, "tags": {"lang": "en"}}`: the nearest `k` with those tags, each with its id, score and tags. `"exact": true` asks for the exact search, and `"candidates"` how many to look for |
| `POST /save` | Writes the file |
| `GET /stats` | How many there are, how many dimensions, what's been asked |

Settings come from the environment, as `examples/api-server`'s do: `PORT`, `DATA`, `DIMENSIONS`.

## Decisions

1. **One task holds the index, and the others ask it.** Nothing can be assigned, so a handler can't change
   an index in a variable. A task that takes requests from a channel, and calls itself with the index each
   one leaves, can:

   ```duckstruct nocheck
   f keep(index: Index): Task<Index> = match asks.recv().await {
     Option::Some { value: ask } => keep(take(index, ask)).await,
     Option::None => index,
   }
   ```

   Each request carries a channel for its answer. This was the biggest unknown, and it works: a change and
   its answer take 0.7 µs, as many at 10,000 changes as at 80,000, so the arrays in the index are changed in
   place. Behind the HTTP server it answered 8,500 requests a second, with a Python client that was likely
   the slower side. (It's a `Shared` now, which all threads read: see [Threads](#threads).)
2. **Cosine similarity only.** Vectors are scaled to length 1 as they're added, so comparing two is a dot
   product. Other measures would be more code and no new question.
3. **Each vector is an array of its own,** `[[f32]]`, not a part of one long `[f32]`. It's the natural way
   to write it, and also the quicker one today (13 ms against 20: see below). (They're in a `Rows` now, which has
   blocks of many: [rows.md](rows.md).)
4. **Two searches.** *Exact* compares with every vector. *Graph* is HNSW: each vector is linked to some near
   ones, on layers that thin out by 16 each, and a search walks from link to link towards the query. Exact
   is what the graph is checked against, so it comes first.
5. **The usual HNSW settings:** 16 links (32 on the lowest layer), 100 candidates while building, and 50
   while searching unless the request says.
6. **Links are `[[i32]]` too.** One long array takes 10 ns a change and nested ones 30, with 200,000 vectors.
   Adding a vector takes some 200 µs and changes a few dozen links, so that's under 1% of it.
7. **Removing marks a vector as gone.** A search still walks through it, but doesn't return it. Its place is
   taken back when the graph is next built from nothing, which `POST /save` does once a quarter are gone.
   That holds up other requests. Replacing a vector removes the one there was and adds another.
8. **A filter is asked during the walk,** which goes through vectors that don't fit but doesn't count them.
   When few fit, the walk goes on for long. So it gives up once it has met an eighth of all vectors, and
   it's an exact search instead ([why an eighth](#where-to-change-over)). Nothing has to be counted ahead.
9. **Saving writes a new file and renames it** over the old one, so a crash leaves one or the other. What
   was added since the last save is lost in a crash, and the README says so. A log of changes is left out.
10. **Only one of several vectors that are the same is in the graph.** The others hang off it, in a chain that a
    search follows. The usual way of choosing links drops those between equals: of 2,000 vectors that are all
    the same, only 17 could ever be found. That isn't far-fetched, as a text that's stored twice gives the
    same vector.
11. **Everything random is worked out from a seed,** by a generator in the program, so that two runs, and
    the Rust version, build the same graph. A vector's layer is the number of zero hex digits its random
    number ends in, which needs no logarithm to agree on.

## Layout

```text
examples/vector-db/
  duckstruct.toml
  README.md
  src/
    main.ds       settings, and starting the server
    api.ds        what requests and answers look like, and the routes
    store.ds      what requests share: the index
    index.ds      ids, tags, vectors: add, remove, search
    exact.ds      comparing with every vector
    graph.ds      HNSW
    best.ds       the best few an exact search has met
    heap.ds       a heap, for the graph's searches
    vectors.ds    scaling to length 1
    seeded.ds     numbers worked out from a seed
    disk.ds       the file
    saver.ds      the task that writes it, so that two saves don't at once
    sample.ds     made-up vectors, for tests and measuring
```

Each has its tests beside it. `tests/examples.rs` builds every example and runs its tests: nothing did before. Next to it goes `examples/README.md`'s entry.

The Rust version and what measures both are in `bench/vector-db/`, so the example stays only an example.

## What the prototypes found

### Comparing vectors

An exact search through 100,000 vectors of 128 `f32`s (51 MB):

| | ms |
|---|--:|
| Duckstruct, one long array | 19.5 |
| Duckstruct, one long array, 8 running sums by hand | 21.4 |
| Duckstruct, an array each | 12.9 |
| Duckstruct, an array each, 8 running sums by hand | 19.3 |
| Rust, `zip` and `sum` | 13.5 |
| Rust, 8 running sums by hand | **2.7** |
| Rust, 32 running sums, AVX2 and FMA | 2.8 |

- **Plain against plain we're level.** Neither adds several at a time, as the order floats are added in
  changes how the sum is rounded.
- **Rust has a way out, and we don't.** 8 running sums make it 5 times as fast. The same in Duckstruct is
  slower than the plain loop: it still checks each index, so LLVM can't use the wide instructions.
- **Letting LLVM add in any order isn't enough.** Marking our sums so, by hand in the IR, gave 12.7 ms, and
  7.3 with AVX2. The check of `b[i]` in each round is still in the way.
- Past 2.7 ms it's memory that's waited for: 19 GB a second.

So there's now a `dot`: a method, `a.dot(b)`, for arrays of floats.

- The lengths are compared once, before the loop. Different ones stop the program, or are an error when
  they're known as it's compiled.
- **The order is part of what it promises:** 16 running sums, added up in a set order, and then what's left
  over. The answer is then the same on every processor, in JavaScript, and when it's worked out by the
  checker. "Any order" would let it depend on the machine.

Why 16, from a loop in C, in nanoseconds for one `dot` in the cache:

| Running sums | 15 numbers | 31 | 128 | 384 | 1,536 |
|---|--:|--:|--:|--:|--:|
| 1 | 4.8 | 9.9 | 52.9 | 211 | 926 |
| 8 | 4.2 | 5.6 | 10.7 | 29.8 | 135 |
| 16 | 5.3 | 6.9 | 9.7 | 26.9 | 128 |
| 32 | 5.7 | 11.2 | 9.8 | 28.0 | 138 |
| 64 | 6.2 | 11.4 | 12.9 | 33.4 | 142 |
| 16, with AVX2 | 6.7 | 7.3 | 7.1 | 19.1 | 95 |

16 `f32`s are four 128-bit registers. That's as many additions as a processor does at once where each takes
four cycles, so an older one than this gains more from 16 over 8. 32 gains nothing here, and leaves more over to
do one by one. The order can't change later, but how it's done can: a version for AVX2 would give the same
answers. It's left out for now, as for vectors in memory it's mostly the memory that's waited for.

It gave, for vectors of 128 `f32`s in an array each:

| | Before | With `dot` | Rust, 16 running sums by hand |
|---|--:|--:|--:|
| 1,000 vectors, in the cache | 0.062 ms | 0.013 ms | 0.022 ms |
| 100,000 vectors, 51 MB | 13.7 ms | 4.5 to 9.8 ms | 6.7 to 10.6 ms |
| The example's server, 20,000 vectors, a whole request | 3.4 to 3.6 ms | 1.6 to 2.2 ms | |

The machine's memory was quicker at some times than at others, hence the ranges. In one long array Rust
took 2.9 to 5.1 ms for the same: that the vectors are apart costs both languages about as much again.

**A round of 8 written by hand** is quick too now. An index worked out from the loop's, like `r * 8 + 7`, only
goes up, so it's asked ahead of the loop whether the first and the last are in the array (see
[cheaper-checks.md](cheaper-checks.md)). `by8` of 128 numbers went from 112 ns to about 15.

### Does the graph find the right ones?

A prototype in Rust, 20,000 vectors of 128, the 10 nearest, 50 candidates:

| Data | Found, of the true 10 | Compared with | Time |
|---|--:|--:|--:|
| 200 clusters, close together | 100% | 426 | 73 µs |
| 1,000 clusters, spread out | 99.9% | 1,092 | 131 µs |
| Uniformly random | 42% | 1,452 | 142 µs |

Random vectors in 128 dimensions are all about as far from each other, so no index does well. What models give
is in clusters. We measure on the second row's data, and always give the share found next to the time:
without it, a search that gives up early looks quick.

### Where to change over

20,000 vectors of 128 in 1,000 clusters, the 10 nearest of those that fit, 50 candidates. The walk is let go
on until it's done here, however many it meets:

| Fit | Exact | Walk | Found by the walk |
|---|--:|--:|--:|
| All | 595 µs | **125 µs** | 100% |
| 1 in 2 | 578 µs | **221 µs** | 99.8% |
| 1 in 4 | 599 µs | **412 µs** | 99.6% |
| 1 in 8 | **641 µs** | 843 µs | 99.6% |
| 1 in 16 | **636 µs** | 1,462 µs | 100% |
| 1 in 64 | **615 µs** | 3,904 µs | 100% |

A walk takes 5 to 10 times as long for each vector it meets as an exact search does: it has a heap to keep,
and the next vector is anywhere in memory. Giving up after an eighth of them comes to about one exact search
more at worst. It gave up on none of 200 searches at 1 in 2, on 183 at 1 in 4, and on all from 1 in 8 on.

The same rule looks after an index that's still small, where exact is quicker anyway.

### Building the graph

Adding those 20,000 took 4.1 to 4.6 s, against 3.1 to 3.2 for the prototype in Rust, and a search 121 to
127 µs against 85 to 105. The prototype's data is much the same, but isn't the same: step 5 compares them
properly. A first version, that changed the layers with `for links in graph.layers { links.push([]) }`, took
11 s, as that copied each layer. (It doesn't any more, and is as quick: see
[taken-elements.md](taken-elements.md). The example is back to it.)

### JSON

Reading `{"row": [128 numbers]}` into a struct takes **85 µs**: as long as finding the answer. Splitting the
text and parsing each number takes Rust 7 µs. That isn't a JSON parser, so it's a floor, but the gap is ours to
look into.

The parser went over the text's characters first, making a list of tokens, and then over those. Now it's one loop
over the bytes, with no tokens (`crates/std/ds/json.ds`). Numbers are worked out from their digits where that's
exact, up to 2^53 and a power of ten of up to 22, and only given to `strtod` otherwise. For a body of
2.6 KB, 128 numbers:

| | Before | Now |
|---|--:|--:|
| Checking that it's UTF-8, and making it text | 16 µs | 1.3 µs |
| Reading the JSON | 105 µs | 13 µs |

It gives the same for 19,003 valid texts made at random. Of 11,032 that aren't valid, 288 now have another error
reported: the first one in the text, where it was one the first pass had met further on.

### Files

12,800,000 `f32`s, or 51 MB:

| | ms | Now |
|---|--:|--:|
| To bytes, a number at a time | 305 | 18, with `to_le_bytes` |
| Writing | 24 | |
| Reading | 17 | |
| Back to an array, a number at a time | 47 | 18, with `read_f32s_le` |

Both conversions are a copy of memory. `xs.to_bytes()` on an `[f32]` isn't it: it wants each number to be a
byte. So arrays of numbers have `to_le_bytes` and `to_be_bytes`, as a number does, and bytes have
`read_f32s_le(at, count)` and the like for each type. JavaScript has them too.

The file starts with 8 bytes that say what it is. Then come lists of `i32`s and texts, each after its
length: the sizes, the ids, the tags and the graph's links. The vectors are last, all in one piece. They're
written and read 1,000 at a time, so neither the file nor what's in memory at once has to stay below the
2 GB that `bytes` can hold.

In the server, with 20,000 vectors of 128 numbers in 1,000 clusters, a file of 13 MB:

| | One thread, ms | 4 threads, ms |
|---|--:|--:|
| `POST /save` | 39 to 47 | 32 to 38 |
| The longest another request waited meanwhile | 15 to 21 | 4 |
| Starting with the file | 30 | 30 |

With one thread, 5 to 9 ms of that wait is making bytes of everything but the vectors, in one go. While it's written, others are
answered between the pieces. With 4, the others go on meanwhile.

### Threads

A thread was given a copy of what it uses. For this index that was **14.5 ms** each time, against 0.13 for a
search. So searches ran on the one thread that has the index, and one that took long held up the rest.

Values never change, so then threads shared them ([sharing.md](sharing.md)), and the keeper had each search done on
a thread. HTTP, JSON and changes were still the one thread's, which was the limit: 71% of Rust's searches a second.

Now the server answers on several threads, and the index is in a `Shared` that they all read
([http-threads.md](http-threads.md)). The keeper, its questions and the channels for the answers are gone: 162 lines are now 88,
and handlers no longer wait for anything but a save. A request stays on one thread, where a slow search holds up that thread's
other connections. The number of searches is in a `Shared` of its own, as counting would otherwise be a change to the index.

### Against Rust

[`bench/vector-db`](../../bench/vector-db/README.md) has the whole tables, and what's behind them. Both build the same
graph, find the same vectors, and save the same bytes. "Before" is an earlier, shorter run, with the compiler as it was
at the start of step 5, and one thread:

| | Before | Now, 4 threads | Rust, 4 threads |
|---|--:|--:|--:|
| Building the index | 3,773 ms | 2,197 ms | 1,961 ms |
| A search | 136 µs | 58 µs | 56 µs |
| A search for a tag | 1,472 µs | 791 µs | 742 µs |
| `PUT` | 539 µs | 183 µs | 170 µs |
| `POST /search` | 441 µs | 126 µs | 114 µs |
| Searches a second, 8 connections | 2,846 | 42,904 | 36,386 |
| The same, while vectors are replaced | | 20,479 | 19,404 |
| The most memory held | 46 MB | 28 MB | 40 MB |
| Compiling | 12.6 s | 4.5 s | 3.3 s |

("Before" was on a slower machine: Rust built the index in 3,116 ms on one like it. Building took 8% less than before when the two
were timed in turns.)

What it took: the JSON parser, asking the system about sockets only when there's nothing else to do and writing to them
straight away ([net.md](net.md)), counting references only on the side of an `if` that needs it
([memory-management.md](memory-management.md)), answering on several threads ([sharing.md](sharing.md), [http-threads.md](http-threads.md)),
and keeping the vectors together ([rows.md](rows.md)), which the Rust version does since too.

## Gaps

What's fixed, and with which step:

| Gap | Kind | Step |
|---|---|---|
| `==` on arrays or tuples known when compiling compared their numbers' types too: with `f same(xs: [i32]): [i32] = for x in xs { x }`, `same([5, 6]) == [5, 6]` was `false` | Wrong answer | 1 |
| `0.1` inside a pattern (`P { x: 0.1 }`, `[0.1, ...rest]`) never matched an `f32`, and `match x { 0.1 => ... }` didn't where `x` was known | Wrong answer | 1 |
| A value from a channel was accepted as any type, and so was what a function gives that calls itself, where only its arguments say (`f first(xs, i) = if ... { xs[i] } else { first(xs, i + 1) }`) | Missed error | 1 |
| A function that calls itself with a new type each time (`grows([x])`) hung the compiler, or overflowed its stack | Crash | 1 |
| A generic function couldn't name its type parameter in its body (`let c: Channel<T> = channel()`) | Missing | 1 |
| Errors about `Type::decode`'s argument left out its name, and one about a `use` underlined the comment after it too | Message | 1 |
| No dot product, and no way to write a quick one | Missing | 2 |
| An index like `r * 8 + 7`, or `y * width + x`, was checked in every round, so LLVM couldn't do several at a time | Slow | 2 |
| Reading a field of a struct in a loop's state (`state.heap.count`) made the checker forget the rest of the struct, so `state.heap` could no longer be passed as a `Heap` | Refused | 3 |
| Passing something made from `links` to a function whose parameter is also called `links`, inside a loop, overflowed the compiler's stack | Crash | 3 |
| `[:]` and a `Map<string, i32>` couldn't both be a function's `T`, as `[]` and an `[i32]` can | Refused | 3 |
| An error's underline went on through the comment after the expression, as far as the next function | Message | 3 |
| No quick way between `[f32]` and bytes | Missing | 4 |
| A function called `read` or `write`, called from further up in the file, was taken for `file`'s | Refused | 4 |
| A loop starting from `{ pieces: [], end: 0 }`, in a function of any `T`, couldn't fill the array | Refused | 4 |
| `Result::Ok { ... }` at the end of a function with a `?` is an error that didn't say the function adds the `Ok` itself | Message | 4 |
| Reading numbers from JSON was slow, and so was making text of bytes | Slow | 5 |
| A request that goes through channels asked the system 8 times whether there was anything new on a socket | Slow | 5 |
| A function that gives a struct back as it was, or changed, counted each of its parts up and down either way. The graph's walk does so for each vector it meets | Slow | 5 |
| A parameter called `is`, or any other keyword, made errors through the rest of the file: 35 of them, now 1 | Message | 4 |
| The keeper's task kept something of every request it had answered, about 580 bytes, so the server grew for as long as it ran. An async function that ends by waiting for itself now goes back to its start | Leak | Sharing |
| Memory freed on another thread wasn't used again by the one that needed it | Leak | Sharing |
| A program that gave an array to a thread, and changed one of the same type, could use freed memory | Crash | Sharing |
| `read` gave nothing for `/proc`'s files | Wrong answer | Sharing |
| Threads couldn't share a large value | Missing | Sharing |
| Letting go of a channel that had channels left in it hung the program, once it had threads | Hang | Sharing |
| A parameter without a type, whose field is read before it's given to a function that takes a struct (`f(index) = { let had = index.places.has(id); index::put(index, ...) }`), was only what was read of it in there: "`{ places: _ }` has no `ids`" | Refused | HTTP on threads |
| Such a function couldn't be given for an `f(T): T` either: "`T` can't be both `Index` and `{ places: _ }`" | Refused | HTTP on threads |
| No way to write a struct with some fields changed. `index.ds` wrote every field of its `Index` out three times, and `graph.ds` its `Walk` four. Now it's `Index { ...index, places }` ([struct-update.md](struct-update.md)) | Missing | After |
| `for x in xs { x.push(1) }` copied each `x`, even when nothing else held `xs`. Now each is taken out of it ([taken-elements.md](taken-elements.md)), and the graph's layers are changed by such a loop | Slow | After |
| Writing an `f32` as text took about 1 µs, as it tried more and more digits until the number came back the same. Now it takes about 0.05 ([number-text.md](number-text.md)) | Slow | After |
| `to_lowercase` searched Unicode's table for each character, twice, plain letters too, so an HTTP server took 5 µs or more of each request over its headers' names. Text that's all ASCII now takes 22 ns where it took 465, for `Content-Length` | Slow | After |
| JSON's numbers of 16 digits or more went to `strtod` ([number-text.md](number-text.md#reading-one)) | Slow | After |

What's left:

| Gap | Kind | When |
|---|---|---|
| No heap in the standard library. The example's is 40 lines of plain code and quick enough, so it can stay there. It would be worth adding once a second program wants one | Missing | To be decided |
| `random` can't be given a seed. What suited the example isn't a generator, which would be one more thing to hand on, but the `at`th number of a seed: `bits(seed, at)`, in 10 lines | Missing | To be decided |
| Vectors are wherever they were allocated, among what else each request made. A search through them takes about twice as long as through ones made together: 12.5 ms for 50,000 of 128 numbers, where the prototype took 13 for 100,000. The graph's walk waits for them too, wherever they are | Slow | Fixed after, with `Rows`: [rows.md](rows.md) |
| A request that comes alone waits longer than the server works on it, as its caches are cold by then and it uses more of them than Rust's does | Slow | To be decided |
| Compiling takes twice as long as Rust's with its dependencies built, mostly LLVM's work on the program and the libraries it uses. It took three times as long | Slow | Built, in [optimized-builds.md](optimized-builds.md): `--incremental` takes about 2 s after an edit |

Smaller ones, met and written around, and fixed after: there were no literals like `1e30`; a parameter
couldn't be a pattern (`f((x, y)) = ...`); and a struct had to come before a function that makes one, which a
function needn't.

## Steps

Each is a pull request that leaves an example that runs. A bug the example meets is fixed in the step that
meets it, with a test, and not worked around in the example.

1. **The server, with exact search:** the routes, the task that holds the index, tags and filters, and tests.
   Built. With 50,000 vectors of 128 numbers, a `PUT` takes 127 µs of the server's time, most of it reading
   the JSON, and it holds 91 MB, 24 of them the numbers.
2. **`dot`,** and the check for a round of 8. Built.
3. **The graph,** the heap and the made-up data. A test wants at least 95% found. Built. In the server, with
   10,000 vectors, a `PUT` takes 408 µs of its time, and a search 0.7 ms, most of it JSON and HTTP.
4. **Saving and loading,** and numbers to and from bytes. Built: see [Files](#files).
5. **Rust and the measurements:** building, loading, a search (the middle one and the slowest in a hundred),
   requests a second, memory, the share found, and how long each takes to compile. Then JSON, and whatever
   else turned out to be behind. Built: see [Against Rust](#against-rust).

The Rust version is what a Rust programmer would write, with the same graph, settings and data, `axum` and
`serde`. It has `dot`'s 16 running sums, as anyone who measured it would add some. Both have to find the same
vectors: `dot`'s set order makes that a fair thing to ask.
