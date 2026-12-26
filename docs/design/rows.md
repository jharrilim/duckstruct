# `Rows`: many vectors, kept together

Status: built, `crates/std/ds/rows.ds` and `examples/vector-db`, with [what they measured](#as-built). The measurements up to there are of prototypes:
[the vector database](vector-db.md) itself, changed to call a few lines of C.

The vector database keeps an array for each vector, `[[f32]]`. Each is wherever it was allocated, among what else its request made, and a
search through them all takes about twice as long as through vectors made one after another. This started as a way to put them together.
Measuring found that to be half of it, and the smaller half for the searches it does most.

## What was measured

### Two kinds of waiting

A dot product of 128 `f32`s takes 12 ns when they're in the cache. The rest is waiting for memory. In C, ns for each vector of 100,000:

| | One after another | Hopping about | Hopping, asked for ahead |
|---|--:|--:|--:|
| Apart, among other things | 122 | 154 | 65 |
| Apart, nothing between | 44 | 120 | 44 |
| 64 to a block | 41 | 121 | 41 |
| 1,000 to a block | 40 | 115 | 45 |
| All in one | 40 | 123 | 40 |
| All in one, with 2 MB pages | 36 | 109 | 36 |

- **An exact search goes through all of them,** and there it matters where they are: the processor sees where a loop is going and fetches
  what comes next, but only if that's next in memory.
- **A walk along the graph hops,** and being together does little for it by itself. But it knows where it's going: a vector's 32 links, of which it
  compares every one. Telling the processor to fetch them all before comparing the first makes it 2.5 to 3 times as quick, as they arrive
  while others are compared.
- **1,000 to a block is as good as all in one.** So is 64.

### In the program

`engine.ds`, with other things allocated between the vectors, as a server's requests leave. All four variants found the same vectors,
with the same scores. 20,000 vectors of 128, best of 4 in turns:

| | Building | A search | An exact one | For a tag |
|---|--:|--:|--:|--:|
| As it is | 2,948 ms | 90 µs | 676 µs | 1,320 µs |
| One array, asking ahead | 2,492 ms | 64 µs | 367 µs | 942 µs |
| Blocks of 1,024, asking ahead | **2,427 ms** | **64 µs** | 375 µs | 962 µs |

60,000 vectors, 31 MB, which is past the 8 MB of this machine's nearer caches. The first row is from one run, and the others the best of 2,
at a quieter moment, so the first is only roughly comparable:

| | Building | A search | An exact one | For a tag |
|---|--:|--:|--:|--:|
| As it is | 20.3 s | 348 µs | 8.6 ms | 1,164 µs |
| Apart still, asking ahead | 13.5 s | 116 µs | 6.9 ms | 851 µs |
| One array, asking ahead | 11.6 s | **79 µs** | **1.1 ms** | **576 µs** |
| Blocks of 1,024, asking ahead | **10.2 s** | 91 µs | 1.2 ms | 738 µs |

Asking ahead is most of what a search gains, and being together about a third more on top. For an exact search it's the other way round.

(In the same run as the first row, one array took 117 µs and blocks 129: 3 and 2.7 times as quick.) Rust's as it is took 129 µs and 17 s.

With 10,000 vectors of 768 numbers, a search went from 248 µs to 170 in one array and 206 in blocks, and building from 3.8 s to 3.3 and
3.8. That's one point where blocks were clearly behind. It was [large pages](large-pages.md): a block is 3 MB there, below the 4 MB from which
they're asked for, where the one array has them.

### What one array costs

While `POST /save` writes a snapshot of the index, the first change has to copy what the snapshot also holds. With 100,000 vectors of 128,
the first change, and each one after:

| | First | After |
|---|--:|--:|
| An array each | 0.5 to 1.5 ms | under 0.1 µs |
| One array | **13 to 16 ms** | 0.25 µs |
| Blocks of 1,000 | 0.02 to 0.2 ms | 0.2 µs |

A change is alone with the index, so every search waits those 13 ms, and it's 51 MB more memory. With blocks, only the last is copied.

## Decisions

1. **Blocks, not one array.** Nearly as quick, and a change never costs more than a block. It also has no moment of holding everything twice.
2. **A type in the standard library, `Rows`,** in a module `rows`. What makes it quick is asking for memory ahead, which isn't something a
   program should have to write. It isn't something it could write well either: how far ahead, and how much of each, depends on the machine.
3. **The operation that matters takes many places at once:** `rows.dots(places, query)`. That's what gives it something to ask for ahead.
   It says nothing about memory, and does the same on both backends: in JavaScript it's just a loop.
4. **Rows are the length `Rows::new` is told.** A row of another length stops the program, as `dot` does with two lengths.
5. **`Rows` is written in Duckstruct,** in the module, over `[[T]]`. Two hidden helpers are all the compiler gets, as `__emptied` and others
   are. `xs.__dot_at(at, ys, from, count)` is the dot product of a part of one array with a part of another, checked once ahead of the loop.
   `xs.__fetch(at, count)` asks for a part and gives nothing. Neither knows of rows: a product of two matrices is made of the first one too.
6. **`dots` adds in `dot`'s order,** so it gives exactly what `dot` does, and the graph built is the same.

```duckstruct nocheck
use rows::{ Rows }

let vectors: Rows<f32> = Rows::new(128)
let vectors = vectors.push(vector)

vectors.length()                 // how many rows
vectors.row(7)                   // a copy of one, an [f32]
vectors.dot(7, query)            // row 7 with `query`
vectors.dots([3, 9, 4], query)   // those rows with it, in that order
```

It has to be declared a `Rows<f32>`, or a program doesn't say what it holds until the first row.

For files, `rows.numbers(from, to)` gives some rows' numbers in one array, and `rows.push_all(numbers)` takes them: the example writes and
reads 1,000 at a time already.

`T` is a type of float, as for `dot`. An opaque struct, so a program can't rely on the blocks.

### What was left out

- **Making `[[f32]]` itself lie together.** Each array can be changed, shared and outlive the others, so each needs its own count and length.
  The compiler would have to show that none do, for all of a program. And the walk would still wait for each.
- **Placing them better when they're allocated,** by a pool for each size: the pool has that already, up to 1 KB. It's the other arrays of the
  same size that are between them. 768 numbers are past it.
- **A `fetch` that programs call,** or a compiler that sees `vectors[place].dot(q)` in a loop and asks ahead itself. The first is easy to get
  wrong with nothing to show for it. The second is worth another look if other programs turn out to hop like this.
- **Shapes, strides and views:** that's a tensor, and [another thing](#next-to-tensors).
- **Smaller numbers** (`bf16`, `i8`), which would halve or quarter what's waited for. `Rows<bf16>` comes with `T`. `i8` needs a scale for each
  row and gives other scores, so it's a question of its own.

### Next to tensors

[Tensors](https://github.com/jharrilim/duckstruct/issues/60) are asked for too, and `Rows` looks like one of two dimensions. They want
opposite things of memory:

| | `Rows` | A tensor |
|---|---|---|
| What it's for | A collection that grows, and is searched | Numbers of a set shape, calculated with |
| In memory | In blocks, so adding one never copies the rest | In one piece, so it can be reshaped without a copy, and given to C or a GPU as one pointer |
| Its rows | Any few, wherever they are, asked for ahead | All of them, in order |

So neither is made of the other, but they share what's under them. A tensor's product can use `__dot_at`. And a block is nothing but its
rows' numbers, one after another, with no header or padding: rows × width, as a tensor has them, so one could be made of a block without
a copy.

## In the example

- `Index.vectors` is a `Rows<f32>`, and so are the parameters of `graph.ds` and `exact.ds`.
- A step of a walk first gathers the links it hasn't met, then compares them in one `dots`, then goes through the scores in the same order
  as now. `linked_back` compares with all of a vector's links the same way.
- `spread_out` still stops at the first that rules a vector out, so it compares one at a time, with `dot`.
- `disk.ds` writes `numbers(first, last)` instead of flattening, and `packed` copies rows.

**Rust gets the same.** A Rust programmer who had measured this would keep one `Vec<f32>`, and could ask ahead too. So its version in
`bench/vector-db` will do both, as it has `dot`'s 16 sums. Otherwise the table would say more about the program than the language.

## Steps

Each is a pull request, and leaves an example that runs.

1. **Built. The two helpers and `Rows`,** on both backends, with its reference page and tests: each type of float, rows shorter than 16 and ones that
   leave some over, rows across a block's end, a snapshot held while more are pushed, and the errors.
2. **Built. The example,** with the same file format and the same results.
3. **Built. Rust's version, and the tables** in `bench/vector-db/README.md`, all made again, with 20,000 vectors and with 100,000: what this changes
   shows most in the second. They're due already.

## What could go wrong

- **More work where it's all in the cache.** With a few thousand vectors, asking ahead costs some 1 ns each for nothing. The C loop showed no
  loss at 1,000 vectors, but step 2 has to check the whole program there.
- **A small array for each step of a walk,** of the places and of the scores. It's in the prototype's times above, and it's still quicker.
  If it shows, `dots` can be made one loop with what uses it, as [`merge.rs`](effects.md) does.
- **Other processors.** An ARM one has the same instruction under another name, through LLVM's own `prefetch`. It isn't measured on one.

## As built

**Blocks are by size: 4 MB or more,** the least power of 2 of rows that makes. That's where [large pages](large-pages.md) start, and those were
what the prototype's blocks lacked: a processor remembers where only so many pages are, and hops go to a new one each time. A search, and an exact
one, in µs:

| Rows to a block | 40,000 of 128 | | 12,000 of 768 | |
|---|--:|--:|--:|--:|
| 2,048 (1 MB, 6 MB) | | | 161 | 1,345 |
| 4,096 (2 MB, 12 MB) | | | 180 | 1,397 |
| 8,192 (4 MB, 24 MB) | 82 | 930 | 166 | 1,340 |
| 16,384 (8 MB) | 79 | 867 | | |
| 32,768 (16 MB) | 81 | 835 | | |
| All in one | 92 | 839 | 171 | 1,320 |

(Best of 2 and 3, in turns. With 60,000 of 128 it was 127 µs for 1,024 to a block, 86 for 8,192, and 86 in one.) So there's nothing to gain from
larger ones, and what a change may have to copy stays below 8 MB, or one row.

**16 rows ahead.** 4 ahead took 100 µs where 16 took 79, and 32 took 82. Of each, up to 512 bytes are asked for: past that the processor has
seen where it's going.

**The program,** with other things allocated between the vectors, as before. All gave the same scores:

| | Building | A search | An exact one | For a tag |
|---|--:|--:|--:|--:|
| 20,000 of 128, as it is | 3,206 ms | 94 µs | 659 µs | 1,418 µs |
| With the prototype's one array | 2,409 ms | 65 µs | 419 µs | 1,146 µs |
| With `Rows` | 2,660 ms | 70 µs | 454 µs | 1,034 µs |
| 8,000 of 768, as it is | 2,889 ms | 247 µs | 973 µs | 1,623 µs |
| With the prototype's one array | 2,739 ms | 155 µs | 989 µs | 1,636 µs |
| With `Rows` | 2,680 ms | 167 µs | 1,023 µs | 1,619 µs |
| 1,000 of 128, as it is | 39.5 ms | 23.7 µs | 14.9 µs | 33.0 µs |
| With `Rows` | 39.1 ms | 24.5 µs | 15.6 µs | 33.5 µs |

With 1,000, all of it in the cache, there's about 4% to lose. A change while a snapshot is held took 0.04 to 0.27 ms, and each after it 0.1 to 0.2 µs.

**In JavaScript a row is a block of its own.** An array is copied whole there to add to it, so 3,000 rows in blocks of 8,192 took over 10 seconds, and
take 0.05 so. It has no say in where things are, and nothing to gain.

**What it needed first.** Writing `Rows` as a program would found things that any program could meet, all fixed with it:

- `let rows: Rows<f32> = Rows::new(3)` left out that it's of `f32`s, as the value doesn't say. In JavaScript each step then wasn't rounded to one.
- A number written in the program wasn't made what another argument says a type parameter is: `both(3, n)`, `n` an `i64`, was an error. And an array of
  them that came by a parameter's name was left as it was, so JavaScript kept `0.1` where a native program had the `f32`.
- The native backend took a function that never comes back to give a number, and refused a loop that could start with one.
- A version of a function in a module that didn't check wasn't noticed, and stopped the compiler as it wrote JavaScript.

### The example

It finds the same vectors with the same scores as before, and the files it saves are the same to the byte. The index by itself, before and after,
best of 2 or 3 in turns:

| | Building | A search | One in 100 longer than | An exact one | For a tag |
|---|--:|--:|--:|--:|--:|
| 20,000 of 128, before | 3,276 ms | 96 µs | 189 µs | 641 µs | 1,332 µs |
| After | 2,496 ms | 66 µs | 124 µs | 394 µs | 1,047 µs |
| 8,000 of 768, before | 2,656 ms | 191 µs | 301 µs | 881 µs | 1,538 µs |
| After | 2,365 ms | 153 µs | 235 µs | 890 µs | 1,357 µs |
| 1,000 of 128, before | 39.4 ms | 23.6 µs | 46.4 µs | 14.8 µs | 33.1 µs |
| After | 40.8 ms | 24.5 µs | 44.1 µs | 15.6 µs | 33.4 µs |

Saving 20,000 takes 26 ms rather than 33, as rows are written as they are, and loading them as long as before. Building the graph again without
removed vectors (`packed`) holds a second copy of the others meanwhile, where it was a second reference to each.

**What it needed first,** fixed with it:

- **A statement that calls very many functions was refused.** The checker follows each call with the values it's given, up to 20,000 for a
  statement. What a call past those gives was unknown, so a loop around one was an error, as in a test that sends the server a request. They're
  still checked now for what their arguments are, once for all calls with the same types.
- **A loop that starts from `[[]]` and fills the array inside** didn't compile natively.

### Against Rust

Rust's version keeps one `Vec<f32>` and asks 16 ahead. That took its searches of 20,000 from 75 µs to 57, and exact ones from 546 to 425. So both
gained about as much, and a gap stayed: 65 µs and 55 with 20,000 vectors, and 129 and 101 with 100,000.

### The gap that was left

A profiler, on a program that only searches, with 100,000 vectors, showed where each search's time went, in µs:

| | Duckstruct | Rust |
|---|--:|--:|
| Clearing the array of which vectors were met | 9.7 | 6.7 |
| Finding a vector's links, and the next one that's the same | 11.2 | 6.7 |
| Reading the links | 8.8 | 10 |
| Asking ahead | 23.6 | 19.5 |
| `dot` | 20.3 | 21 |

With 20,000, where less is waiting for memory, the heaps showed too: some 10 µs, where Rust's took 5 or 6. Four things came of it:

- **Loops over booleans weren't done several at a time, in any program.** An array's booleans were read and written as LLVM's one-bit numbers. Those
  take a byte in memory, but LLVM leaves loops over them alone, and makes no `memset` of one either. They're bytes in the code now too. With 20,000,
  counting those that are true went from 18.6 µs to 0.39, turning each around from 3.9 to 0.36, and filling an array from 0.36 to 0.10.
- **The example waited for memory twice.** It read the next of the same vectors after comparing with the links, where Rust reads it just before
  finding them, so that both arrive together.
- **It handed the whole walk to a function and back for each vector met,** nine words, though most aren't good enough to change anything. Now they're
  marked as met when they're gathered, and only the good ones go on.
- **Its heap swapped two items on each level.** Rust's carries the one that moves, and writes it once at the end. `swap` was also a call, which worked
  out numbers for an error message each time: see [what came after](#swap).

That took it to 62 µs and Rust's 57 with 20,000, and 88 and 85 with 100,000.

### Tags

A search for a tag asks for the tags of each vector good enough to keep, a `Map` for each. That took half of such a search
with 100,000 vectors, some 390 µs, and 210 in Rust. Little of it was hashing: it waited for memory. In µs for a search, best in turns:

| | 20,000 | 100,000 |
|---|--:|--:|
| Before | 880 | 762 |
| Maps of few keys in two cache lines, asked for together ([map-layout.md](map-layout.md#few-buckets-first)) | 796 | 627 |
| The wanted tags' values looked up once, not for each vector | 739 | 527 |
| Rust | 702 | 448 |

The first is for any program with many small maps. The second was the example's own: Rust's already did. The index with
100,000 vectors holds 117 MB now, and 145 before.

### `swap`

The example no longer swaps, but other programs do. Three things kept `xs.swap(i, j)` slow, and none is only about it:

- **The numbers in a failure's message were made ahead of the check,** as floats, so each check that went well paid for them. They're made where it
  fails now.
- **LLVM couldn't tell that an array is as long after one of its elements is set,** as it may be a copy. So the second `set` checked its index again.
  What `set` gives now has the length of the array it was given.
- **It was too large to be put where it's called,** as LLVM counts what's there for a failure towards a function's size. A function that does at most 32
  things apart from those, and has no loop, is now marked as one to put there. Few are: none to five in each of the programs in `bench/`.

In ns, for 1,000 `i32`s, with C that checks both indexes too:

| | Before | After | C |
|---|--:|--:|--:|
| Turning an array around, each swap | 1.99 | 0.94 | 0.55 |
| Shuffling, each swap | 2.24 | 1.57 | 1.56 |
| Sorting by swapping neighbours, each step | 2.07 | 1.26 | 0.60 |

What's left is looking at whether something else holds the array, each time. The programs in `bench/` took as long as before.
