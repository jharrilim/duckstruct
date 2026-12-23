# Large pages for large blocks, natively

Status: designed, not built.

A program gets memory from Linux 4 KB at a time. Each piece is given, and cleared, when it's first touched, and the
processor has to look up where each one is. An x86-64 processor also has pages of 2 MB, and Linux gives those
to memory that a program asks them for (`madvise` with `MADV_HUGEPAGE`).

This is about native programs asking for them, for their large blocks. Nothing changes in what a program does.
It came from looking for what growing a map costs (see [map-layout.md](map-layout.md)).

## What there is to gain

Programs built by `ds` as it is, with a library loaded before them that asks as designed here, for every block of
4 MB or more. Best of 8, taking turns:

| | 4 KB | 2 MB | |
|---|--:|--:|--:|
| Make an array of 10,000,000 `i64`s | 23 ms | 17 ms | 0.74x |
| `push` 8,571,428 onto `[]` | 37 ms | 27 ms | 0.74x |
| Add to a string 3,000,000 times | 158 ms | 142 ms | 0.90x |
| Read 10,000,000 places in an array of as many | 282 ms | 266 ms | 0.94x |
| Add 1,000,000 `i64`s to a map | 117 ms | 91 ms | 0.78x |
| Add 1,000,000 strings to a map | 306 ms | 269 ms | 0.88x |
| Go through 1,000,000 pairs, 20 times | 425 ms | 352 ms | 0.83x |
| Count, in a map of 1,000,000 | 500 ms | 404 ms | 0.81x |

Of the benchmarks, only `sort`, `words` and `map_counts` have blocks that large. `words` was the same, `map_counts`
took 104 ms for 110, and `sort` was 40% **slower**: see below. The other 15 were within noise.

## Design

In the runtime's own IR (`runtime.rs`), where the pool leaves a block to `malloc` or `realloc`: if it's 4 MB or
more, the whole of it is marked, from the start of its first 4 KB page to the end of its last.

```
mem = malloc(total)
if total >= 4 MB: madvise(mem rounded down to 4 KB, up to the end rounded up, MADV_HUGEPAGE)
```

- **What it answers is ignored.** It only asks. Where large pages are turned off, or there's none to give, the
  block has small ones, as now.
- **In a function of its own,** kept out of line, so that other allocations have a comparison more at most. Only
  blocks over 1,024 bytes come this way at all.
- **Linux on x86-64 only,** by the target the program is built for. macOS has no such call. On ARM a page can be
  larger, and a large one as much as 512 MB, so that waits until it's measured on one.
- **Not under AddressSanitizer,** which leaves out the pool.

### The whole block, not the part that can have large pages

Only the 2 MB pieces in a block that start at a multiple of 2 MB can be large pages, so it seems enough to mark
those. It isn't: `push` took twice as long (31 ms → 64) and 90% more memory.

`realloc` makes a large block larger by having Linux move its pages somewhere with room (`mremap`), and copies
nothing. Marking part of a block makes it several mappings, not one, and those can't be moved together. So
`realloc` copies it all instead. Marking the whole block leaves it one.

`realloc`'s result is marked too, as a block that has grown past 4 MB was never marked by `malloc`.

### From 4 MB

- A block of 4 MB has at least one whole large page in it, wherever it starts.
- A page is all given at once, so up to 2 MB at a block's end can be memory it has room for and never touches.
- Trying 1, 2, 4, 8 and 16 MB, a map of 250,000 keys (12 MB) was as quick from 1, 2 and 4 MB, and slower from 8
  and 16. Below 4 MB there was at most 1 ms to gain in any program tried.

## Sorting

`sort` of numbers is a radix sort: each pass puts every element at one of 256 places, which move along. With large
pages for the arrays, that got slower, by 12 to 23% with only the arrays the program makes, and 40% with `sort.c`'s
own room too. A large page is one piece of physical memory, where small ones are scattered. The 256 places are
evenly spaced, so it's likely that they compete for the same parts of the L2 cache, though that wasn't measured.

The remedy is a known one: gather the elements for each place, and write them there 128 bytes at a time. It's
worth having without large pages. Best of 23, with only the arrays marked:

| | Now | Gathered | Gathered, large pages |
|---|--:|--:|--:|
| `sort` (the benchmark) | 63 ms | 64 ms | 67 ms |
| 1,000,000 `i64`s | 25 ms | 22 ms | 20 ms |
| 3,000,000 | 79 ms | 61 ms | 65 ms |
| 10,000,000 | 232 ms | 201 ms | 207 ms |

64 bytes at a time was slower than 128. With 10,000 and 100,000 there was no difference.

`sort.c`'s own room isn't marked. It calls `malloc` itself, and marking it gained nothing.

Where Linux is set to give large pages to every program (`always`, not `madvise`), sorting should have this
trouble already.

## What it costs

- **Memory:** up to 2 MB more for each block of 4 MB or more, for room that's never used. The most seen was 40
  arrays of 530,000 `i64`s made by `push`, each with 1.8 MB of its 4.2 unused to begin with: 164 MB → 186. The
  map of 1,000,000 keys took 69 MB for 67.
- **A longer wait at once.** Clearing 2 MB takes some 500 times as long as 4 KB, for a 500th of the times.
- **Looking for a free large page.** With memory much broken up, Linux may stop a program to gather one, as its
  `defrag` setting says. That's why some databases advise against them. Here it's only for blocks of 4 MB or more, which
  most servers rarely make. It wasn't tried on such a machine.
- **Programs that write to many places in turn,** as the radix sort does, may get slower. No other program tried
  did, but a user's might. So a program should be able to turn it off: `DUCKSTRUCT_LARGE_PAGES=0`, read the first
  time a block is that large.

## Fairness

`cargo build --release` doesn't ask for large pages, so some of what's gained is Linux's doing. Rust gained from them
too when it was made to ask: 8% on counting in a map of 1,000,000 keys, where Duckstruct gained 15%.
`bench/README.md` should say so where it says how the two are built.

## Considered, and not chosen

- **`GLIBC_TUNABLES=glibc.malloc.hugetlb=1`,** which has `malloc` do this. It has to be set before the program
  starts, and marks everything `malloc` has, small blocks too.
- **Only `malloc`'s blocks, not `realloc`'s.** `push` and adding to strings gain nothing then.
- **Keeping freed memory,** rather than giving it back. It also makes growing cheaper, but the program holds on to all
  it ever had.
- **Touching a block's pages all at once** (`MAP_POPULATE`). It would take memory for all the room a block has, most of
  which may never be used.

## Steps

1. **Gather in `sort.c`,** 128 bytes for each place. It stands alone, and has to come first.
2. **Ask for large pages** in `runtime.rs`, with the setting that turns it off.
3. **Measure:** the benchmarks, with the README's fairness note and table, and the programs above.

If any benchmark is slower after step 2 than before step 1, by more than noise, it isn't merged.

## Tests

- **Sorting:** `number_sort.ds` and `integer_sort.ds` have every kind of number. More sizes are needed, on both sides
  of a whole 128 bytes for a place, and all in one place.
- **Marking:** the IR has the call for Linux on x86-64, and hasn't for others. A program with an array and a map over
  4 MB, both grown past it, prints the same with it on and off.
- **That it's one mapping:** a test on Linux reads `/proc/self/smaps` for a grown block, as marking part of one would
  only show as time. It passes over this where large pages are off.
