# Large pages for large blocks, natively

Status: built, in `runtime.rs` and `sort.c`.

A program gets memory from Linux 4 KB at a time. Each piece is given, and cleared, when it's first touched, and the
processor has to look up where each one is. An x86-64 processor also has pages of 2 MB, and Linux gives those
to memory that a program asks them for (`madvise` with `MADV_HUGEPAGE`).

This is about native programs asking for them, for their large blocks. Nothing changes in what a program does.
It came from looking for what growing a map costs (see [map-layout.md](map-layout.md)).

## What it gave

Programs built by `ds` before and after, taking turns, best of 12:

| | Before | After | |
|---|--:|--:|--:|
| Sort 1,000,000 `i64`s | 31 ms | 21 ms | 0.69x |
| Sort 3,000,000 | 84 ms | 54 ms | 0.64x |
| Sort 10,000,000 | 233 ms | 184 ms | 0.79x |
| Add 1,000,000 `i64`s to a map | 114 ms | 91 ms | 0.80x |
| Add 1,000,000 strings to a map | 259 ms | 238 ms | 0.92x |
| Go through 1,000,000 pairs, 20 times | 450 ms | 342 ms | 0.76x |
| Count, in a map of 1,000,000 | 442 ms | 359 ms | 0.81x |
| `push` 8,600,000 onto `[]` | 30 ms | 25 ms | 0.85x |
| Read 10,000,000 places in an array of as many | 250 ms | 234 ms | 0.94x |
| Make an array of 10,000,000 `i64`s | 20 ms | 20 ms | 1.00x |
| Add to a string 3,000,000 times | 142 ms | 141 ms | 0.99x |

Of the benchmarks, `sort` takes 12 to 27% less, from run to run, and the others are the same. It was 12% *slower* with
the sort as it was first designed, which is why that's changed below. Every program's object file is 1 KB larger.

From here on is the design, from before it was built, but for what's said to have changed.

## What there was to gain

Programs built by `ds` as it was, with a library loaded before them that asks as designed here, for every block of
4 MB or more. Best of 8, taking turns:

| | 4 KB | 2 MB | |
|---|--:|--:|--:|
| Make an array of 10,000,000 `i64`s | 23 ms | 17 ms | 0.74x |
| `push` 8,600,000 onto `[]` | 37 ms | 27 ms | 0.74x |
| Add to a string 3,000,000 times | 158 ms | 142 ms | 0.90x |
| Read 10,000,000 places in an array of as many | 282 ms | 266 ms | 0.94x |
| Add 1,000,000 `i64`s to a map | 117 ms | 91 ms | 0.78x |
| Add 1,000,000 strings to a map | 306 ms | 269 ms | 0.88x |
| Go through 1,000,000 pairs, 20 times | 425 ms | 352 ms | 0.83x |
| Count, in a map of 1,000,000 | 500 ms | 404 ms | 0.81x |

Of the benchmarks, only `sort` and `words` have blocks that large (the map of `map_counts` is 3 MB). `words` was the
same, and `sort` was 40% **slower**: see below. The other 16 were within noise.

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

The remedy is a known one: gather the elements for each place, and write them there 128 bytes at a time.

**That wasn't enough.** Built so, the `sort` benchmark took 71 ms, for 64 before any of this. Two things more were
needed:

- **Only whole pieces are written.** What's gathered first for a place is only as much as takes it to a multiple of
  128 bytes, so that each write after that is of two whole cache lines.
- **They're streamed** (`movntdq`, which all x86-64 processors have): written to memory without reading what was there,
  and without filling the cache with what isn't read again in the same pass. Elsewhere they're copied.

Best of 19, with only the arrays marked:

| | Before, 4 KB | Before, 2 MB | As designed, 2 MB | As built, 4 KB | As built, 2 MB |
|---|--:|--:|--:|--:|--:|
| `sort` (the benchmark) | 59 ms | 70 ms | 64 ms | 50 ms | 48 ms |
| 1,000,000 `i64`s | 24 ms | 28 ms | 20 ms | 20 ms | 18 ms |
| 3,000,000 | 80 ms | 89 ms | 60 ms | 55 ms | 50 ms |
| 10,000,000 | 224 ms | 279 ms | 210 ms | 172 ms | 163 ms |

It's for 2 MB of elements or more. For fewer, which stay in the cache, it takes longer than putting them straight in place:
12 ns for 9, for each `i64` of 512 KB.

`sort.c`'s own room isn't marked. It calls `malloc` itself, and marking it gained nothing.

Where Linux is set to give large pages to every program (`always`, not `madvise`), sorting should have this
trouble already.

## What it costs

- **Memory:** up to 2 MB more for each block of 4 MB or more, for room that's never used. The most seen was 40
  arrays of 530,000 `i64`s made by `push`, each using 4.2 MB of a block with room for twice that: 164 MB → 186. The
  map of 1,000,000 keys took 69 MB for 67.
- **A longer wait at once.** Clearing 2 MB takes some 500 times as long as 4 KB, for a 500th of the times.
- **Looking for a free large page.** With memory much broken up, Linux may stop a program to gather one, as its
  `defrag` setting says. That's why some databases advise against them. Here it's only for blocks of 4 MB or more, which
  most servers rarely make. It wasn't tried on such a machine.
- **Programs that write to many places in turn,** as the radix sort does, may get slower. No other program tried
  did, but a user's might. So `DUCKSTRUCT_LARGE_PAGES=0`, as a program is run, turns it off.

## Fairness

`cargo build --release` doesn't ask for large pages, so some of what's gained is Linux's doing. Rust gained from them
too when it was made to ask: 8% on counting in a map of 1,000,000 keys, where Duckstruct gained 15%.
`bench/README.md` says so where it says how the two are built.

## Considered, and not chosen

- **`GLIBC_TUNABLES=glibc.malloc.hugetlb=1`,** which has `malloc` do this. It has to be set before the program
  starts, and marks everything `malloc` has, small blocks too.
- **Only `malloc`'s blocks, not `realloc`'s.** `push` and adding to strings gain nothing then.
- **Keeping freed memory,** rather than giving it back. It also makes growing cheaper, but the program holds on to all
  it ever had.
- **Touching a block's pages all at once** (`MAP_POPULATE`). It would take memory for all the room a block has, most of
  which may never be used.

## Steps

1. **Gather in `sort.c`,** 128 bytes for each place.
2. **Ask for large pages** in `runtime.rs`, with the setting that turns it off.
3. **Measure:** the benchmarks, with the README's fairness note and table, and the programs above.

If any benchmark was slower after step 2 than before step 1, by more than noise, it wasn't to be merged. That's what
found that `sort` was.

## Tests

- **Sorting:** `sort_test.c` has `sort.c` against the C library's `qsort`, for integers of every width, few and many, all
  different and nearly all the same, sorted into arrays that start at each place in a whole piece. It's also built to
  gather for any number of elements, with streaming and with copies.
- **Asking:** `tests/large_pages.rs` has a program make arrays, a string and a map over 4 MB, and reads what Linux says
  of its memory (`/proc/<pid>/smaps`) while it waits. All of every large block has to be marked, and none with the
  setting at 0. It fails if only part of a block is marked, or if `realloc`'s aren't.
