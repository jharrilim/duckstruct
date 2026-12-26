# A layout for large maps, natively

Status: built, in `map.c` and `map_paths.rs`.

[map.md](map.md) is what maps are, and [map-speed.md](map-speed.md) made them quicker by doing less. This is
about where a map's keys and values are in memory. Nothing a program can see changes, the order of keys
included, and JavaScript isn't touched.

## What it gave

Programs built by `ds` before and after, taking turns. Nanoseconds to count one number, as below:

| | 1,000 | 100,000 | 400,000 | 1,000,000 |
|---|--:|--:|--:|--:|
| Before | 15 | 37 | 61 | 136 |
| After | 13 | 25 | 35 | 74 |
| Rust | 14 | 21 | 31 | 62 |

| Best of 7 | Before | After | Rust |
|---|--:|--:|--:|
| `map_counts` | 192 ms | 106 ms | 109 ms |
| `map_text` | 175 ms | 167 ms | 217 ms |
| `map_update` | 160 ms | 138 ms | 154 ms |
| `words` | 111 ms | 110 ms | 201 ms |

That's more than the prototype said to expect. Whatever else the generated code did that C didn't is gone too. It
wasn't found out what it was.

What only builds maps, or goes through very large ones, is slower, as expected. Best of 32:

| | Before | After | |
|---|--:|--:|--:|
| Add 100,000 `i64`s | 7.1 ms | 6.8 ms | 0.96x |
| Add 120,000 `i64`s | 8.7 ms | 11.3 ms | 1.29x |
| Add 1,000,000 `i64`s | 97 ms | 122 ms | 1.26x |
| Add 120,000 strings | 15.5 ms | 21.4 ms | 1.38x |
| Add 1,000,000 strings | 203 ms | 272 ms | 1.34x |
| 2,000,000 maps of one key | 69 ms | 83 ms | 1.21x |
| 300,000 maps of 8 keys | 51 ms | 59 ms | 1.17x |
| Go through 100,000 pairs, 20 times | 27 ms | 26 ms | 0.99x |
| Go through 1,000,000 pairs, 20 times | 293 ms | 440 ms | 1.50x |
| A queue: add one, remove the oldest | 138 ms | 152 ms | 1.10x |
| `update` lists in 1,000 groups | 82 ms | 84 ms | 1.03x |

From here on is the design, from before it was built.

## Where the time goes

`map_counts` takes 1.7 times as long as Rust. It isn't so for small maps. Nanoseconds to count one number, by
how many different ones there are:

| | 1,000 | 100,000 | 400,000 | 1,000,000 |
|---|--:|--:|--:|--:|
| Duckstruct | 14 | 42 | 68 | 127 |
| Rust | 14 | 19 | 29 | 60 |

Both run about as many instructions. What differs is how often they wait for memory. For 100,000 keys, with
a simulated L2 cache of 2 MB, as this processor has:

| For each number | Duckstruct | Rust |
|---|--:|--:|
| Instructions | 169 | 162 |
| Not in L2 | 1.14 | 0.03 |

- **Now,** a hash gives a slot, the slot says which entry, and the entry has the key and value. Slots and
  entries are both too large for the cache, and the entry can't be read until the slot has been.
- **Rust** has a byte for each bucket, a *tag*, with 7 bits of the hash of the key there. It compares 16 tags at
  a time (`pcmpeqb`), and the pair is in the bucket whose tag it is. The tags are small enough to stay in the
  cache, so it waits for one thing.

Rust's `HashMap` has no order, though, and maps here do.

## Layout

Rust's, and a list of the buckets in the order their keys were added. Looking a key up never reads the list.

```
header    { count, added, capacity }          as now: `added` counts removed keys too
Table     { live, buckets, emptied }
pairs     buckets x { key, value }
tags      a byte for each bucket, then the first 16 again
order     capacity x { u32 bucket, u32 hash }
```

- **Buckets** are a power of two, 16 at least, and 7 of 8 can be used: `capacity`.
- **A tag** is the hash's top 7 bits, or `0xff` for a bucket never used, or `0x80` for a removed key's. The bucket
  to start from is the hash's low bits. The first 16 tags are there again at the end, so that 16 can be
  read from any bucket.
- **Finding a key:** compare the 16 tags from its first bucket with its own. Compare keys where one is the
  same. If any of the 16 was never used, it isn't there. If not, go on to the next 16.
- **A place** (`find`'s answer, which `value_at`, `set_at` and `emptied_at` are given) is a bucket.
- **Pairs come first** so that a pair is found from its place alone. The `Table` is 24 bytes, which with the
  header puts 16-byte pairs where none is across two cache lines in a large block.

### Removing a key

Its tag becomes `0x80`, and it's still in the order. **A removed key's bucket isn't used again until the map is
rebuilt.** So each bucket is in the order once, and whatever goes through the order passes over those
whose tag is `0x80`. Nothing has to say where in the order a bucket is.

Using it again is what Rust does, and would be wrong here: the order would have that bucket twice. A prototype
changed to do that failed its tests at once.

### Running out of room

When `added` is `capacity`, the map is rebuilt, as now: twice as large, or the same if removed keys make
enough room.

The order has 32 bits of each key's hash, which is enough to choose a bucket, as there are never more than
2^31. The other 7 bits are the tag it had. So no key is hashed again, or even read other than to move it,
which for text would be another place to wait for. This was worth it: without it, adding 1,000 `i64`s took 41 ns
each rather than 29, and strings 53 rather than 35.

### Copying a shared map

The block is copied whole, and what it holds counted. Everything stays where it was, so a place found in the
map holds in the copy. That ends the trap in map-speed.md's step 2, where `set_at` had to look again.

### A value that's been let go of

`update` lets go of the old value before it calls `change`, so that a string or array can be changed in place.
The entry's word says so now, and there won't be one. The `Table`'s `emptied` does: a bucket, or -1.

One is enough. Only `update` does this, and only to a map nothing else holds, which it then gives to `set`.
Until that has run, nothing else can have the map to empty another.

## What a prototype gave

All of `map.c`, written again for this layout, with the same functions. Both were compiled in one program with
the kinds known, and did the same things in turn. Best of 28 to 50 runs, in nanoseconds for each key:

| Keys | 8 | 1,000 | 100,000 | 120,000 | 1,000,000 |
|---|--:|--:|--:|--:|--:|
| Count, `i64` | 13 → 14 | 16 → 14 | 43 → 29 | 46 → 32 | 141 → 100 |
| Count, strings | 23 → 24 | 29 → 26 | 86 → 78 | 94 → 85 | 298 → 257 |
| Look for one that isn't there | 9 → 10 | 13 → 11 | 19 → 17 | 21 → 13 | 54 → 23 |
| Copy a shared map | 8 → 4 | 4 → 1 | 8 → 3 | 9 → 5 | 30 → 15 |
| Remove the oldest and add one | 34 → 35 | 39 → 43 | 60 → 62 | 64 → 65 | 140 → 134 |
| **Add, `i64`** | 16 → 19 | 22 → 29 | 50 → 47 | 49 → 70 | 76 → 105 |
| **Add, strings** | 21 → 24 | 27 → 35 | 53 → 62 | 54 → 84 | 95 → 148 |
| **List the pairs in order** | 2 → 2 | 1 → 1 | 2 → 3 | 2 → 4 | 6 → 13 |
| Bytes, `i64` to `i64` | 45 → 57 | 41 → 49 | 52 → 32 | 44 → 52 | 42 → 50 |

(Counting here also reads which key is next from an array, so the largest take longer than `map_counts` does. The
table has just doubled at 120,000 keys. At 114,000, the fullest it gets, looking for a key that isn't there
is slower: 21 → 27.)

It did 960,000 random things to six versions of a map, of `i64`s, of string keys and of string values, half of
them without SSE2, and matched lists of pairs throughout, under AddressSanitizer.

### What gets slower

- **Adding keys to a large map,** by up to half. Now a key is written at the end, and growing copies them in a
  row. Here each goes somewhere of its own. A key looked up a few times after it's added makes up for it.
- **Going through a large map,** which all loops, `keys`, `values` and `entries` do by `ds_map_list`. It asks for
  pairs 12 ahead (`__builtin_prefetch`), as the order says what's next. It's 7 ns more for each of a million.

Rust, for the same:

| Keys | 8 | 1,000 | 100,000 | 120,000 | 1,000,000 |
|---|--:|--:|--:|--:|--:|
| Add, `i64` | 36 | 38 | 37 | 50 | 74 |
| Add, strings | 52 | 61 | 69 | 103 | 222 |
| List the pairs | 2 | 1 | 2 | 2 | 2 |

So adding stays quicker than Rust's for strings and for small maps, and is about 1.3 to 1.4 times it for large
maps of numbers. (Its strings are `Rc<str>`, as ours are counted.)

### What to expect of `map_counts`

The layout takes about 14 ns off the prototype's 43, for 100,000 keys. The same off the program's 42 is 28, or
about 1.5 times Rust. A smaller model, of only the counting, matched Rust at 19.

The rest is something the generated code does and C with today's layout doesn't: 42 ns to 27. It isn't known
what. Counting the map's references up and down in each round is one difference, but adding that to the C made
none that could be told from noise. Step 3 is to find out.

## Comparing 16 at a time

- **x86-64:** SSE2, which all have. The generated code compares a `<16 x i8>`, which LLVM makes `pcmpeqb` and
  `pmovmskb` of.
- **Others,** in `map.c`: two 64-bit words, by arithmetic. It's right everywhere, and takes 3 to 4 ns longer to
  find a key on this machine. ARM's own instructions can come later, if it's measured on one.

Always 16, whichever way, as keys are put where that search will find them, and both `map.c` and the generated
code search the same maps.

## Considered, and not chosen

- **Smaller entries or fewer slots, as now.** At best 26 ns for 30 in a C model of 100,000 keys, and small maps got
  slower. There are still two places to wait for.
- **The hash of each key kept in its bucket,** as an entry has it. It's 8 bytes among the pairs that finding a
  key doesn't need, as tags already rule out all but 1 in 128.
- **The order kept as links in the buckets.** Going through it couldn't ask ahead, and each key would be larger.
- **Two layouts, today's for small maps.** Small maps are within 1 to 3 ns either way, which isn't worth a second
  copy of everything.
- **Skipping further each time,** as Rust does, rather than to the next 16. No difference, even when fullest.
- **Large pages.** Not part of this, as it's about any large block. It's worth more than was thought here: see
  "Growing in bucket order" below.

## Growing in bucket order

Tried after this was built, to make adding keys cheaper, and not built.

A map is rebuilt in the order its keys were added, which reads and writes all over memory. When a table
doubles, bucket `b`'s key goes to about `b` or `b + buckets`. So going from the first bucket to the last would
read one row and write two, as Rust's does. It seemed that this would be most of what adding costs.

It needs each key's hash by bucket, not by order, and then the order put right. Two ways were made, and both
passed `map_test.c`: a hash kept for each bucket, and hashes gathered from the order each time. Nanoseconds,
with `map.c` in one program as for the prototype above, best of 20 or more:

| | Now | A hash each | Gathered |
|---|--:|--:|--:|
| Add 1,000 `i64`s, each | 32 | 34 | 37 |
| Add 120,000 | 70 | 66 | 66 |
| Add 1,000,000 | 114 | 98 | 105 |
| Queue of 500, for each added and removed | 48 | 58 | 56 |
| Queue of 500,000 | 160 | 194 | 194 |

In another run, only adding, 120,000 took 55 now and 56 with a hash each. So it gains 14% at most, for the
largest maps, and queues lose 14 to 21%. Looking for an empty bucket a byte at a time, as nearby tags have only
just been written, took back what small maps lost and no more.

**Growing does cost:** with room for all its keys from the start, adding 120,000 took 23 ns each rather than 70. But
the order keys are moved in isn't why. Much of it is new memory, which the system gives and clears 4 KB at a time
as it's first touched. When the program kept what it freed, adding 1,000,000 took 82 ns rather than 111.

**Large pages** (2 MB) make that 512 times fewer, and finding where an address is quicker too. These are whole
programs built by `ds`, run with `GLIBC_TUNABLES=glibc.malloc.hugetlb=1`, best of 21:

| | 4 KB | 2 MB | |
|---|--:|--:|--:|
| Add 120,000 `i64`s | 12.0 ms | 10.6 ms | 0.88x |
| Add 1,000,000 `i64`s | 120 ms | 87 ms | 0.72x |
| Add 1,000,000 strings | 264 ms | 227 ms | 0.86x |
| Go through 1,000,000 pairs, 20 times | 416 ms | 349 ms | 0.84x |
| Count, 100,000 keys | 134 ms | 123 ms | 0.92x |
| Count, 1,000,000 keys | 434 ms | 368 ms | 0.85x |
| Count, 1,000,000 keys, Rust | 376 ms | 347 ms | 0.92x |
| Count, 1,000 keys | 83 ms | 83 ms | 0.99x |

The maps of 1,000,000 took 3 MB more, of 67. A program would ask for them itself, for its large blocks:
[large-pages.md](large-pages.md).

## Few buckets first

Built later, for the [vector database](vector-db.md)'s searches by tag, which look one key up in each of
thousands of maps, most of one key. Those waited for memory three times: for the table, for its tags, and for
the key's text.

- **A map's first table has 4 buckets,** and room for 3 keys. With 16, one of strings took 456 bytes, and the
  tags were 256 after the table. Now it takes 156.
- **The next has 16,** not 8. Doubling from 4 made maps of 8 keys take twice as long to build, for one more move.
- **Looking a key up asks for the table's next cache line at once.** A small map's tags are mostly there, so they
  come with the table, not after it.
- The tags after the last bucket's repeat until there are 16 more, so 16 can still be read from any.

Nanoseconds for each map, or for each key looked up in one of 20,000 maps, too many for the cache:

| Keys | 1 | 3 | 4 | 8 | 14 | 30 |
|---|--:|--:|--:|--:|--:|--:|
| Building, with strings, before | 33 | 71 | 94 | 160 | 256 | 898 |
| After | 30 | 76 | 133 | 191 | 295 | 952 |
| Building, with `i32`s, before | 25 | 51 | 66 | 130 | 232 | 782 |
| After | 24 | 52 | 104 | 163 | 270 | 859 |
| Looking up, before | 69 | 61 | 63 | 65 | 72 | 141 |
| After | 45 | 44 | 64 | 62 | 66 | 143 |

So a map of 4 keys or more costs some 40 ns more to build: the one move, however large it gets. Looking up in a
map that's already in the cache takes 17 ns, as before.

Whether a bucket is one of the first 16, whose tags are written twice, isn't branched on any more: it can't be
guessed, and cost maps of 30 keys 50 ns or more.

## Steps

1. **The layout,** in `map.c` and `map_paths.rs` at once, as each reads what the other makes. `set_at` no longer
   looks again in a copy. The debuggers' printers read a map's layout too (`debug/variables.rs` and
   `debug/printers/core.py`), which the design had missed.
2. **Measure** the benchmarks, `words` above all, as it adds the most keys for each it looks up.
3. **What the generated code does that C doesn't.** Nothing was left to look for.

All are done.

## Tests

- `map_versions.ds`, `map_lookups.ds` and `map_integer_keys.ds` as they are: random changes to versions held at
  once, `update` with counted values, and places used after keys are removed. In both profiles, as only one uses
  the generated code.
- **The prototype's random test,** `map_test.c`: `map.c` against lists of pairs, for `i64`s, string keys and string
  values, under AddressSanitizer, once with SSE2 and once with the words that other processors use. It fails
  if removed buckets are used again, if the 16 tags at the end are left out, if a value is let go of twice, or
  if the wrong hash is kept. The same sort of mistakes in the generated code fail `map_versions.ds` and
  `map_integer_keys.ds`, or leak in the backend's tests.
- **The debuggers** show a map that a key was removed from.
- The memory snapshot at `live=0`.
