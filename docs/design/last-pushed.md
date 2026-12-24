# The element pushed last

Status: built, in `mir/last.rs`.

A running total, or a row of a table, reads what the round before pushed:

```duckstruct
f totals(xs: [i32]): [i32] = for x in xs |[0]| |sums, i| sums.push(sums[i] + x)
```

`sums[i]` was in a register a moment ago. The program wrote it to memory and read it back, and each round
had to wait for that. LLVM leaves it there: `push` may move the array, and nothing tells LLVM that the place
read is the one just written.

## What it costs

`levenshtein` with 10,000 letters, 100 million cells, on a cloud machine shared with others. Best of 9 or
more, in turns:

| | |
|---|--:|
| Before | 297 to 328 ms |
| Now | 188 to 208 ms |
| Rust, checked, the way a Rust programmer writes it | 153 to 157 ms |

20 million numbers in all, in arrays of each length:

| | 8 | 40 | 1,000 | 100,000 |
|---|--:|--:|--:|--:|
| `sums[i]`, before | 82 ms | 55 ms | 46 ms | 50 ms |
| now | 83 ms | 40 ms | 21 ms | 20 ms |
| `sums[sums.length() - 1]`, with a `%` | 93 ms | 95 ms | 98 ms | 104 ms |
| now | 91 ms | 66 ms | 71 ms | 76 ms |
| `sums.last()` | 83 ms | 55 ms | 48 ms | 47 ms |
| now | 83 ms | 42 ms | 27 ms | 25 ms |

For arrays of 8, making them is most of the time.

## What it does

For each element that's read, it asks two things.

**Is it the array's last?** The index and the array's length are each written as something plus a constant:
`sums.length() - 1` is the length and -1. Where the two are of the same thing, that's a subtraction. Where
they aren't, as with `sums[i]`, both are given to the first block of one loop. If the array starts so much
longer than the index, and each round adds as much to both, it's always that much longer. A round that
may push nothing, or that pushes twice, isn't one of those by the index, but still is by the length.

**What is it?** A `push` gives it, and so do `[a, b]` and a `set` of the last. If the array comes from
several places, each has to be known. Then a block that's given the array is given its last element too.

If both are so, the element is used as it is. It's there, so whether the index is within the array isn't
asked either.

A function that reads the last element of an array it's given, as `last()` does, gets a second version that's
given that element too. Calls where it's known go to that one.

## What's left alone

- Elements that are counted (strings, arrays, objects), as keeping one would be another reference to it.
- An array from elsewhere, until something's pushed to it: its last element isn't known.
- An element further back, as `row[j - 1]` is where `row[j]` is the last.
- Whole numbers of 8 or 16 bits as an index, and a conversion that may give another number (`-1` as a `u32`).

## Still between this and Rust

In `levenshtein`, each cell also asks whether the row has room and whether another holds it, and whether
`above` is long enough. In C, without those, the same loop took 155 ms where this one took 185. Adding the 1
to the cell on the left only after the others are compared took 107: each round waits for less.
