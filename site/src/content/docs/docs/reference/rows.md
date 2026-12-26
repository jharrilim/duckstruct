---
title: rows
description: Many rows of floats of one length, such as embeddings, kept together in memory, and their dot products with another.
tableOfContents:
  maxHeadingLevel: 4
---

Many rows of floats, each of the same length, such as the embeddings a search goes through. They're
kept together in memory, and compared with another row several times as fast as arrays that aren't.

```duckstruct nocheck
use rows::{ Rows }
```

**Backends:** both. `rows` is a builtin module: `use rows::...` means this one, not a `rows.ds` of
your own. What it does is the same on both, and only a native program gains speed by it.

```duckstruct
use rows::{ Rows }

let none: Rows<f32> = Rows::new(3)
let rows = none.push([1.0, 0.0, 0.0]).push([0.0, 1.0, 0.0]).push([0.5, 0.5, 0.0])

print(rows.length())                            // 3
print(rows.dots([2, 0], [0.5, 0.25, 0.0]))      // [0.375, 0.5]
```

Say what the rows hold where you make them, as `Rows<f32>` does here. `Rows::new` can't tell.

## Index

### Types

| Name | Description |
| --- | --- |
| [`Rows`](#rows) | Rows of floats, all of one length. |

## Types

### `Rows`

```duckstruct nocheck
pub opaque struct Rows<T>        // T: a float
```

Rows of floats, all of one length. A row's place is how many were added before it, from 0.

Like every value it never changes: `push` returns the rows with one more. Where nothing else uses the
ones it's called on, it adds to them in place, so a loop can add many.

#### `Rows.dot`

```duckstruct nocheck
f dot(self, i: i32, with: [T]): T
```

Returns the dot product of the row at `i` with `with`. It's exactly what [`dot`](../arrays/#dot) of the
two arrays is.

**Stops the program** when there's no row at `i`, or `with` isn't as long as a row.

#### `Rows.dots`

```duckstruct nocheck
f dots(self, places: [i32], with: [T]): [T]
```

Returns the dot products of the rows at `places` with `with`, in the order of `places`. Each is what
[`dot`](#rowsdot) returns. A place can be there more than once.

Use it rather than `dot` in a loop where the rows aren't next to each other: see
[Rows that are far apart](#rows-that-are-far-apart).

**Stops the program** when there's no row at one of `places`, or `with` isn't as long as a row.

```duckstruct
use rows::{ Rows }

let none: Rows<f32> = Rows::new(2)
let rows = for i in 0..100 |none| |rows| rows.push([i as f32, 1.0f32])

let near = [90, 7, 42]
print(rows.dots(near, [2.0, 1.0]))              // [181, 15, 85]
```

#### `Rows.length`

```duckstruct nocheck
f length(self): i32
```

Returns how many rows there are.

#### `Rows::new`

```duckstruct nocheck
f new(width: i32): Rows<T>
```

Returns no rows yet, each to be of `width` numbers.

**Stops the program** when `width` is below 1.

#### `Rows.numbers`

```duckstruct nocheck
f numbers(self, start: i32, end: i32): [T]
```

Returns a copy of the numbers of the rows from `start` up to, not including, `end`, one row after
another. [`push_all`](#rowspush_all) takes them back, as when the rows are kept in a file.

**Stops the program** when they aren't all there, or `end` is below `start`.

```duckstruct
use rows::{ Rows }

let none: Rows<f32> = Rows::new(2)
let rows = none.push([1.0, 2.0]).push([3.0, 4.0]).push([5.0, 6.0])

let saved = rows.numbers(1, 3).to_le_bytes()
print(saved.length())                           // 16
print(none.push_all(saved.read_f32s_le(0, 4)).row(0))   // [3, 4]
```

#### `Rows.push`

```duckstruct nocheck
f push(self, row: [T]): Rows<T>
```

Returns the rows with `row` after them.

**Stops the program** when `row` isn't as long as the others.

#### `Rows.push_all`

```duckstruct nocheck
f push_all(self, numbers: [T]): Rows<T>
```

Returns the rows with those after them whose numbers are `numbers`, one row after another.

**Stops the program** when they don't make whole rows.

#### `Rows.row`

```duckstruct nocheck
f row(self, i: i32): [T]
```

Returns a copy of the row at `i`. To multiply it with another, [`dot`](#rowsdot) needs no copy.

**Stops the program** when there's no row at `i`.

#### `Rows.width`

```duckstruct nocheck
f width(self): i32
```

Returns how many numbers are in each row.

## Notes

### Rows that are far apart

A dot product takes a few nanoseconds, and waiting for a row to come from memory up to ten times that. A
processor sees where a loop over all rows is going, and fetches the next ones ahead. It can't see where
one that hops about will go, as a search along a graph does. `dots` knows, and asks for each row some
time before it gets there. With more rows than fit in the processor's cache, that's up to three times as fast.

### How they're kept

A native program keeps rows in blocks of 4 MB or more, one row after another. So adding one never copies
them all, also when something else still holds the rows as they were: it copies the last block at most.

## See also

- [`dot`](../arrays/#dot) of two arrays.
- [`tensor`](../tensor/), for matrices, and multiplying them.
- [The vector database example](https://github.com/jharrilim/duckstruct/tree/main/examples/vector-db).
