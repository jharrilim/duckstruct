# Changing the elements a loop goes through in place

Status: built.

```duckstruct
f with_end(rows: [[i32]]): [[i32]] = for row in rows { row.push(0) }
```

`push` changes an array in place if nothing else holds it. But `rows` holds each `row` until the loop is done
with all of them, so each was copied, even if nobody would ever look at `rows` again. The
[vector database](vector-db.md) took 11 s to build its graph with such a loop, and 4 with each layer changed by `update`,
which takes it out of the array for as long as it's being changed.

## Taking them out

If nothing else holds the array, and nothing reads its elements but the loop, each can be taken out as the loop comes to it: what was the
array's reference is the loop's, and a zero value is left in its place, which there's nothing to drop of. What's
left when the array is dropped is what the loop didn't come to, as after a `break`.

`taken.rs` does it once the `dup`s and `drop`s are written (`ownership.rs`):

- Ahead of the loop, `ArrayLone` asks if anything else holds the array. It's asked as the program runs, as a function
  can't know what its caller kept.
- The `dup` of an element that was just read becomes an `ArrayTake`: out of the array if it's alone, and
  otherwise a `dup`.

It's only done where:

- the element, or a part of it, is consumed: returned, put in something or changed. One that's only read costs no
  counting;
- the array is the function's own, not borrowed from its caller or a top-level value;
- it's read once a round, at the loop's counter, which only goes up;
- nothing else reads the array's elements from when the loop starts, in it or after, but for its length. Nor is the
  loop itself come to again with the same array, by one around it. (The first version missed that one, and gave empty arrays
  the second time round.)

An element that's passed to a function by pointer was pointed to in the array. One that's taken isn't there any more, so it's
copied to the stack for that (`by_pointer.rs`).

Not with variables described for a debugger, which would show an array with elements missing.

## Maps

A loop over a map goes through an array of its entries, which was a second hold on each value. `entries()` and
`values()` now take the map: if nothing else holds it, its keys and values move to the array, and the map's block
is freed. `keys()` only reads it, as `for k in m.keys() |m| |m| ...` goes on with the map.

## What it gains

1,000 arrays of 20,000 numbers, with one number of each changed, in ms:

| | Before | After |
|---|---|---|
| `for x in xs { x.set(1, 7) }` | 30 | 2 |
| A field of a struct, `Row { ...row, cells: row.cells.set(1, 7) }` | 29 | 2 |
| A field of an enum's variant, in a `match` | 20 | under 1 |
| In a loop in a loop | 28 | 1 |
| A map's values, by its entries | 31 | 2 |
| `xs` used again after | 29 | 29 |

Where elements are only moved (a filter of strings, one field of each struct), it's as quick as before. Of 440 test programs, 278 have
different machine code, with 0.4% more of it in all. In the benchmarks only the four with maps changed, and none of
their times did, so [their table](../../bench/README.md) is as it was.

The vector database's graph is built with the plain loop now, in the time it took with `update` (2.9 s, best of 7).

## Tests

- `tests/programs/taken_elements.ds`, on both backends, and `llvm_loops_take_only_what_nothing_else_reads`, under
  AddressSanitizer. In the first, leaving out any of the conditions but one
  makes it fail. (The one is that the element isn't read in a loop within the loop at the outer one's counter, which nothing makes now.)
- A table in `mir/tests.rs` of which loops take their elements.
- `map_test.c` gives up some of its maps for their entries or values.
- 320 random programs of loops in loops over arrays, structs and maps, compiled before and after, printed the same. 40 of
  them were checked for leaks.

## What's left

A top-level `let` is kept for the whole run, so a loop over one copies what it changes. And the loop's result is a new array,
though it could often go in the old one's place.
