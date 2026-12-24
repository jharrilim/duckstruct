# Room ahead of a loop

Status: built, in `mir/room.rs`.

```duckstruct
f totals(xs: [i32]): [i32] = for x in xs |[0]| |sums, i| sums.push(sums[i] + x)
```

Each `push` asks whether anything else holds the array and whether it has room, and writes its new length. But
a `for` knows how many rounds it has before it starts, so how long `sums` gets is known too. It's made that
long at once, as the array of a `for x in xs { ... }` is, and a round only writes its element.

## What it gives

On a cloud machine shared with others, best of 5 to 9 in turns. 20 million numbers in all, in arrays of each
length:

| | 8 | 40 | 1,000 | 100,000 |
|---|--:|--:|--:|--:|
| `sums.push(sums[i] + x)`, before | 80 ms | 37 ms | 19 ms | 17 ms |
| now | 23 ms | 11 ms | 8 ms | 8 ms |
| `a.push(x ^ 5)` from `[]`, before | 45 ms | 35 ms | 17 ms | 15 ms |
| now | 16 ms | 6 ms | 3 ms | 4 ms |
| `a.push(a[i] + i % 7)` over `0..n`, before | 95 ms | 55 ms | 41 ms | 41 ms |
| now | 27 ms | 26 ms | 22 ms | 21 ms |

`levenshtein` went from 169 to 176 ms to 157 to 162, where checked Rust, the way a Rust programmer writes it,
takes 158 to 161. Pushing strings is no quicker, as making them is most of the work.

## Which loops

Every round has to push one element to the array, whichever way it goes, and the array has to start as `[]` or
`[a, b]`. Until the loop's done the array is longer than what's in it, so nothing may see it whole: the loop
may read its length, which comes from the loop's count, and its elements. A `break` with the array, a `set`, or
giving it to a function leaves the loop as it was. An overflow or an index out of range is fine, as the program
stops there.

## Ranges of any length

`for i in 0..n` may have 60,000 million rounds and stop at an overflow in the third. Asking for room for all of
them would fail where the program didn't before. So:

- A loop over an array, or a range up to a length less something, has no more rounds than something in memory
  has elements. Its room is made at once.
- For any other range it's asked ahead whether it has more than 2^24 rounds. If so, the program goes to the loop
  as it was. That's a second copy of the loop, so it's only for those of up to 60 instructions with no other loop
  in them. In a larger one the `push` is a small part.

Where the system gives no memory, the program now stops with `out of memory` and status 1. It used to crash,
as `for i in 0i64..60000000000 { i }` always has.

## What was left out

Whether the row above is long enough could be asked once ahead of `levenshtein`'s loop too. With those checks
taken out of the LLVM code by hand, it took 155 to 163 ms, against 155 to 159 with them. They're always guessed
right, and what a round waits for is the cell to its left. It isn't worth a second copy of the loop.
