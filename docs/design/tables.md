# Loops that set elements in place

Status: built, in `mir/in_place.rs`, as part of `check_ahead`.

A table for dynamic programming is an array whose elements are set over and over:

```duckstruct nocheck
f with_thing(best: [i32], weight: i32, worth: i32): [i32] =
  for k in 0..=room - weight |best| |best| {
    let r = room - k
    let with = best[r - weight] + worth
    if with > best[r] { best.set(r, with) } else { best }
  }
```

Each round asked five things: whether `room - k` fits, whether each of the two places is in the array, whether the sum
fits, and whether anything else holds the array. With any of those in the loop, LLVM does it one round at a time.

## What it costs

`knapsack`, best of 11, in turns, on a cloud machine with AVX-512, shared with others:

| | |
|---|--:|
| Before | 97.9 ms |
| Now | 11.7 ms |
| Rust 1.100 (LLVM 23) | 31.5 ms |

Rust's LLVM 23 does several rounds at a time and then stores only what changed, one by one. LLVM 22, which we have, doesn't do
that, but isn't needed: the program can say more than Rust's does.

Nanoseconds for a run of one loop, before and now, by how many elements there are:

| | 8 | 40 | 130 | 1,000 | 10,000 |
|---|--:|--:|--:|--:|--:|
| `with_thing`, above | 3, 3 | 40, 12 | 123, 34 | 925, 105 | 9,678, 857 |
| The same, of `i64`s | 3, 3 | 40, 29 | 124, 109 | 937, 151 | 9,825, 1,609 |
| Fewest coins: `a.set(i, a[i - coin] + 1)` if that's fewer | 3, 3 | 35, 28 | 108, 78 | 787, 559 | 7,828, 5,986 |
| `a.set(i, a[i] - ys[i])` | 5, 3 | 29, 6 | 76, 12 | 530, 51 | 5,207, 798 |
| `a.set(i, a[i] ^ ys[i])` | 4, 2 | 7, 4 | 11, 9 | 69, 29 | 907, 732 |
| `ys[i]` where that's bigger, of `i32`s | 4, 2 | 29, 5 | 79, 9 | 536, 30 | 5,296, 739 |
| `ys[i] + by` where that's less, of `f64`s | 5, 2 | 33, 7 | 96, 10 | 679, 56 | 6,698, 947 |
| `a.set(i, a[i] / 2 + ys[i] / 2)`, of `u8`s | 6, 4 | 7, 6 | 5, 9 | 35, 37 | 291, 188 |

Only the last was slower anywhere: at 130, which is just enough for the loop for wider processors (see
[wide-loops.md](wide-loops.md)). LLVM could already do several rounds of that one at a time.

The shortest ways between all of `n` places (Floyd and Warshall's), whose inner loop goes along one row and reads another:
87 ms to 17 for 300 places, 66 to 47 for 45, and the same for 10.

What it costs to compile: a program with one such loop has an object file of 17 KB where it was 15, and takes 0.04 s longer
(`knapsack`, 0.62 to 0.66 s). `tables.ds`, which is nearly all such loops, goes from 132 KB to 164, and from 1.54 s to 1.86. One
with none of them is the size it was.

## What it does

`check_ahead` already makes a loop twice, without its checks and as it was, and asks ahead which to go to (see
[cheaper-checks.md](cheaper-checks.md)). It left alone any loop with a `set`. Now it takes one whose `set` goes along an array
of numbers one element at a time, up or down. In the copy without checks:

**It writes where the array is.** Whether anything else holds the array is asked once, ahead. If something does, the loop
as it was makes its copy, only if and when it first sets something. The question is in a block that's *given* the array. If
it's read again later, it's been counted once more by then, so the answer is no.

**An element is written in every round.** Where the loop leaves the array as it was, that's what was there. So the `if`
chooses a value and there's no branch, which every processor can do several times at once. What was there has mostly been read
already, for the comparison. If not, it's read first.

**A sum that doesn't fit is noted, and asked about at the end.** Whether a sum of elements fits depends on the array, so it
can't be asked ahead. `check_after` asks after each block of rounds, and goes over them again if it may not have fitted. That
can't be done here, as those rounds have changed the array. But if there's just one place in the loop where it can stop, going
over it again would say nothing new: something didn't fit, and it was there. Nobody sees the array after that. So each round
only notes the highest bit of `(x ^ a) & (x ^ b)`, which is set if `x = a + b` overflowed.

With two places in the loop, which round was first would matter, so such a loop is left as it was. So is one with a product.

**It says which way what's read is from what's written.** LLVM does several rounds at a time only if none of them needs
what one before it wrote. `best[r - weight]`, going down, is never one of those if `weight` isn't below 0. That's asked ahead
too, and the place is then worked out through a `u32`, which can't be. Without it, LLVM asks whether they're far enough apart:
with AVX-512 that's 64 elements, and no weight here is over 23.

Where it can't be said (`fewest[i - coin]`, going up, which does need what was written `coin` rounds before), LLVM's question is
the one that's asked. One that needs what the last round wrote, as `a[i - 1]` going up, is left as it was.

### What LLVM needed besides

- **One name for the array.** Given to a block by another, it was counted up and down in every round. Loops of 40 were
  then 15% slower than before.
- **A number it knows nothing about.** Where LLVM works out for itself that a sum always fits, it no longer reads what's
  noted, but still works it out, and doesn't do such a loop several rounds at a time. A loop of `u8`s was 11 times slower for it.
  So what's asked at the end goes through an `opaque`: an empty instruction, written by hand.

## What's left alone

- Elements that aren't numbers.
- Places that go up by more than one, as in a sieve, or that come from an array.
- A round that sets two elements, or that reads the array after it sets one.
- A loop that can be left early.
- A sum in a function that the loop calls, as the backtrace would no longer name it.

## Tests

- A table in `mir/tests.rs` of what's taken, how many sums each notes, and what isn't. It also checks that the array isn't
  counted in the loop.
- `tests/programs/tables*.ds`: lengths from 1 to 1,030, arrays that something else holds and ones that nothing does, sums that
  don't fit in one round of many, and two places where one may not. The first four also run as on processors without AVX-512, and
  without AVX2, in `loops_do_the_same_on_any_processor`.
- 299 random programs of 12 such loops each, run 50,232 times, compiled by the `ds` before and after: the same output,
  errors and exit status. 30,454 of those runs stopped, for a sum that didn't fit or a place that isn't in the array.

## Not yet

- **Two places that can stop.** Each could note the first round it didn't fit in.
- **Products.** Of `i32`s, in 64 bits.
- **LLVM 23**, for loops that only write now and then: it wouldn't write what's already there.
