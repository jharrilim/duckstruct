# Large arrays start at a cache line, natively

Status: built, in `runtime.rs`.

A processor reads memory a cache line at a time, which is 64 bytes. The widest registers hold as much, so a loop over an array that starts at a line reads one line for each. Where an array starts part of the way
into one, each such read is of two.

An array's numbers come after a header of 24 bytes ([memory-management.md](memory-management.md#runtime-representation)), and 16 more before it that belong to the pool. `malloc` gives blocks at multiples of 16. So they were always 8 past
one, never at a line, and every read of 64 took two. Looking into [`matmul` in Duckstruct](simd.md#step-7-matmul-stays-in-c) showed what that cost.

## What it gave

In ns for each call, programs built by `ds` before and after, in turns, the best of 90. On a 2.30 GHz Xeon with AVX-512, whose L1 cache holds 48 KB and L2 2 MB:

| Of n numbers | n = 1,024 | 4,096 | 16,384 | 131,072 | 1,000,000 |
|---|--:|--:|--:|--:|--:|
| `dot` of `f32`s | 43 > 24 | 166 > 91 | 1,320 > 739 | 10,672 > 5,904 | the same |
| `dot4` of `u8`s and `i8`s | 14 > 10 | 50 > 34 | 182 > 127 | 2,645 > 1,553 | 33,158 > 26,849 |
| The largest of `i32`s | 24 > 20 | 92 > 68 | 661 > 367 | 5,327 > 2,910 | the same |
| The sum of `i32`s | 42 > 34 | 165 > 140 | 866 > 633 | 6,893 > 5,034 | the same |
| Two arrays of `f32`s added | 89 > 81 | 444 > 300 | 2,149 > 1,581 | 18,228 > 14,666 | the same |
| How often a byte is there | the same | the same | 563 > 552 | 5,233 > 4,831 | 40,088 > 38,229 |

Making an array of 5,000 of its indices went from 194 to 95.

These are plain loops but for `dot4`. Past the caches a loop waits for memory, and it makes no difference.

Of the benchmarks, `totals` takes 0.81 times as long, `weights` 0.87 and `layers` 0.97. The other eight tried are the same, to within 3%.

**What's slower:** two arrays that grow by `push` in turns, by 4% on average over 15 sizes, and 9% at the worst. One that grows alone is the same. It isn't the copying below, and I didn't find what it is.

## Design

- **For counted blocks that `malloc` gives,** which are those over 1,024 bytes: arrays, strings, `bytes` and `Buffer`s. The header goes where what's after it is at a multiple of 64.
- **The 8 bytes before a block say how far from `malloc`'s it starts,** as a number below 0. For a block of the pool they say its size, as before. (They were 0 for `malloc`'s.) So `free` takes no longer.
- **Not maps.** Their pairs come after 24 bytes of their own, and what's to be in one line is a pair ([map-layout.md](map-layout.md#layout)). So they stay 8 past a multiple of 16. Started at a line, a quarter of pairs of 16 bytes were in two, and `map_counts` took 1 to 3% longer.
- **What a coroutine keeps** has to be at a multiple of 16 and isn't counted, so it's where it was.
- **Growing.** `realloc` may put a block at another place in a line, and what's in it is then moved along: it's copied twice. Asking for whole lines, with the 8 bytes that Linux's C library has before each block, makes that rare: it cuts blocks one after another, so each is as
  far into a line as the last. In a program that grows two arrays at once, a third of the blocks that moved were copied twice without that, and none with it. The largest blocks are of whole pages, and never need it.
- **Memory.** Up to 103 bytes more for each block over 1,024 bytes.
- **Not under AddressSanitizer,** where each block is `malloc`'s own.

LLVM isn't told. It would choose the same instructions, as those for any place are as quick where the place is a good one.

**Blocks of the pool** are as they were, 8 bytes past a multiple of 16. A line's start for each would take up to 48 bytes more for blocks that may be 64 themselves, and an array that small is a few reads.

## Tests

`tests/aligned_arrays.rs` has C say where arrays are that are made, copied and grown. It does so with a `malloc` of its own as well, that gives each block another place in a line, moves one each time it grows, and writes over what's freed. Without moving what's in a grown block along, or
with another place for the header, it fails.
