# Loops for wider processors

Status: all of it is built, in `mir/wide.rs` and `cpu.c`.

```
let total = for p in prices |0| |sum| sum + p
```

A native program is built for any x86-64 processor, as programs are copied to other machines. So its loops
do 128 bits at a time, or four `i32`s, which is what all of them can (SSE2). Most made since 2013 can do
256 (AVX2), but an instruction that a processor lacks kills the program.

This is about having both: a second copy of the loops that gain from it, and choosing while the program
runs. Nothing changes in what a program does, or in how it's written or built.

## What there is to gain

Every benchmark, built whole for each kind of processor by a `ds` changed to do that, best of 7. Only these
three changed. The other 15 were within noise.

| | Now | AVX2 | AVX-512 | Rust | Rust, built for AVX2 |
|---|--:|--:|--:|--:|--:|
| `tally` | 23 ms | 16 ms | 15 ms | 24 ms | 16 ms |
| `totals` | 43 ms | 32 ms | 25 ms | 39 ms | 27 ms |
| `prices` | 51 ms | 37 ms | 30 ms | 46 ms | 31 ms |

`cargo build --release` is for any processor too, so that's the Rust to compare with. Its other column is
for a program that only runs where it has AVX2.

Nanoseconds for a run of one loop:

| | Rounds | Now | AVX2 |
|---|--:|--:|--:|
| `i32`, `sum + x` | 128 | 15 | 11 |
| | 1,024 | 80 | 50 |
| | 5,000 | 415 | 232 |
| `i32`, `sum + x` if it's over a limit | 1,024 | 128 | 73 |
| `i32`, an array of `x * 3 + by` | 1,024 | 195 | 101 |
| `i64`, `sum + x` | 1,024 | 173 | 98 |
| `i64`, `sum + x` if it's over a limit | 128 | 83 | 22 |
| | 1,024 | 636 | 138 |
| `i64`, counting those over a limit | 1,024 | 470 | 78 |

**The last three are the most to gain**, at 4 to 6 times. SSE2 can't compare two `i64`s at a time, so LLVM
hardly gains from doing two. That's a common loop in any program that keeps its integers in 64 bits.

Once an array is bigger than the caches, both wait for memory: a sum of 200,000 `i32`s gained about 10%.

## What it costs

By a sum written by hand in C, with a copy for AVX2 in a function of its own:

| | |
|---|---|
| Choosing, where the processor has no AVX2 | 1 to 2 ns for each time a loop starts |
| Asking what the processor has, once | 15 µs in a virtual machine, where each question of it is answered by the host |
| Too few rounds: 48 `i32`s | 15 ns rather than 5, as those left over are done one by one |

So a loop of few rounds isn't to be sent there, and a program without such a loop isn't to ask at all.

## How

### Which loops

One that LLVM can do several rounds of at a time: counted, innermost and light, with no way to stop. That's

- the copies without checks that `check_ahead` and `check_after` make (see
  [cheaper-checks.md](cheaper-checks.md)), which is what the table above is of, and
- those that had no checks to begin with, such as the biggest of some numbers, or an array of floats.

It's the loop alone and not the function it's in. A function with one is often `main`, or has a lot inlined
in it: in a sample of 110 programs, those that would change hold 39% of all code, and most of it wouldn't
gain. In about 370 programs there are 574 such loops. 114 programs have one, and half of those have 3 or
fewer.

### A function of its own

LLVM chooses instructions for a whole function, by its `target-features`. So the loop's copy is a function:

```
bb1:                                  # where the loop starts, for each block of rounds
  rounds = int_sub stop i
  branch <at least 128> bb2 bb4(i, sum, seen)
bb2:
  wide = has_wide
  branch wide bb3 bb4(i, sum, seen)
bb3:
  all = call f_total.wide1(i, sum, seen, prices, stop, room)
  jump bb5(all.sum, all.seen)
bb4(i, sum, seen):                    # the loop as it was
  ...
bb5(sum, seen):                       # where it ends
```

- It's given what the loop starts with, and what it reads from outside of it. Constants are made again in
  it, as LLVM does more with one it knows.
- It gives back what's read after the loop, in an object if that's more than one. That's a kind there
  already was, so nothing new was needed for it. (The design had a terminator with several results.)
- What stays the same all along, as an array that the loop fills, is neither given back nor given round.
  The array would be counted if it were.
- The function has `+avx2`, and `noinline`. LLVM doesn't inline it into one with less anyway.
- It can't fail, so no message is different. A backtrace may have a line more, as a function with such a
  loop is bigger, and LLVM may no longer inline it.
- Arrays aren't marked `noalias`. LLVM asks whether they overlap as the loop starts, which didn't show.

The questions after each block of rounds stay where they are. A block has up to 1,024 rounds, which one call
is little next to.

Loops that wouldn't gain are left out:

- Those that add up floats, as that has an order, and those that read or write strings.
- Those that read an array at positions read from another (`xs[order[i]]`), as sorting by a key does.
- Those that make an array of booleans, or of objects whose fields aren't all numbers as big as each other.
  Several of those have to be put together before they're stored.

The function ends by saying that it's done with the wider halves of the registers (`vzeroupper`). LLVM adds
that itself, but not to a loop that only reads 256 bits and keeps 128, as from `f64`s to `f32`s. What came
after such a loop then took 120 ns longer.

It's a pass of its own, after `choose_arms`. It runs only for release builds, and only where the target is
x86-64. ARM's processors all have 128 bits, with comparisons of `i64`s, and few have more. It doesn't run
with `debug = "full"`, whose variables the function wouldn't have.

### Choosing

`has_wide` reads `ds_wide`: 0 for not asked yet, 1 for no, and 2 for yes. The first time, it's
`ds_ask_wide` that says, in a C runtime of its own, `cpu.c`, linked only with programs that have such a loop.
It asks whether the processor has AVX2, and whether the system keeps the wider registers, which are two
questions. Threads that ask at once get the same answer.

Fewer than 128 rounds stay in the loop as it was. With 32 to 96, some loops were quicker in the wide one and
others half as slow again, or worse. From 128 on none was slower, for `i32` and `i64` alike.

### What came of it

Best of 7 runs, the others being within noise:

| | Before | Now | Rust |
|---|--:|--:|--:|
| `tally` | 24 ms | 17 ms | 24 ms |
| `totals` | 43 ms | 30 ms | 39 ms |
| `prices` | 53 ms | 39 ms | 47 ms |

That's what building all of each program for AVX2 gave. Nanoseconds for a run of one loop:

| 1,024 rounds | Before | Now |
|---|--:|--:|
| `i32`, `sum + x` | 88 | 61 |
| `i32`, `sum + x` if it's over a limit | 148 | 85 |
| `i32`, an array of `x * 3 + by` | 215 | 169 |
| `i64`, `sum + x` if it's over a limit | 628 | 159 |
| `i64`, counting those over a limit | 490 | 103 |

Object files of programs that are nearly all such loops got 11 to 19% bigger (`arrays_made`, `totals`,
`prices`), and those took 0.05 to 0.16 s longer to compile. One with no such loop is the size it was.

Loops with no checks to begin with, which none of the benchmarks spends its time in, so those took what they
did:

| 1,024 rounds | Before | Now |
|---|--:|--:|
| The biggest `i64` | 876 | 145 |
| The biggest `i32` | 135 | 32 |
| An array of `x % 7`, of `i32`s | 503 | 186 |
| From `f64`s to `f32`s | 234 | 108 |
| An array of `{ x: x ^ k, y: x & 255 }`, of `i32`s | 233 | 145 |
| `x - 40` if that's over 0, of `f64`s | 238 | 179 |

An array of `x * 1.5 + 2` took the same, as reading and writing memory is most of that. `multi_key_sort`,
which has the standard library's sorts several times, got 7% bigger, and took 0.13 s longer to compile.

In a third of the test programs and benchmarks, 7 of 44 such functions had nothing done several at a time
before the third step, and 6 of 80 have now. Those gain nothing. In most of them LLVM turned the loop into
a formula.

### AVX-512

Each loop has a third copy, `f_total.wide1.widest`, for processors that do 512 bits at a time. After
`has_wide 256` says yes, `has_wide 512` picks between the two, so where there's no AVX2 nothing's asked
twice. `ds_ask_wide` gives 3 for it.

The first processors with AVX-512 (Skylake's servers, up to Cooper Lake) lower their clock for a while after
using all 512 bits, for whatever they do next too. So those are given the AVX2 copy. They're told apart by
VBMI2, which came with the next ones (Ice Lake, and AMD's Zen 4), and which nothing here uses. On the one
this was measured on (an Emerald Rapids Xeon), other work after such a loop took the same as without.
There was none of the first ones to measure on.

Best of 7 runs on that processor, which is slower than the one above:

| | AVX2 | AVX-512 | Rust | Rust, built for AVX2 |
|---|--:|--:|--:|--:|
| `tally` | 19 ms | 18 ms | 27 ms | 20 ms |
| `totals` | 37 ms | 31 ms | 47 ms | 31 ms |
| `prices` | 45 ms | 36 ms | 54 ms | 36 ms |

Of one loop, in nanoseconds, for 1,024 rounds:

| | AVX2 | AVX-512 |
|---|--:|--:|
| `i32`, `sum + x` | 68 | 55 |
| `i32`, `sum + x` if it's over a limit | 92 | 65 |
| `i32`, an array of `x * 3 + by` | 130 | 109 |
| `i64`, `sum + x` | 129 | 98 |
| `i64`, `sum + x` if it's over a limit | 176 | 124 |
| `i64`, counting those over a limit | 101 | 114 |

Counting is the one that's slower, by about a tenth. From 128 rounds on no other was. AVX-512's instructions
at 256 bits gained little (`totals` 37 ms to 35), so it's told to do 512.

It makes `totals`' object file 23% bigger, `arrays_made`'s 12% and `multi_key_sort`'s 5%, and they take 0.09
to 0.17 s longer to compile.

## Considered, and not chosen

- **The whole program twice.** Twice as long to compile, twice as big, and 15 of 18 benchmarks gain nothing.
- **Each function with such a loop twice.** Simpler, as nothing has to be taken out of a function. But that's
  39% more code, by the sample above.
- **Letting the system's loader choose** (`ifunc`), as C compilers do. It asks at every start, there's none on
  macOS, and it has no way to leave out short loops.
- **A flag, or a `cpu` in `duckstruct.toml`.** It's for those who know to use it and where the program will
  run. It could come as well, for a server that's known: then nothing is chosen while it runs.
- **SSE4.2 as a middle.** It has the comparison of `i64`s, and took those loops from 653 ns to 305 where AVX2
  took 149. Processors with that and no AVX2 are too old to be worth a third copy.
- **AVX2 with the rest that came with it** (BMI and others). It was the same as AVX2 alone.

## Steps

1. **The function and the call,** for the loops that `check_after` and `check_ahead` make. Built.
2. **Choosing:** `cpu.c`, `ds_wide`, and the fewest rounds. Built.
3. **Loops with no checks to begin with.** Built.
4. **AVX-512.** Built.

Each is measured before the next is begun: every benchmark before and after, lengths from 16 to 200,000, how
much longer `ds compile` takes, and how much bigger programs get.

## Tests

- `Compiler::with_wide_loops`: `Long`, as `ds` does it, `Any` for any number of rounds, or `None`. The program
  suite runs with `Any`, as its arrays are mostly short.
- `loops_do_the_same_on_any_processor`: the programs about loops, in each of those ways, on this processor and
  on two that are emulated: one without AVX2, and one with it and no AVX-512. It says so if the emulator,
  `qemu-x86_64`, isn't installed, or if this processor hasn't AVX-512, which the emulator can't do.
  With `ds_ask_wide` made to always say yes, it fails.
- A table in `mir/tests.rs` of loops, and what's given to each one's function and given back.
- Random programs run by the compiler before and after, as for the checks: the same output, and the same
  error at the same place.

## Open

- `sort.c` and the other C runtimes are built for any processor as well. They're not part of this.
