# Loops for wider processors

Status: designed, not built.

```
let total = for p in prices |0| |sum| sum + p
```

A native program is built for any x86-64 processor, as programs are copied to other machines. So its loops
do 128 bits at a time, or four `i32`s, which is what all of them can (SSE2). Most made since
2013 can do 256 (AVX2), but an instruction that a processor lacks kills the program.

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
- those that had no checks to begin with, such as one over floats.

It's the loop alone and not the function it's in. A function with one is often `main`, or has a lot inlined
in it: in a sample of 110 programs, those that would change hold 39% of all code, and most of it wouldn't
gain. In about 370 programs there are 574 such loops. 114 programs have one, and half of those have 3 or
fewer.

### A function of its own

LLVM chooses instructions for a whole function, by its `target-features`. So the loop's copy is a function:

```
bb5:                                   # where the loop starts, as now
  branch <enough rounds, and it's wide> bb6 bb7
bb6:
  call_wide f_total/wide1(xs, from, stop, room, sum, seen) -> bb9
bb7(i, sum, seen):                     # the loop as it is now
  ...
bb9(i, sum, seen):                     # where it ends, as now
```

- It's given what the loop reads from outside of it, and what it starts with. Constants are made again in it,
  as LLVM does more with one it knows.
- It gives back all that the loop does. There may be several, and a MIR function gives one value. So it's a
  terminator, `CallWide`, whose results are what the next block is given, like any other's. In LLVM it's a
  call that returns a struct.
- The function has `+avx2`, and `noinline`. LLVM doesn't inline it into one with less anyway.
- It can't fail, so no message or backtrace is different.
- An array that was just made is marked `noalias`, as LLVM would no longer see that it's new.

The questions after each block of rounds stay where they are. A block has up to 1,024 rounds, which one call
is little next to.

It's a pass of its own, `mir/wide.rs`, after `choose_arms`. It runs only for release builds, and only where the
target is x86-64. ARM's processors all have 128 bits, with comparisons of `i64`s, and few have more.

### Choosing

```
if rounds < 128 { the loop as it is now }
wide = ds_wide                      # 0: not asked yet, 1: no, 2: yes
if wide == 0 { wide = ds_ask_wide() }
if wide == 2 { the wide one } else { the loop as it is now }
```

`ds_ask_wide` is in a C runtime of its own, `cpu.c`, linked only with programs that have such a loop, like the
others. It asks whether the processor has AVX2, and whether the system keeps the wider registers, which are
two questions. Two threads that ask at once get the same answer.

128 rounds is a first guess: at 64 most loops already gain. It's to be measured for `i32` and `i64` apart.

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
- **AVX-512 now.** It took another 20% off two of the three. Not all new processors have it, and some run
  slower for a while after using it. `ds_wide` has room for a 3, so it can be a later step.

## Steps

1. **The function and the call:** `CallWide`, and the pass for the loops that `check_after` and `check_ahead`
   make, always taken. That's enough to measure.
2. **Choosing:** `cpu.c`, `ds_wide`, and the fewest rounds, by measuring.
3. **Loops with no checks to begin with.**
4. **AVX-512**, if it's still worth it by then.

Each is measured before the next is begun: every benchmark before and after, lengths from 16 to 200,000, how
much longer `ds compile` takes, and how much bigger programs get.

## Tests

- `Compiler::with_wide_loops`: as the processor has it, always, or never. The program suite, whose arrays are
  mostly short, runs with 1 as the fewest rounds, and the programs about loops run with never too. Without
  AVX2 on the machine that runs them, the first says so rather than passing for nothing.
- A table in `mir/tests.rs` of loops, and what's given to each one's function and given back.
- Random programs run by the compiler before and after, as for the checks: the same output, and the same
  error at the same place.
- With what's given back in the wrong order, or a register too few kept, these have to fail.

## Open

- Whether a program built here and run on a processor without AVX2 is ever tested on one. An emulator
  (`qemu-x86_64 -cpu`) can stand in for it.
- `sort.c` and the other C runtimes are built for any processor as well. They're not part of this.
