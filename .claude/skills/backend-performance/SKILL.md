---
name: backend-performance
description: Make the programs duckstruct's native (LLVM) backend builds run faster - measure them against Rust, read the assembly both make, get the backend to emit something as cheap or cheaper, and keep `bench/README.md` up to date. Use when asked to optimize or speed up compiled programs, compare with Rust, look into a benchmark, add a benchmark, or change a pass in `crates/codegen/src/llvm/` (`mir/`, reference counting, the C runtimes) for speed.
---

# Backend performance work

The goal is that a released program is as fast as the same one in Rust, or faster, and does exactly
what it did: the same output, and the same error at the same place. The type checker knows a lot
that LLVM can't see, so matching Rust isn't the limit.

The loop is: measure, read the assembly, find what's wasted, try the better version by hand, get the
compiler to emit it, prove nothing else changed, and update the benchmark doc.

## 1. Measure

```bash
runt bench -- --only totals,prices
```

It builds each program in Duckstruct and Rust as they ship, and has them take turns. The columns are
in `bench/README.md`. The one with overflow checks is what our promise to stop at an overflow costs.

- Keep a copy of the `ds` from before the change, and time old, new and Rust **in turns**, best of 7 or
  more. Machines are noisy, and two runs minutes apart can't be compared.
- A difference under 5% is noise until it's been seen again. So is a surprising win.
- Time the loop by itself at many lengths too (8 to 200,000), as well as lengths that leave rounds over
  (127, 131). A way that's quicker for 1,000 numbers can be slower for 40.
- Some gaps aren't instructions: past the caches a loop waits for memory, and `collatz` moves by a third
  with where its loop lands. Find out which it is before changing anything.

## 2. Read the assembly, Rust's too

After `runt bench`, both programs are still in `target/bench`:

```bash
objdump -d --no-show-raw-insn target/bench/rust/release/totals | awk '/totals[0-9a-z_]*>:$/,/^$/'
```

```bash
objdump -d --no-show-raw-insn target/bench/duckstruct/totals/output/llvm/totals | awk '/<(f_|main)[^>]*>:$/,/^$/'
```

`output/llvm/index.ll`, beside ours, is the LLVM IR after optimization, which often says *why*. Rust's goes
in `target/bench/rust/release/deps/` with:

```bash
(cd bench/rust && cargo rustc --release --bin totals --target-dir ../../target/bench/rust -- --emit llvm-ir)
```

Find the hot loop in each, and compare them instruction by instruction:

- **What does ours have that Rust's doesn't?** Usually a check that branches, a count going up or down, a
  load repeated each round, or an array made only to be read once.
- **Does one do several at a time and the other not?** (`paddd %xmm`, `ymm`, or `add` one by one.) Something
  that may stop the program in the loop is what most often keeps LLVM from it.
- **Is Rust's the best there is?** Don't assume so. Is it unrolled? Does it wait on one running value where
  there could be four? Does it use a cheaper instruction for numbers that are known to be small?

## 3. Try the better version by hand

Write the loop you'd like in C, or edit the `.ll` or the assembly, and time it before touching the
compiler. It says what there is to gain, and some ideas gain nothing.

Then pick the target: the improved version if it's correct and quicker, or else the same as Rust's.
"Correct" includes overflow, empty arrays, and numbers at either end of their type.

## 4. Get the compiler to emit it

**Go through LLVM.** Don't ship assembly for generated code. Give LLVM a loop that it makes into those
instructions, by taking away what stops it. In order of preference:

1. Say something the checker or a range already proves, so that a check or a count isn't emitted.
2. Change the shape in MIR (`crates/codegen/src/llvm/mir/`), where loops, checks and arrays are still
   recognizable.
3. Change what's emitted for one operation (`mir/emit.rs`), or a C runtime (`sort.c`, `map.c`, `number.c`).
   An enum's is in `unions.rs` and `debug/variables.rs` (`enum-layout.md`). A map's layout is known in `map.c`, `map_paths.rs`, `debug/variables.rs` and `debug/printers/core.py`.

What's there already, so look here first:

| File in `mir/` | What it does | Design doc |
|---|---|---|
| `ranges.rs`, `recursion.rs` | Drops checks that can't fail; makes recursion that adds up a loop | `range-analysis.md` |
| `totals.rs` | Passes a loop's total to the calls of its own function that it adds up | `range-analysis.md` |
| `merge.rs`, `effects.rs` | Makes one loop of two that feed each other | `effects.md` |
| `split.rs` | Cuts a string's pieces as a loop comes to them | `split-loops.md` |
| `last.rs` | Keeps the number an array was last given beside it, where it's read back | `last-pushed.md` |
| `room.rs` | Makes an array at its full size where a loop pushes one element in each round | `room-ahead.md` |
| `ahead.rs`, `sizes.rs` | Checks for overflow, another array's length, or an index like `y * w + x`, once ahead of a loop, or for overflow after each 1,024 rounds | `cheaper-checks.md` |
| `in_place.rs` | Has a loop that sets elements of an array one after another write in place, with nothing in it that stops | `tables.md` |
| `choose.rs` | Works out both arms of an `if` that can't be guessed | `cheaper-checks.md` |
| `wide.rs` | Copies loops for processors with AVX2 and AVX-512 | `wide-loops.md` |
| `ownership.rs` | Counts references, and leaves out those it can | `memory-management.md` |
| `by_pointer.rs` | Passes large values by pointer, to where they are if that's held | `large-values.md` |
| `taken.rs` | Has a loop take the elements out of an array nothing else holds, so they're changed in place | `taken-elements.md` |
| `unique.rs` | Asks once ahead of a loop whether anything else holds an array it sets | `array-set.md` |

In `module.rs`, `align_loops` starts innermost loops at a cache line. Code moves whenever anything before it
does, so for a few percent either way, compare the loop at the same place in both programs before believing it:
`.p2align 6` and then `.nops N` ahead of its label in the assembly.

The order they run in is `lower` in `llvm/mod.rs`, and it matters. For anything bigger than a small fix,
write a design in `docs/design/` first, with the measurements from step 3.

**Rules that hold:**

- **JavaScript never costs a native program speed.** JavaScript output is for a page, where nobody runs heavy work.
  Native speed is what the language is sold on. So don't keep a slower order, algorithm or rounding so that both give
  the same last bits: use what the processor has (fused instructions, more running sums), and let JavaScript do the plain thing.

- A program runs on any processor of its architecture. An instruction that not all have needs a check as
  it runs, as `wide.rs` does.
- An overflow still stops the program, with the same message and place.
- Leave a loop alone if it wouldn't gain. Count how many loops of `tests/programs` a pass reaches, and
  how many come out better: the others are only bigger.

After the change, **read our assembly again**. That it's quicker doesn't say it's what you meant, and LLVM
may have done something else.

## 5. Prove that nothing else changed

- The suites, as in the `branching` skill, and a program in `tests/programs/` for what's new, with lengths
  and numbers around each limit it has.
- A table in `mir/tests.rs` of what the pass takes and what it leaves.
- Random programs, compiled by the old and the new `ds`: the same output, errors and exit status. Have
  many of them overflow. Check that they reach the new code, or they prove nothing.
- Break it on purpose, and see a test fail.
- The memory snapshot: read each line that changed. Compile time and the size of the object file, too.

## 6. Keep `bench/README.md` up to date

Its table is part of the work, not something for later. When a change moves a benchmark, or adds one,
in the same pull request:

1. Run **all** of them again, on one quiet machine: `runt bench -- --rounds 13`.
2. Replace the whole table, both means, and the date, processor and `rustc` above it. Never edit one row,
   or put in a time from another run or machine.
3. Go through "What's behind the larger gaps" and correct what's no longer so. Explain rows where we lose
   as plainly as those where we win.
4. If new benchmarks move the means, say what they'd be without them.

If no benchmark shows what you're improving, add one ("Adding one" in that file). Its Rust is what a Rust
programmer would write, and has to print the same. Sizes shouldn't flatter us: check that Rust isn't
waiting on its allocator, for one.

If nothing moved, leave the table, and put the loop's own timings in the design doc.
