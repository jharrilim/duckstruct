# Benchmarks: `ds bench`

Status: built.

## Goal

One command says how long a piece of code takes, written beside it as its tests are:

```duckstruct nocheck
use bench::{ hidden }

bench "sort five" { hidden([5, 3, 1, 4, 2]).sort() }
```

```text
src/sort.ds
  sort five     11.6 ns   (min 11.4, ±2%)
```

`runt bench` ([bench/README.md](../../bench/README.md)) is something else, and stays: it times whole programs
against Rust's, for work on the compiler. This is for people timing their own functions.

## What goes wrong with a loop and a clock

Release builds with LLVM 22 on a shared cloud machine, a loop around each body, in ns a round:

| Body | As one would write it | With inputs known only as it runs, and the result used |
|---|--:|--:|
| Sorting 5 numbers | 6.7 (literals) | 12 |
| Splitting `"a b c d"` | 7 to 8 (a literal) | 51 to 53 |
| 50 multiplications and additions in a loop | 0.00 (result dropped) | 97 |
| Three divisions of a captured number | | **0.26** |

Three things make a time mean nothing, and each needs its own answer:

1. **The checker works out what's known** ([compile-time
   evaluation](../../site/src/content/docs/docs/concepts/compile-time-evaluation.md)). The first two rows time
   making a finished array.
2. **LLVM leaves out what nothing uses.** That's the third.
3. **LLVM moves what's the same in every round out of the loop.** That's the last, where the result *is* used and
   the input *isn't* known: it was worked out once.

And the machine is noisy: one unchanged loop took 150 to 260 ns in three runs of the same program.

## Writing them

1. **`bench "name" { ... }`, at the top level of any file.** The block is a function's body, as a test's is. It's
   what is timed, all of it.
2. **`bench` is a name anywhere else,** by the rule `test` has: only at the top level, with a string or a name
   that's called after it on the same line. Both are syntax errors today, so no program changes its meaning.
3. **Benches are left out of a program,** and of its tests, once parsed. The editor and `ds bench` check them, and
   `ds bench` leaves out tests.
4. **`bench` before a call adds whatever the call does,** as `test` does. That's how a bench has something set up
   that isn't timed:

   ```duckstruct nocheck
   use bench::{ case, group }

   bench group("sort", f() {
     let xs = shuffled(1000)
     case("sorted", f() = xs.sort())
     case("largest", f() = xs.sort()[999])
   })
   ```

   `group` and `after` do what `testing`'s do. `case` times its body.
5. **What a body gives is kept,** so it's never left out for not being used. A body that gives nothing is timed for
   what it does.
6. **A body can wait.** Each round awaits what it gives. For a body that gives no task that costs nothing that could be
   measured (76 ns a round with and without).
7. **A `?` that gives up, or anything that stops the program, fails the bench,** and the others still run.

## The `bench` module

| Function | What it does |
|---|---|
| `hidden(x)` | gives `x`, with nothing known about it |
| `case(name, body)` | adds a bench that times `body` |
| `group(name, body)` | adds a group |
| `after(body)` | runs `body` when the group's benches are done |

8. **It's on both backends, though `ds bench` only runs native programs.** A file's `use bench::{ hidden }` is part of
   the program its benches are left out of, so a native-only module would stop a page that has a bench from
   compiling.
9. **The name is taken from programs with a `bench.ds` of their own:** `use bench` finds the standard library's
   first, as with any module added to it. The release notes say so.

### `hidden`

10. **The checker** gives the argument's type without its value, for every type that has one: `[5, 3, 1]` is an
    `[i32]`, and `Option::Some(3)` an `Option<i32>` that may be `None`. A call of it is never pure.
    (`TyCheck::hide`.)
11. **MIR** has `Op::Opaque`, an empty piece of assembly that gives the integer it's given. `hidden` needs more, so it's
    an operation of its own, `Op::Hidden`:
    - any kind of value: a pointer or an integer of 32 or 64 bits through a register, and anything else through the stack;
    - said to change any memory, so that what an array holds is hidden with it;
    - it takes its value over and hands it on, so an array nothing else holds is still changed in place;
    - marked as having an effect, both for LLVM (`sideeffect`) and in `effects.rs` (`ACTS`), or it would itself be
      moved out of the loop. `Op::Opaque` isn't, and mustn't be, for what `in_place.rs` does with it.
12. **In JavaScript** it gives its argument. Nothing times it there.
13. **It hides a value, not the work of making it.** `hidden([5, 3, 1])` in a body makes the array in each
    round. A `case` in a group, with the array outside, doesn't.

### What the runner hides by itself

14. **Each round's result goes through `hidden`,** which is what keeps it.
15. **What a body captures is hidden again in each round,** which is what keeps the work in the loop. The
    round calls `hidden(body)()`: for a function, `hidden` hides each value it holds. So `case("sorted", f() =
    xs.sort())` needs nothing written for LLVM's sake.
16. **What's known to the checker still has to be hidden by hand,** as it's worked out before there's a loop: literals, and
    `let`s of them. So `ds bench` warns, `bench::known`, when what a body gives is a value that's already
    known, and its help is to put `hidden(...)` around the inputs. A body with some parts known isn't warned about,
    nor one that does something, such as `print`, and then gives a known value.

## Timing

17. **The loop is written in Duckstruct,** in the module, on `time`'s monotonic clock. Generic code is built for
    each body it's given, so the call costs nothing.
18. **It warms up for 100 ms,** doubling how many rounds it does, and from that picks how many take 10 ms: a sample.
    Then it takes 50, so a bench takes about 0.6 s.
19. **A body slower than 10 ms is a sample by itself.** It gets fewer of them, as many as fit in 5 s but at least 10.
20. **The program prints its samples, and `ds` works out the rest,** so the statistics are in one place and `--json` has
    every sample.
21. **It says the median, the fastest, and the spread:** half the distance between the quartiles, as a percentage of the
    median. A mean would follow whatever else the machine did. Over 10%, it says that the machine was busy.
22. **Nothing is subtracted for the loop.** It's a fraction of a ns, and a guess at it would be less certain than
    that. A body under 1 ns is reported as `under 1 ns`.

## `ds bench [path]`

23. **`path`, `--workspace` and `--only` are as for `ds test`,** and so is the exit status.
24. **It builds with the release profile.** Dev builds aren't what anyone ships. `--dev` asks for one.
25. **It builds a native program whatever the project is for,** as `ds debug` does, and needs a `ds` built with LLVM.
    See [targets.md](targets.md): JavaScript output is for a page, and times from Node would say little about one.
26. **`--json`** writes one object. Its `benchmarks` each have a `file`, a `name`, the `rounds` in a sample, and each
    sample in `ns` a round. Those that failed are in `failed`, with what they wrote (`output`).
27. **One at a time,** always, so that benches don't take the processor from each other.
28. **Builds go in `output/bench-release`** (or `bench-dev`), beside `test-dev`.

## How it's built

- **Parser to HIR.** A `BenchStatement` beside `TestStatement`, sharing its parsing and its type in the AST
  (`Stmt::Bench`). `Tests` in
  `crates/hir/src/db.rs` says which of the two is run, checked or left out, and what a file that's run ends with
  (`Tests::ending`). It's in the key of the build's fingerprint too, so the three builds are told apart.
- **The runner** is `testing`'s: turns, groups, and starting again after a failure. A bench is a case whose
  body is the timing loop (`__time` in `bench.ds`), and which prints a line for each sample
  (`__test_sample`). A test added in a run of benches is an error that says to use `bench::case`, and
  a bench added in a run of tests one that says `testing::case`.
- **The command.** Finding files, following a program's lines, timeouts and going on after a failure move out of
  `commands/test.rs` to `commands/runner.rs`, for both commands to use.

## Steps

1. **`hidden`,** with the module. Built: see below. Programs in `tests/programs` for each kind of value, on both backends, and tests
   that read the LLVM IR: the work of each row in the table above is still there, inside the loop.
2. **Syntax:** parser, AST, formatter, HIR, the editor's checking and highlighting. Built. The grammar in
   [tree-sitter-duckstruct](https://github.com/jharrilim/tree-sitter-duckstruct), a repository of its own, needs it too.
3. **Sharing `ds test`'s runner,** with no change to what it does. Built.
4. **`ds bench`,** the timing loop and `bench::known`. Tests check what's run and how it's reported, never a time.
   Built: see below.
5. **Docs:** a page beside Testing, one for the module, the CLI page and `ds skill`'s cheatsheet. Built:
   [Benchmarking](../../site/src/content/docs/docs/benchmarking.md) and
   [`bench`](../../site/src/content/docs/docs/reference/bench.md).
6. **Comparing.** Built: see below.

## Step 1, as built

With only `hidden(hidden(body)())` as the round, on the machine of the table above, in ns:

| Body | |
|---|--:|
| Nothing (`0`) | 0.3 |
| Sorting 5 hidden numbers | 15 to 16 |
| Sorting 5 literals | 7 |
| Splitting a hidden `"a b c d"` | 49 to 52 |
| 50 multiplications and additions on a hidden number | 33 to 34 |
| Three divisions of a captured number | 3.7 to 3.9 |

- **What a function captured is hidden with it** (decision 15): the divisions are in the loop, which
  `hidden_work_stays_in_its_loop` in `tests/programs.rs` reads the LLVM IR for.
- **Sorting is a few ns more than the 12 before,** as the array is made in each round (decision 13).
- **The 50 steps are a third of the 97 before.** There each round started from the last one's result. Here
  none waits for another, so the processor starts on the next before it's done. That's how often it can be done, not how
  long one takes, and it's what a loop of a program would mostly see. The docs should say so.
- **A `for` that's the last thing in a function** gives an array of what each round gives, even of nothing. So the timing
  loop isn't the last thing in its own.

## Step 4, as built

What `ds bench` says on the same machine:

```text
  sort five                        12.9 ns   (min 12.7, ±8%)
  sort five literals               6.93 ns   (min 6.86, ±0%)
  split                            50.4 ns   (min 49.4, ±1%)
  slow                             21.2 ms   (min 21.1, ±0%)
```

- **A bench's body is run once before it's timed,** to look at what it gives for a `?` that gave up. That's by what the
  value is, as for a test: a body that gives a `Result::Err` or `Option::None` on purpose has to give something else, such as
  `found is Option::None`.
- **A line is written as each bench is done,** so names are padded to a set width rather than to the longest.
- **`--timeout` is how long a round may take,** not a bench: each sample's line starts it again.
- **A top-level `let` that a body reads** isn't captured by it, but its work stays in the loop too, as `hidden` is said to
  change any memory. Three divisions of one take the 3.7 ns that those of a captured number do.
- **`bench::known` is for bodies written where they're added,** in `bench "name" { ... }` or a call of `case`. One passed by
  a name isn't looked at.

## Comparing (step 6)

```bash
ds bench --save before
ds bench --against before
```

29. **What's saved is the built program, not its times.** Two runs minutes apart can't be compared on a machine like the one
    above. `--save` only builds, into `output/bench-release-saved/<name>`, and `--against` runs the old and the new.
30. **They take turns at every sample,** of 10 ms: both programs are started, and one waits (`__test_await_turn`) while the other
    takes one. So only one runs at a time, and what's looked at is how long one took against the other right beside it.
31. **Each benchmark is started 16 times over, for 5 samples each.** `ds` asks both programs what they have (`DS_TEST_LIST`), and starts
    them for one benchmark that's in both (`DS_TEST_ONE`). Groups after it aren't set up. If it takes over 10 s there are fewer, but at
    least 8 starts.
32. **It only calls a change one if it's over 5%,** and 12 of the 16 starts went the same way. Otherwise it says there's no
    change it can see.

### What that's from

Fourteen benchmarks, from 4 ns to 7 µs, were compared with themselves on the machine of the table at the top, idle and with
more busy processes than processors. The share of comparisons that would see a real change is from the same samples, with the later ones
made that much longer.

| | False alarms | Sees 10% | Sees 20% | A benchmark |
|---|--:|--:|--:|--:|
| Whole programs in turns, 20 times, 90% agreeing | 0 of 70 | 11% | 23% | 2.4 s |
| A sample each in turns, 5 starts of 10, 90% of samples agreeing | 1 of 56 | 23% | 66% | 1.4 s |
| **16 starts of 5, 75% of starts agreeing** | 0 of 84 | 97% | 99% | 2.7 s |

- **Whole programs in turns** was the first plan, as `bench/run.py` does it. The machine has spells of 50 to 500 ms when it's up
  to twice as slow, and a benchmark's two turns were a second apart, so a spell fell on one of them.
- **A program differs from one start to the next.** Sorting 1000 shuffled numbers is up to 30% quicker or slower for as long as
  one start lasts, on one processor too. More samples of a start say nothing about that, so it's starts that have to agree.
- **Busy,** the last row had no false alarms, saw 10% in 95% of comparisons, and 20% in all.

## Later

- Allocations in each round, beside the time.
- Running benches in a browser, for JavaScript.
- One bench over several sizes, reported as a table. A `for` in a group does it now, a line for each.

## Not done

- **A module without syntax,** with `ds bench` running ordinary programs. A bench couldn't reach what isn't `pub`,
  or would have to be left in the program.
- **Hiding literals in a body by itself.** A `2` in `x * 2` is part of what's being timed, and a `[5, 3, 1]` is an input:
  only whoever wrote it knows which.
