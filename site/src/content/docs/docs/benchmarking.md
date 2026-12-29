---
title: Benchmarking
description: Timing your own code with ds bench, and making sure that the time is of the work you meant.
---

A benchmark is a name and a block, at the top level of any file, as a [test](../testing/) is:

```duckstruct
use bench::{ hidden }

f longest(text: string) = for w in text.split(" ") |""| |best| {
  if w.length() > best.length() { w } else { best }
}

bench "longest word" { longest(hidden("a duck waddled past")) }
```

`ds bench` times the benchmarks of every file in the project:

```text
src/words.ds
  longest word                     49.6 ns   (min 49.3, ±0%)

1 timed (0.9 s)
```

A round of this one takes 49.6 nanoseconds. The next part is about [`hidden`](#hide-what-goes-in),
which nearly every benchmark needs.

Benchmarks can use everything in their file, not only what's `pub`. They aren't part of the program or of
its tests: `ds compile`, `ds run` and `ds test` leave them out.

`ds bench` builds a native program, optimized as `ds compile` does it, whatever the project is for. So it
needs a `ds` built with [LLVM](../cli/#targets), and says little about how quick the code is in a browser.

## Hide what goes in

The compiler works out [what it can](../concepts/compile-time-evaluation/) while it compiles. With its
input written in it, a benchmark has no work left to time:

```duckstruct
f total(xs: [i32]) = for x in xs |0| |sum| sum + x

bench "total" { total([3, 1, 2]) }
```

`ds bench` warns of that:

```text
warning[bench::known]: what this benchmark gives is known before it runs, so there's no work to time
 --> src/known.ds:3:17
  |
3 | bench "total" { total([3, 1, 2]) }
  |                 ^^^^^^^^^^^^^^^^ worked out by the compiler
```

[`hidden(x)`](../reference/bench/#hidden) gives `x` with nothing known about it, so the work is done as the program
runs. Put it around what the code starts from:

```duckstruct
use bench::{ hidden }

f total(xs: [i32]) = for x in xs |0| |sum| sum + x

bench "total" { total(hidden([3, 1, 2])) }
```

The warning is only for a benchmark that's known all through. When just a part of one is, that part isn't timed and
nothing is said, so hide every input that the real program wouldn't know.

`ds bench` does the rest of the hiding itself. What a block gives counts as used, so the work of making it isn't left out.
Neither is work moved out of the loop because it's the same in every round.

## What a block can do

Everything in the block is timed, making its inputs too: `hidden([3, 1, 2])` makes an array in each round. To leave
that out, see [setting something up](#setting-something-up).

A block is the body of a function, so it can wait for a task with `await`. The time has the waiting in it.

These fail a benchmark, and the others still run:

- **Something that stops the program,** such as an index out of range or a failed `assert`.
- **Giving a `Result::Err` or an `Option::None`,** which is what a `?` that gives up does. To time a search
  that finds nothing, give something else, such as `xs.find(f(x) = x == 9) is Option::None`.
- **A round that takes over a minute,** or what `--timeout` says.

Before its benchmarks run, a file's own `let`s are made. Its other top-level statements don't run.

## Reading the times

```text
  longest word                     49.6 ns   (min 49.3, ±0%)
```

| | |
| --- | --- |
| `49.6 ns` | the median: half the samples took less for each round, and half more |
| `min 49.3` | the fastest sample |
| `±0%` | the spread: how far from the median the middle half of the samples are |

A benchmark warms up for 100 ms, and is then timed in 50 samples of about 10 ms, each of as many rounds as fit.
A round that takes longer than 10 ms is a sample by itself, and a slow one gets fewer samples, but at least 10.

- **Over ±10%, the machine was busy** with something else, and it says so. Run it again when it isn't.
- **A few percent between two runs says little,** even with a small spread. Laptops slow down as they warm up, and
  other programs come and go.
- **`under 1 ns` is about nothing.** The work is a step or two of the processor, or was left out.
- **It's how often the work can be done,** which can be quicker than doing it once. A processor starts on the next round
  before it's done with the last, when neither needs the other's result.

## Setting something up

`bench` before a call adds whatever benchmarks the call does. With the
[`bench`](../reference/bench/) module, that's how to have something ready that isn't timed:

```duckstruct
use bench::{ case, group, after }

bench group("sort", f() {
  let xs = for i in 0..1000 { i * 7919 % 1000 }
  let sorted = xs.sort()
  after(f() { print("run once, after them") })

  case("shuffled", f() = xs.sort())
  case("already sorted", f() = sorted.sort())
  for n in [10, 100] { case("the first ${n}", f() = xs.slice(0, n).sort()) }
})
```

```text
src/sort.ds
  sort > shuffled                  3.90 µs   (min 3.85, ±1%)
  sort > already sorted             425 ns   (min 419, ±0%)
  sort > the first 10              49.8 ns   (min 46.8, ±5%)
  sort > the first 100              581 ns   (min 546, ±1%)
```

Only what's in a `case`'s function is timed. What it uses from around it is hidden in each round, so `xs` needs no
`hidden` for that. It still does if the compiler can work it out, as it could a short array written in the file.

Groups work as [those of tests](../testing/#testing-libraries) do. A group's function is called when its turn comes,
and its benchmarks run once it has added them all. Clean up with `after`, rather than `with let`, which would close
its value before they had run.

## Before and after a change

To see whether a change makes code quicker, keep the benchmarks as they are now, make the change, and compare:

```bash
ds bench --save before
# ... change the code
ds bench --against before
```

```text
src/sort.ds
  sort > shuffled                  3.99 µs → 2.22 µs      46% less time
  sort > already sorted             427 ns → 426 ns       no change seen
```

`--save` keeps the built programs, and times nothing. `--against` runs the old and the new program in turns, one waiting while the
other takes a sample. So it doesn't matter how busy the machine was when you saved them, and it's a much better
way to compare than reading the times of two runs.

**A change is only called one if it's over 5%,** and most of the turns agree on it. "No change seen" can be a
smaller one. It takes about 3 seconds a benchmark, and longer for one whose round is over 100 ms.

Benchmarks are matched by their names, and one that's only in the old or the new is said to be. A change elsewhere in a
program can move a benchmark by a few percent too, by moving its code or its memory.

You can save under any number of names. The programs go in the project's output folder (`output/bench-release-saved`), so
delete them there, and keep them out of git as you do the rest of it. Saving under a name again replaces what it had. A file
outside a project has them in the cache folder.

## Running some of them

```bash
ds bench                       # every file in the project
ds bench src/sort.ds           # one file's, or a directory's
ds bench --only "first"        # those with this in their names, or their groups'
ds bench --workspace           # those of every project in the workspace
ds bench --timeout 300         # a round has 60 seconds, unless you say
ds bench --dev                 # not optimized, as `ds run` builds the program
ds bench --json                # every sample, for another program to read
ds bench --save before         # keep them to compare with, rather than time them
ds bench --against before      # what's changed since
```

They run one at a time, so that none slows another down. It exits with status 1 if a benchmark failed or a file didn't
compile. No time makes it fail, however slow, and nor does a change.

`--json` writes one object, once they're all done:

```json
{
  "benchmarks": [
    { "file": "src/words.ds", "name": "longest word", "rounds": 201326, "ns": [49.9, 50.1, 49.8] }
  ],
  "failed": [
    { "file": "src/words.ds", "name": "stops", "output": "index 5 is out of range: the array's length is 2\n  at src/words.ds:9:17\n" }
  ]
}
```

`ns` has how long a round took in each sample, in nanoseconds, and `rounds` is how many rounds each sample was of.

With `--against`, each benchmark has `before` and `after` in place of those. They're lists of lists, one for each time the two programs
were started, of how long a round took in nanoseconds. `change` is `-0.46` for 46% less time, and `null` when none was seen. Benchmarks that
couldn't be compared are in `unmatched`, each with a `file`, a `name`, and whether it's `in` the `before` or the `after`.
