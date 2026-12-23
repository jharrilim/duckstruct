# Overflow checks that cost less

Status: all three steps are built. Counters and sums of the index are in `mir/ahead.rs`, and odd or
even in `mir/choose.rs`.

An integer overflow stops a Duckstruct program, and that stays so: same message, same line, same
moment. What a check costs is rarely the check itself. It's that LLVM can't change a loop around an
instruction that may stop the program (see [range-analysis.md](range-analysis.md)). This is about two
ways to ask the question somewhere cheaper.

## What there is to gain

On a cloud machine, a noisy one, best of 5 to 9 runs. The programs are what `ds` makes, with their LLVM
code changed by hand, but for the two rows on counting, where all but the first number is from the same
loop in C or Rust:

| | Now | As designed | No checks at all | Rust, unchecked |
|---|--:|--:|--:|--:|
| `spectral_norm` | 199 ms | not tried (see below) | 129 ms | 138 ms |
| Counting the items over a limit, half of them | 416 ms | 22 ms | | 24 ms |
| The same, one in a thousand | 50 ms | 21 ms | | 25 ms |
| `collatz` | 250 to 350 ms | 171 to 183 ms | 123 to 129 ms | 143 ms |

For `spectral_norm`, the design was tried in C: 142 ms, against 140 without checks and 170 with them.

`collatz` has a range because where its loop lands in memory changes its time: the same instructions,
moved by 16 bytes, take 259 ms or 352. So it was timed at four places. **One timing of `collatz`, before
and after a change, says little.** The new code took about the same at all four.

`nqueens` would go from 265 to 230 ms without its check, but that's of a sum after a call, which
neither way helps.

How often there's something to do, in the 550 different innermost `for` loops of 60 programs: 99 have
an overflow check left in our own code. In 46 of them one follows the loop's index, and in 15 there's a
counter. (Some of those LLVM takes out by itself.)

## 1. One check ahead of a loop

```
for x in xs |0| |n| if x > limit { n + 1 } else { n }
for j in 0..v.length() |0.0| |acc| acc + a(i, j) * v[j]
```

A `for` knows how many rounds it has before it starts. If nothing can overflow in any of them, that's
known then too. The loop is made twice:

```
if <nothing can overflow> { the loop, with no overflow checks } else { the loop as it is now }
```

The second is the program as written, so an overflow is reported just as it is today, by the same code,
after whatever the loop had done by then. The question ahead needn't be exact. If it says no when
nothing would have overflowed, the loop is only as slow as now.

Two kinds of check can be asked about ahead:

- **A counter**: a running value that's only ever passed on as it is or with constants above 0 added.
  If they come to `k` in the longest way through a round, it fits if `start + k * rounds` does. It may
  also be set to a constant, or something from before the loop, which are then starts like the first.
- **Sums of the index**: made only of the index, values that are the same in every round, and constants,
  with `+`, `-`, `*`, and `/` by a constant above 0. If each part only goes up with the index, or stays
  the same, so does the sum (and one taken away is to go down). Then it's never outside what it is in
  the first round and the last, and if both fit, so do the rest. So all of it is worked out for those
  two rounds. A product also needs both sides to be at least 0, or it may go down and then up:
  `i * (i + 30)` is 0 for both -30 and 0, and -225 between them. That's asked as the program runs. The
  index made another kind of integer is to be one that kind holds.

The question itself mustn't overflow or stop. For counters there's no arithmetic in it to: half of what
the type holds is kept for the loop, which gives a most rounds and a highest start, both constants. An
`i32` that goes up by 1 is counted with no checks for up to 1,073,741,823 rounds, if it starts no higher
than 1,073,741,824. (An `i8` gets 63, so one that small gains less.) A sum of
the index is worked out with arithmetic that wraps, and the same overflow checks as in the loop, any of
which means no. That's about the work of a few rounds, so a loop of under 8 goes on as it was.

It's only done if every overflow check in the loop goes. One left would still be in LLVM's way, for
twice the code. Index checks stay: LLVM takes out most of them.

### Calls

`spectral_norm`'s arithmetic is in a function, `a(i, j)`, and calls aren't put in line until LLVM does
it, which is after this. So in the loop with no checks, a call to a small function is replaced by what
that does: one of up to 30 instructions, with no loop, that stops only where it overflows. The other
loop keeps the call, and so its line in a backtrace.

### Limits

Code grows, so only innermost loops of up to 60 instructions, that call nothing, take no memory and
print nothing. With one of those in it, a check saved isn't worth a second loop. It's done after loops
are merged, which may leave fewer, and before reference counting.

### A struct's fields, each by itself

The only way to have two running values is an object, and at first a loop with one gained nothing:

```
if r > limit { Tally { over: t.over + 1, under: t.under } } else { t }
```

LLVM splits up a struct passed from block to block if every way makes a new one. Here one passes on the
one it was given, so it stayed whole, and LLVM didn't see two numbers. So a struct of up to 16 numbers,
and nothing else, is now given to a block a field at a time (`parts_of`, in `mir/emit.rs`). Doing it to
every struct made a program with big async functions take 30% longer to compile, for nothing measured.

### What it gave

On the same machine as above, before and after, taking turns:

| | Before | After | Rust | Rust, checked |
|---|--:|--:|--:|--:|
| `tally`, a benchmark added for this | 592 ms | 26 ms | 26 ms | 571 ms |
| Counting the items over a limit, half of them | 416 ms | 25 ms | 24 ms | |
| The same, one in a thousand | 50 ms | 29 ms | 25 ms | |

No other benchmark changed, and neither did how long programs take to compile, beyond noise. Few
programs have a loop for it: 12 loops in the 362 of `tests/programs` and `bench`. Among them are those
that count lines and columns for errors in TOML, YAML, XML and HTML.

Then sums of the index, on another day, when the machine was quicker:

| | Before | After | Rust |
|---|--:|--:|--:|
| `spectral_norm` | 121 ms | 91 ms | 96 ms |
| `reverse()` of 30 numbers, 4 million times | 77 ms | 59 ms | |
| The same of 9 numbers, 6 million times | 45 ms | 48 ms | |
| The same of 3 numbers, 8 million times | 37 ms | 40 ms | |

So where an array is short, asking costs about half a nanosecond for nothing. No other benchmark changed.
Looking for these loops takes 1 ms of the seconds that the slowest test programs take to compile. In the
other 360 programs of `tests/programs` and `bench`, about 40 different functions have such a loop. The most
used are `reverse()`, and the reading of several bytes as one number.

## 2. An `if` with no branch

```
n: if s.n % 2 == 0 { s.n / 2 } else { 3 * s.n + 1 }
```

`collatz` doesn't know its rounds, so nothing can be asked ahead. Its cost is guessing which arm is
next, wrong about half the time. Both arms can be worked out and one chosen, if an overflow in the arm
that's not wanted is let pass:

```
half = n / 2;  up = 3 * n + 1, wrapping, with a flag for each step
if no flag { n = choose(n % 2 == 0, half, up) } else { the `if` as it is now }
```

The `if` as it is now then does the right thing for either arm. LLVM kept this shape through
all it does, and made one jump, nearly never taken, and a conditional move.

**This isn't always quicker.** If the processor can guess the condition, the branch is nearly free, and
working out both arms isn't. In C, choosing between `3 * s + 1` and `s >> 7`, and counting:

| | Branch | Both arms |
|---|--:|--:|
| Counting, condition at random | 335 ms | 84 ms |
| Counting, true one time in a thousand | 40 ms | 88 ms |
| Choosing, at random | 189 ms | 197 ms |
| Choosing, true one time in a thousand | 57 ms | 195 ms |

Of 70 `if`s of this shape found in loops, most are in parsers, asking whether a byte is a newline or a
digit, which is guessed well. Doing it to all of them would make those slower. So it's only for a
condition on whether a number is even or odd (`x % 2` or `x & 1`, compared with 0 or 1), which is as
good as a coin toss for most numbers.

### How it's built

- Each arm may have up to 8 instructions of arithmetic on numbers, and stop only where it overflows. One
  of them has a check: with none, LLVM does this by itself.
- A condition on a loop's index is left alone. That's even every other time, which is easily guessed.
- An object is chosen a field at a time.
- `n / 2` rounds towards 0, so for a number below 0 it's more than a shift. Where it's only wanted if `n`
  is even, a shift does. That took `collatz` from 215 ms to 173. It needs to be known that `n` is even: if
  `n % 2 == 1` is false, `n` may be -1, as `-1 % 2` is.
- The choice is marked `unpredictable`, or LLVM may make a branch of it again.

### What it gave

`collatz` at the four places in memory, best of 5: 208 to 303 ms before, and 170 to 181 after. Rust takes
148. No other benchmark changed.

A loop over 20,000 numbers, 5,000 times, by what the numbers are:

| | Branch | Both arms |
|---|--:|--:|
| Odd or even at random | 300 ms | 78 ms |
| All even | 37 ms | 81 ms |
| All odd | 45 ms | 77 ms |
| At random, each round needing the one before | 289 ms | 136 ms |
| All even, needing the one before | 55 ms | 136 ms |

**So it's slower, by up to 2.5 times, for numbers that are nearly all one or the other.** That's a guess
about what programs do, and not something known about them. In the 361 other programs of `tests/programs`
and `bench` than its own tests, only `collatz` has such an `if`.

## Steps

1. **Counters** (built): the loop made twice, and the question ahead, for counters alone.
2. **Sums of the index** (built), and small functions called with it. That's `spectral_norm`.
3. **Odd or even** (built), as above. That's `collatz`.

Each is measured before the next is begun: every benchmark before and after, `collatz` at several
places in memory, and how much longer `ds compile` takes and how much bigger programs get.

## Tests

- A table in `mir/tests.rs` of loops, and whether each is made twice.
- Programs that overflow, or come as near as they can (`counters*.ds`): the same output, error and line
  as before. With every kind of integer, starts below 0, and loops of no rounds.
- Random loops, 12 to a program, run by the compiler before and after, with starts near where each type
  ends: 105 programs and 10,080 runs did the same, 1,050 of them stopping. (45 more didn't compile.) With
  the question made wrong on purpose, 15 of 17 programs did something else. (The script isn't in the
  repository.)
- The same for sums of the index (`sums*.ds`): 61 programs did the same in 11,712 runs, 3,900 of them
  stopping. With nothing asked about the last round, 5 of 10 did something else. Those programs don't
  reach a product that's lower between its ends, or an index that wraps to where it started, so
  `sums_dip.ds` and `sums_wrap.ds` do; each is wrong without the question for it.

- `if`s on odd or even (`odd_or_even*.ds`, and a table in `mir/tests.rs`): 60 random programs did the same
  in 11,520 runs, 3,715 of them stopping. With all but the first overflow let pass, all 8 tried did
  something else, and with `n % 2 == 1` taken to say that others are even, 1 of 8 did.

## Considered, and not chosen

- **Going through the loop without stopping, then looking whether anything overflowed.** It needs no
  reasoning about what grows. But in C it made `spectral_norm`'s loop slower than now: 245 ms against
  170, as every flag is still worked out.
- **Solving for the values that fit**, so that `3 * n + 1` is one comparison of `n`. It took 155 to
  168 ms at the four places, where the plain flags took 171 to 183. That's more to get right for
  little.
- **Both arms for every small `if`.** See the table above.
