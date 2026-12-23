# Overflow checks that cost less

Status: a design. Nothing here is built.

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
  If they come to `k` in the longest way through a round, it fits if `start + k * rounds` does.
- **What follows the index**: made only of the index, values from outside the loop and constants, with
  `+`, `*` and `/` by a constant above 0. If all it's made of is at least 0, it only grows with the
  index, so it fits in every round if it does in the last. That's worked out with the last index, with
  flags for what overflows. Values from outside are asked whether they're at least 0 as the program
  runs, unless `ranges` already shows it.

The question itself mustn't overflow or stop. It's worked out with wrapping arithmetic and overflow
flags, and any flag means no. With no rounds, the loop as it is now is taken.

It's only done if every overflow check in the loop goes. One left would still be in LLVM's way, for
twice the code. Index checks stay: LLVM takes out most of them.

### Calls

`spectral_norm`'s arithmetic is in a function, `a(i, j)`, and calls aren't put in line until LLVM does
it, which is after this. So in the loop with no checks, a call to a small function that has no branches
but its checks, and does nothing but arithmetic, is replaced by what it does. The other loop keeps
the call, and so its line in a backtrace.

### Limits

Code grows, so only innermost loops of up to about 60 instructions. Not where the loop can already be
turned into something else by `merge_loops`: it runs after that, and before reference counting.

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
good as a coin toss for most numbers. Only `collatz` has one, of the programs looked at. It's worth
building after the first, and only if it stays small.

## Steps

1. **Counters**: the loop made twice, and the question ahead, for counters alone.
2. **What follows the index**, and small functions called with it. That's `spectral_norm`.
3. **Odd or even**, as above. That's `collatz`.

Each is measured before the next is begun: every benchmark before and after, `collatz` at several
places in memory, and how much longer `ds compile` takes and how much bigger programs get.

## Tests

- A table in `mir/tests.rs` of loops, and how many overflow checks the quicker one has.
- Programs that overflow in the first round, a middle one and the last, by one: the same output, error
  and line as before. And just short of it, where the quicker loop is taken at its limit.
- Loops of no rounds, values below 0 from outside, a counter that starts below 0, `i8` to `u64`.
- Random programs run by the compiler before and after, as for [effects.md](effects.md), made to come
  close to each type's ends.

## Considered, and not chosen

- **Going through the loop without stopping, then looking whether anything overflowed.** It needs no
  reasoning about what grows. But in C it made `spectral_norm`'s loop slower than now: 245 ms against
  170, as every flag is still worked out.
- **Solving for the values that fit**, so that `3 * n + 1` is one comparison of `n`. It took 155 to
  168 ms at the four places, where the plain flags took 171 to 183. That's more to get right for
  little.
- **Both arms for every small `if`.** See the table above.
