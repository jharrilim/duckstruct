# Overflow checks that cost less

Status: all of it is built. Counters, sums of the index and other arrays' lengths are in `mir/ahead.rs`, odd or even in
`mir/choose.rs`, and checks after the fact in `mir/sizes.rs`.

An integer overflow stops a Duckstruct program, and that stays so: same message, same line, same
moment. What a check costs is rarely the check itself. It's that LLVM can't change a loop around an
instruction that may stop the program (see [range-analysis.md](range-analysis.md)). This is about two
ways to ask the question somewhere cheaper, and one to ask it later.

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
twice the code. Index checks may stay: LLVM takes out most of them, and see
[below](#an-index-worked-out-from-the-loops) for the others.

### Calls

`spectral_norm`'s arithmetic is in a function, `a(i, j)`, and calls aren't put in line until LLVM does
it, which is after this. So in the loop with no checks, a call to a small function is replaced by what
that does: one of up to 30 instructions, with no loop, that stops only where it overflows. The other
loop keeps the call, and so its line in a backtrace.

A function that calls others counts as well, if those are small and all of it comes to no more than that, up to 4 calls deep. A closure that calls a
method is two: `t.map(f(x) = x.exp())` took 5.5 ns a number, and takes 0.58.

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

### Another array's length

```
for i in 0..xs.length() |0.0| |sum| sum + xs[i] * ys[i]
```

Nothing here can overflow, but each round asks whether `ys` has an element `i`. That's asked ahead in the same
way: whether `ys` is as long as the loop goes, and whether a range that doesn't start at 0 starts above it.
If not, the loop as it is stops where it would have, with the same message.

Only loops with a running float are made twice for it. Those can't be done several rounds at a time, as floats
have to be added in order, so the check is a good part of each. LLVM does several rounds at a time of a loop
that makes an array, check or no check, and part 3 has its own question for sums of integers.

Nanoseconds to call the function above, best of 40:

| Elements | Before | After | |
|---|--:|--:|--:|
| 1 | 2.3 | 2.8 | 1.23x |
| 2 | 2.9 | 3.1 | 1.08x |
| 4 | 3.9 | 3.2 | 0.80x |
| 8 | 5.4 | 3.9 | 0.73x |
| 16 | 10.1 | 5.6 | 0.56x |
| 32 | 12.6 | 10.2 | 0.81x |
| 100 | 46.0 | 40.6 | 0.88x |
| 1,000 | 625 | 615 | 0.99x |

`matmul` takes 3% less, and is about level with Rust. No other benchmark changed. Few loops in `tests/programs`
and `bench` are such: `matmul`'s, `spectral_norm`'s `dot`, and a handful more.

### An index worked out from the loop's

```
for x in 0..width |0.0| |sum| sum + grid[y * width + x]
```

`y * width + x` only goes up as `x` does. So if the array has the first round's and the last's, it has all of
those between, and that's asked ahead along with whether they fit. It goes for any index that only goes up or
only down: `xs[r * 8 + 7]`, `xs[n - i - 1]`, `xs[i / 2]`. Not for `xs[i % 7]`, or `xs[ns[i]]`.

- **Only where it's checked in every round.** In `if i > 0 { sum + xs[i - 1] }` the first round's index isn't in
  the array, and nothing's wrong. Asking about it would always say no.
- **For integers too,** unlike another array's length above. LLVM can't tell that `y * width + x` goes up by one
  if the multiplication may stop the program, or if the check may.
- **A loop may be longer for it.** A round that reads 8 elements of two arrays is over the 60 instructions a
  loop made twice could have, and has the most to gain. Each such check allows 10 more, up to 240.

Nanoseconds to call each, before and after, best of 30: a row of a grid of `f64`s, the same of `i32`s with `^`, and
rounds of 4 over two arrays:

| Numbers | `f64`s | | `i32`s | | Rounds of 4 | |
|---|--:|--:|--:|--:|--:|--:|
| 1 | 2.2 | 2.1 | 3.5 | 2.3 | 0.6 | 0.6 |
| 4 | 3.9 | 3.8 | 5.3 | 4.1 | 1.8 | 1.8 |
| 8 | 5.0 | 4.6 | 6.7 | 4.0 | 3.3 | 3.3 |
| 16 | 19.4 | 7.1 | 9.1 | 4.5 | 6.3 | 6.4 |
| 32 | 26.9 | 12.5 | 10.3 | 5.5 | 12.9 | 8.0 |
| 100 | 56.5 | 38.3 | 13.2 | 11.3 | 46.3 | 24.5 |
| 1,000 | 602 | 578 | 99 | 51 | 406 | 251 |

Rounds of 8 of 128 `f32`s, with a running sum for each, went from 112 ns to about 15, as LLVM now does four at a time.
No benchmark has such a loop, so none changed: all 21 compile to the same code.

### Places in 64 bits

A place in an array is 64 bits, and `y * width + x` is 32. LLVM can't say that the place goes up by one with `x`, as for all it knows the 32 bits go round. So it works it out from the start in each round. But in the
loop with no checks all of it has been asked about, and fits. So there it's worked out in 64 bits from the index on, which gives the same number. (A `u64` stays one, as it can be more than an `i64` holds.)

Nanoseconds to call each, before and after, best of 100:

| Numbers | A row of `f64`s | | A column | | A row of `i32`s, `^` | |
|---|--:|--:|--:|--:|--:|--:|
| 16 | 4.9 | 3.0 | 4.8 | 3.2 | 3.8 | 3.6 |
| 100 | 30.4 | 24.0 | 31.5 | 24.6 | 8.4 | 7.2 |
| 1,000 | 483 | 464 | 487 | 474 | 26.3 | 25.6 |

No benchmark got quicker or slower.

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
condition on whether a number is even or odd (`x % 2` or `x & 1`, compared with 0 or 1), and only where
that's **a running value**: one that the innermost loop works out from what it was the round before, as
`s.n` is here. Which that will be is as good as a coin toss. Numbers in an array may well be all even, or
all odd, and part 3 does for sums of those.

### How it's built

- Each arm may have up to 8 instructions of arithmetic on numbers, and stop only where it overflows. One
  of them has a check: with none, LLVM does this by itself.
- A condition on a loop's index is left alone, and so is one on a value that only constants are added to.
  Those are even every other time or so, which is easily guessed.
- So is one on a function's own parameter, as what it's called with isn't known. `collatz` with its `if` in
  a function by itself gains nothing.
- An object is chosen a field at a time.
- `n / 2` rounds towards 0, so for a number below 0 it's more than a shift. Where it's only wanted if `n`
  is even, a shift does. That took `collatz` from 215 ms to 173. It needs to be known that `n` is even: if
  `n % 2 == 1` is false, `n` may be -1, as `-1 % 2` is.
- The choice is marked `unpredictable`, or LLVM may make a branch of it again.

### What it gave

`collatz` at the four places in memory, best of 5: 208 to 303 ms before, and 170 to 181 after. Rust takes
148. No other benchmark changed.

At first it was done for any number, and not only running values. A loop over 20,000 numbers in an array,
3,000 times, by what the numbers are:

| | Branch | Both arms, for any number | Now, with part 3 |
|---|--:|--:|--:|
| Each by itself, odd or even at random | 182 ms | 49 ms | 17 ms |
| All even | 25 ms | 49 ms | 17 ms |
| All odd | 28 ms | 51 ms | 18 ms |
| Each round needing the one before, at random | 179 ms | 76 ms | 181 ms |
| All even | 33 ms | 75 ms | 33 ms |
| Into a new array, at random | 192 ms | 49 ms | 16 ms |
| All even | 26 ms | 50 ms | 17 ms |

So it was up to 2.3 times slower for numbers that are nearly all one or the other, and now none is slower
than its branch. The price is in the one at random that part 3 can't do.

In the 361 other programs of `tests/programs` and `bench` than its own tests, only `collatz` has such an `if`.

### A sum that fits if its product does

Later, reading `collatz`'s assembly again found two questions in each round: whether `3 * n` fits, and whether 1
more does. The second always does. The most an `i64` holds isn't a multiple of 3, so `3 * n` is at least 1 below
it. LLVM didn't see that, and neither did this.

So a constant added to a product by a constant, or taken from it, isn't checked if the last multiple before either
end is at least as far from it as that (`stays_by_product`, in `mir/lower.rs`). That goes for all of a program, and not
only here: `2 * i + 1` and `4 * n + 3` fit wherever their products do. It changes 6 of 385 programs, and makes
none larger.

`collatz` at eight places in memory, 8 bytes apart, best of 17, in milliseconds. The first is at a cache line, where
its loop now starts:

| | 0 | 8 | 16 | 24 | 32 | 40 | 48 | 56 |
|---|--:|--:|--:|--:|--:|--:|--:|--:|
| Before | 230 | 214 | 216 | 215 | 215 | 220 | 213 | 256 |
| After | 151 | 198 | 196 | 154 | 157 | 162 | 162 | 180 |
| With the shift's flag | 145 | 154 | 156 | 148 | 148 | 141 | 144 | 141 |

Rust takes 169 to 177, at three.

The last row isn't done. On x86-64, the shift that halves `n` leaves whether it was odd in a flag, so nothing has
to be copied or tested for that. Neither Rust nor any LLVM code that was tried gives it, only a line of assembly.

## 3. How big the numbers were, after the fact

```
for x in xs |0| |sum| sum + x
for x in xs |0| |sum| if x > limit { sum + x } else { sum }
for x in xs { x * 3 + by }
```

Whether these overflow depends on what's in `xs`, which isn't known ahead of the loop. So the numbers
are looked at as the loop goes by, and the question is asked after. Nothing in the loop stops, so LLVM
can do several rounds at a time:

```
i = 0
while i < length {
  end = min(i + 1024, length);  was = <the running values>;  seen = 0
  for i in i..end { x = xs[i];  seen |= x ^ (x << 1);  sum = sum + x, wrapping }
  if <something may have overflowed, by `seen`> { go to the loop as it is now, from `was` }
}
```

The loop as it is now then goes on from where that block started. An overflow is reported just as it is
today, or there is none, as the question needn't be exact.

### The question

`x ^ (x << 1)` has a bit set wherever two bits of `x` next to each other differ. If the highest one set
is bit `p`, `x` is from -2^p to 2^p - 1. So what's in `seen`, read as a number, is at least as much as any
`x` was from 0, and at most twice that. If it's below 0, that says nothing, and the answer is no. That's
three instructions for each number, and there are vector ones for them at every width. (For unsigned
numbers it's `seen |= x`. With the other, one with its top bits all set would look small.)

From those sizes, that of each result is worked out, once, with arithmetic that says if it doesn't fit:

| | Is at most |
|---|---|
| An input | what's in `seen` for it |
| An input of up to 32 bits, made an `i64` and added | 2^32, so there's no need to look at it |
| A constant, or something from before the loop | its own size |
| `a + b`, `a - b` | the sum of their sizes |
| `a * b` | the product |
| `a / constant`, `a % constant` | that of `a`; the constant |
| A running value that's only added to, by at most `m` a round | its size when the block started, and `m * rounds` |

If all are within what their type holds, nothing overflowed. As a sum has at most 1,024 rounds before
it's asked again, an `i32` total of numbers below 1,000 is fine up to about 2,146,000,000.

An unsigned number's size is the number itself, and `a - b` of those isn't covered, as it's about which is
bigger.

### Room made ahead

Noting `x ^ (x << 1)` was over half of what a plain sum did. There's a cheaper way, if how far from 0 the
numbers may be is picked ahead of the block, as a power of two, `room`:

```
<ask whether everything fits, if no x is further from 0 than room>
sum = sum - room * rounds
for i in i..end { y = xs[i] + room;  seen |= y;  sum = sum + y, wrapping }
if seen isn't from 0 up to 2 * room { go to the loop as it is now, from `was` }
```

`y` is from 0 to just under `2 * room` if `x` is within the room, so no bit from there up is set. If it
isn't, one is: `y` is more, or it's below 0. That's two instructions for each number, and only one where the
sum can add `y` in place of `x`. What that adds too much is taken off ahead.

The room is about the most that everything fits with, going back from what each result may be: for a sum,
what's left up to the most there is, shared between the rounds. It needn't be exact, as whether everything
fits with it is asked too, and that question is now ahead. Finding it takes a few nanoseconds.

It isn't for unsigned numbers, which take one instruction already, nor where two numbers that are looked at
are multiplied. How to share the room between those isn't known: prices may be up to 1,000, and counts to 10.

### Two that are multiplied

These processors have no instruction for four products of 32 bits. Without knowing more, LLVM puts them
together from ten. But they have one for numbers from 0 up to 2^15 (`pmaddwd`), and one for two products of 64
bits, of numbers from 0 up to 2^32 (`pmuludq`). Most prices and counts are that small, and as the numbers
are looked at anyway, the loop finds out if they are:

```
for i in i..end { x = xs[i];  y = ys[i];  a |= x;  b |= y;  sum += (x & 32767) * (y & 32767) }
if a or b isn't from 0 to 32767 { go to the loop below, from `was` }
```

If they are, the `&`s did nothing. They're how LLVM comes to know. Noting is only an `or`, too, as one below
0 is too big anyway.

If one isn't, the loop that notes `x ^ (x << 1)` goes on from there, and never comes back to this one: if one
number is big, others are likely to be. For 64 bits that loop isn't quicker than one with its checks, so it's
the loop as it is now that goes on.

Whatever's multiplied has to be a number that's looked at, or one made 64 bits. `xs[i] * (ys[i] + 1)` isn't
done this way.

### Which loops

- Counted, innermost and light, as in part 1, tried after it: it asks once and not every 1,024 rounds.
- What's checked is made of numbers read from arrays, the index, constants and what's from before the loop.
- A running value is only added to, or has a bitwise operator applied, and what it is decides nothing
  else. If a round needs the one before, rounds can't be done together, and there's nothing to gain.
  (So not `collatz`, nor the checksum in `gfx`.) A running float also has to be added to in order.
- It may write a new array, at the loop's index. Going over a block again writes the same places. Only
  numbers, booleans and objects of those: anything counted would be counted twice. Not one that grows as it
  goes, as with a `where`. Nor objects where a check is of 64 bits, which was up to 10% slower.
- No other way to stop, and no `break`, but for `xs[i]` where `i` is the loop's own. That's asked ahead: `i`
  starts at 0 or more, and stays below the length. (Another index, such as `i - 1`, is for later. Part 1's
  question of the first and the last round would do for it. So is a range that doesn't start at 0.)
- A product of two `i64`s that aren't constants only if they're small. Nothing that divides by something
  that isn't a constant.
- Asked ahead: at least 32 rounds, or 128 for 64-bit numbers. Below that it's the loop as it is now.
- What it looks at is there in every round, and not only in some.

### What there is to gain

Loops written by hand in Rust, with its checks, with none, and in this way. Nanoseconds for a run over 100
numbers and over 20,000, best of 4, for `i32`:

| | Checked, 100 | None | This | Checked, 20,000 | None | This |
|---|--:|--:|--:|--:|--:|--:|
| `sum + x` | 38 | 9 | 14 | 5,238 | 887 | 1,923 |
| `sum + x` if it's over a limit | 97 | 13 | 24 | 76,466 | 1,955 | 3,464 |
| An array of `x + by` | 49 | 15 | 20 | 5,333 | 1,672 | 1,868 |
| An array of `x * 3 + by` | 62 | 18 | 22 | 11,866 | 2,448 | 2,718 |
| `x + by` if even, or else `x * 3 + 1` | 50 | 22 | 28 | 60,038 | 4,358 | 5,273 |
| `sum + x * y` | 62 | 22 | 37 | 12,096 | 4,782 | 7,681 |

For `i64`, where a vector holds half as many, 20,000 numbers:

| | Checked | None | This |
|---|--:|--:|--:|
| `sum + x` | 7,464 | 2,547 | 5,417 |
| `sum + x` if it's over a limit | 56,264 | 4,114 | 11,458 |
| An array of `x + by` | 5,579 | 3,366 | 3,850 |
| An array of `x * 3 + by` | 8,017 | 3,475 | 4,453 |
| `x + by` if even, or else `x * 3 + 1` | 60,175 | 6,156 | 11,413 |
| `sum + x * y` | 8,021 | 8,506 | 13,375 |

The last is why a product of two `i64`s is only done if they're small: these processors have no vector
instruction for others.

`ds` now takes 24, 299 and 40 ms for 5,000 runs of the first, second and fourth over 20,000 `i32`s, where
the checked Rust above comes to 26, 382 and 59. So there's as much to gain in it.

**What it costs.** With one big number in the first block, so that the answer is no, the runs over 20,000
took at most 10% longer. Over 100 numbers, which is all one block, they took 1.2 to 1.7 times as long for
`i32`, and up to 2.3 times for `i64`. A program whose numbers are all big, such as one that hashes, pays that
each time. At 100 numbers some `i64` loops were slower even where the answer was yes.

**How often.** In the 362 programs of `tests/programs` and `bench`, 113 innermost `for` loops are light and
have a check left, 63 of which are the second copy of one that part 1 made two of. Of the other 50, 16 have
a running integer and 21 make an array. Nearly all are in tests, and none is in a benchmark whose time it
would change. What's behind it is that these are the first loops anyone writes, and that it's where Rust
is 2.5 to 39 times quicker than `ds`, by the first table. It needs a benchmark of its own.

### What it gave

`totals`, a benchmark added for it, does three sums over 200,000 `i32`s, 500 times: all of them, those over a
limit, and prices by counts. It went from 310 ms to 61, where Rust takes 35, and 313 with its checks. No
other benchmark changed beyond noise, nor did how long programs take to compile.

Nanoseconds for a run in `ds`, with each limit in the middle of what's in the array:

| | Rounds | Before | After | After, if the answer is no |
|---|--:|--:|--:|--:|
| `i32`, `sum + x` | 32 | 10 | 6 | 14 |
| | 128 | 44 | 15 | 60 |
| | 5,000 | 1,366 | 500 | 1,457 |
| `i32`, if it's over a limit | 32 | 16 | 7 | 23 |
| | 128 | 62 | 20 | 91 |
| | 5,000 | 2,982 | 721 | 3,944 |
| `i64`, `sum + x` | 128 | 49 | 32 | 73 |
| | 5,000 | 1,365 | 946 | 1,556 |
| `i64`, if it's over a limit | 128 | 69 | 75 | 130 |
| | 5,000 | 3,190 | 3,124 | 3,715 |

So an `i64` sum with a condition gains nothing on numbers this few, where the processor learns which way
each goes. By hand it gained 5 times over 20,000 that it couldn't. A no costs up to twice the time for an
array of 1,024 or fewer, and up to a third more for 5,000.

About ten loops in the other programs of `tests/programs` have one, among them the checksums of a tar file.

Arrays made came after that. `prices`, a benchmark added for them, makes three new arrays of 5,000 `i32`s,
20,000 times. It went from 98 ms to 63, where Rust takes 38, and 246 with its checks. Nanoseconds for a run:

| | Rounds | Before | After | After, if the answer is no |
|---|--:|--:|--:|--:|
| `i32`, `x + by` | 32 | 17 | 8 | 27 |
| | 5,000 | 1,415 | 525 | 1,589 |
| `i32`, `x * 3 + by` | 32 | 27 | 9 | 31 |
| | 5,000 | 2,051 | 622 | 2,410 |
| `i32`, `x + s` over a limit, or else `x * 3` | 32 | 21 | 10 | 26 |
| | 5,000 | 3,605 | 1,044 | 3,204 |
| `i64`, `x + by` | 128 | 61 | 44 | |
| | 5,000 | 1,500 | 1,235 | |
| `i64`, `x * 3 + by` | 128 | 92 | 48 | 114 |
| | 5,000 | 2,198 | 1,322 | 2,527 |

### What it changes for odd or even

Part 2 made loops slower where numbers were nearly all odd or all even. Where each round is by itself, this
is quicker than either, and has no such case. So part 2 is now only for running values, as in `collatz`.

### What's left against Rust

Instructions for 8 numbers, all for any x86-64 processor:

| | Rust | At first | With room made ahead |
|---|--:|--:|--:|
| `sum + x` | 7 | 15 | 11 |
| `sum + x` if it's over a limit | 13 | 21 | 17 |
| `sum + x * y` | 23 | 39 | 19 |

Nanoseconds for a run, for sums that start from a constant (and from what the last came to, which has to be
waited for, in brackets):

| | Rounds | At first | With room made ahead |
|---|--:|--:|--:|
| `i32`, `sum + x` | 32 | 6 (6) | 8 (10) |
| | 128 | 15 (24) | 13 (17) |
| | 1,024 | 105 (103) | 91 (79) |
| | 5,000 | 567 (496) | 407 (381) |
| `i64`, `sum + x` | 128 | 24 (33) | 21 (25) |
| | 5,000 | 922 (972) | 758 (739) |

So sums of under about 64 numbers are a little slower. That took `prices` from 63 to 59 ms, and `totals` from
64 to 62, as over half of it is the last row of the first table. With products of small numbers, `totals`
takes 41, and `prices` 43. Rust takes 35 to 38 for either.

Those, in nanoseconds for a run, where numbers are small, and where some in the first block are below 0:

| | Rounds | Checked | Before | Small | Some below 0 |
|---|--:|--:|--:|--:|--:|
| `i32`, `sum + x * y` | 32 | 19 | 14 | 10 | 20 |
| | 128 | 78 | 43 | 20 | 64 |
| | 1,024 | 572 | 339 | 156 | 470 |
| | 5,000 | 2,719 | 1,693 | 805 | 1,792 |
| `i32`, an array of `x * y` | 1,024 | 438 | 387 | 177 | 453 |
| | 5,000 | 2,107 | 1,483 | 754 | 1,651 |
| `i64`, `sum + x * y` | 128 | 78 | 80 | 32 | 122 |
| | 1,024 | 558 | 576 | 224 | 897 |
| | 5,000 | 2,987 | 3,416 | 1,833 | 4,707 |
| `i64`, an array of `x * y` | 1,024 | 446 | 436 | 217 | 748 |
| | 5,000 | 2,027 | 2,033 | 1,326 | 3,019 |

For `i64`, more than the first block is slower if one is below 0: a loop that's gone on with from the middle
has its index checks back, as LLVM no longer knows that they hold.

A Rust loop of `sum + x * y`, with no checks, takes 177 picoseconds for a number, and this way 130 with them,
both in C and with all in the nearest cache. Rust can't know that the numbers are small.

Rust's loop isn't the quickest there is, either. By hand, one of 32 numbers a round took 27 picoseconds for a
number, where Rust's took 42, if they were all in the nearest cache. With AVX2, which not every processor
has, it took 24, and with room made ahead, so with its checks, 37.

## Steps

1. **Counters** (built): the loop made twice, and the question ahead, for counters alone.
2. **Sums of the index** (built), and small functions called with it. That's `spectral_norm`.
3. **Odd or even** (built), as above. That's `collatz`.
4. **How big the numbers were** (built), for sums, with or without a condition. With a benchmark for it,
   `totals`. Products of two `i32` inputs came with it, as did rounds that aren't a sum, such as
   `a ^ (x * 3)`.
5. **The same for arrays made** (built). With a benchmark, `prices`.
6. **Odd or even only for running values** (built).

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

- Another array's length (`two_arrays*.ds`, and a table): 90 random programs did the same in 12,600 runs, 3,900 of
  them stopping, with arrays a little longer or shorter than each other. Each question left out, or a check
  dropped that wasn't asked about, makes one of the programs here do something else.
- An index worked out from the loop's (`index_rounds*.ds`, and a table): 40 random programs did the same in 9,600 runs,
  5,183 of them stopping, with arrays about as long as the loops go. With the question about either end left out, all 8
  tried did something else.
- `if`s on odd or even (`odd_or_even*.ds`, and a table in `mir/tests.rs`): 60 random programs did the same
  in 11,520 runs, 2,482 of them stopping. With all but the first overflow let pass, all 8 tried did
  something else, and with `n % 2 == 1` taken to say that others are even, 1 of 8 did. Once it was only for
  running values, 50 more did the same in 9,600 runs, and the programs here caught both of those.
- A sum that fits if its product does (`products_and_more*.ds`): a test in `mir/tests.rs` tries constants from -20 to
  20, products by up to 20, and every `i8` and `u8`. The second check has to be there exactly where it can fail.
  With the rule wrong in any of four ways, it fails.
- Sums (`totals*.ds`, and a table): 40 random programs of every kind of integer did the same in 7,680 runs,
  2,092 of them stopping, with arrays of up to 2,500 numbers, some with a few near the ends of what the type
  holds. With the last question left out, or only the last number looked at, all 6 tried did something
  else. With no question of a second array's length, 1 of 6 did.
- Products (`products*.ds`, and a table): 60 random programs did the same in 11,520 runs, 5,487 of them
  stopping, with numbers at 2^15 and 2^32 and next to them. With either question of how small they are left out, or a
  bit too many cut off, `products.ds` did something else, as did 8 of 9 random ones.
- Room made ahead (`totals_room.ds`, and a table): 54 random programs did the same in 10,368 runs, 2,223 of them
  stopping, with many numbers at a power of two or next to one. With either question after a block left out,
  or a sum that's taken from corrected the wrong way, some did something else, and so did a program here.
- Arrays made (`arrays_made*.ds`, and the same table): 45 random programs did the same in 8,640 runs, 1,345 of
  them stopping. With the questions of what fits left out, or only the last number looked at, 3 of 4 did
  something else. `arrays_made_counted.ds` is for elements with a string in them that the loop doesn't read:
  taken for numbers alone, they were never freed.

## Considered, and not chosen

- **A flag for each operation, looked at after the loop.** It's exact, and needs no reasoning about sizes.
  But the flags cost more than what they're for: over 20,000 numbers, `sum + x * y` took 33,383 ns, against
  12,096 checked, and an array of `i64` `x * 3 + by` 14,954 against 8,017. In `spectral_norm`'s loop it was
  slower too, 245 ms against 170. A sum would gain nothing that way, as whether one step overflows
  depends on the one before, and so it's one round at a time.
- **Going over the whole loop before asking**, and not 1,024 rounds. A no would then cost all of it, and a
  long sum would nearly always get one.
- **Solving for the values that fit**, so that `3 * n + 1` is one comparison of `n`. It took 155 to
  168 ms at the four places, where the plain flags took 171 to 183. That's more to get right for
  little.
- **Both arms for every small `if`.** See the table above.
