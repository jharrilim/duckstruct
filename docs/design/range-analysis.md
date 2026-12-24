# What integers can be, and what that's good for

Status: `ranges`, recursion that adds up, and passing a loop's total to its calls are built. Checks ahead of loops aren't:
[cheaper-checks.md](cheaper-checks.md) has their design.

A Duckstruct program stops at an integer overflow, where a released Rust one goes on with the
wrong number. `runt bench` puts a price on that: against Rust with the same checks, the programs in
it take about as long as Rust's, and against Rust without them, `fib`, `collatz` and `spectral_norm`
took 1.3 to 2.5 times as long. This is about getting some of that back with every check still made.

## What checks cost

Each program built with no overflow checks, no index checks, and neither, against the same with
both (best of 7 runs, in milliseconds):

| | Checked | No overflow checks | No index checks | Neither | Rust, unchecked |
|---|--:|--:|--:|--:|--:|
| `fib` | 498 | 236 | 441 | 236 | 199 |
| `collatz` | 299 | 149 | 301 | 147 | 148 |
| `nqueens` | 216 | 180 | 213 | 178 | 171 |
| `spectral_norm` | 123 | 97 | 124 | 96 | 97 |
| `matmul`, `levenshtein`, `nbody`, `map_*` | | no real difference | | | |

Index checks cost nothing that can be measured: LLVM takes out most, and the processor guesses the
rest. Nor does the jump after an addition, by itself. An overflow check is dear where it stops
LLVM from doing something else:

- **`fib`**: turning the last call into a loop, as the additions after it are checked.
- **`spectral_norm`**: working out two steps of the loop at a time.
- **`collatz`**: working out both arms of an `if` and choosing one, with no branch to guess wrong,
  as one of them may stop the program.

## Leaving out checks that can't fail isn't enough

The first idea was to find each integer's range from the program, and leave out the checks it shows
can't fail: `n - 1` where `n < 2` was false. It was built, and it gained nothing: over 18
programs, no check went that LLVM hadn't taken out by itself, among them those of a random number
generator's `(seed * k + c) % m` in a loop. The checks that cost something are of sums that really
might overflow (`3 * n + 1`, `i + j`), which no range can rule out. So that isn't kept.

What ranges are good for is showing that a change LLVM doesn't dare make is safe.

## Recursion that adds up, as a loop

```
f fib(n: i32): i64 = if n < 2 { n as i64 } else { fib(n - 1) + fib(n - 2) }
f count(t: Tree): i32 = match t {
  Tree::Leaf => 1,
  Tree::Node { left, right } => 1 + count(left) + count(right),
}
```

The last call isn't the last thing done, so it can't just be a jump to the start. But what's added
to its result can be added to a total instead, and the function started again with the call's
arguments (`mir/recursion.rs`). With nothing in the language that changes a variable, recursion like
this is an ordinary way to write a count, so it's worth doing well.

It adds in another order. The program must still stop just when it did, and with mixed signs it
wouldn't: in an `i8`, `100 + (100 + -100)` is fine, and `(100 + 100) + -100` overflows. If nothing
added is below 0, though, sums only grow: if the whole fits so does every part of it, and if it
doesn't, both orders overflow. So:

- **What's added must be at least 0, and so must what the call gives.** `mir/ranges.rs` finds that.
  The first call can be with anything (`fib(-7)` is -7), so what a call gives is worked out for
  the calls the function makes of itself: `fib(n - 1)` and `fib(n - 2)` are only come to with `n`
  at least 2, so they're of 0 or more, and `fib` of those gives 0 or more.
- **A total that overflows makes the call before saying so.** The call might have printed
  something, failed in another way, or never ended, before the program got to the addition.

- **The additions must all be at one place in the program.** A total can overflow during another call
  than the sum did. If those calls were on different lines, the program would stop with the right
  message and the wrong line. So a function that recurses from two lines, or adds twice to what
  a call gives, is left as it is.

A loop doesn't use up the stack: counting down from 50 million used to crash. The other
difference that shows is in a release build's backtrace, which has one line for the calls that are
now one. A build with `--dev` isn't optimized and has them all.

It's done before reference counting, which then sees a loop. Parameters always passed on
unchanged stay the function's, so they're still only borrowed.

Best of 7 runs, taking turns:

| | Before | Now | Rust, unchecked |
|---|--:|--:|--:|
| `fib` | 504 ms | 252 ms | 204 ms |
| `binary_trees` | 299 ms | 189 ms | 282 ms |

Only sums are done. A product would need everything to be at least 1, as a 0 makes a product that
overflowed on the way fit after all.

## A loop's total, passed to the calls it adds up

`recursion.rs` is for a last call. In `nqueens` the calls are in a loop, `count + place(...)` for each
free square, and its count had to be kept across every one of them. Rust's 10% lead there was that, the check
after each addition, and the register our frame pointers take: one more value than there were registers for.

What can be done instead is to give the call the count so far, and have it give back that with its own
added (`mir/totals.rs`). Then there's nothing to keep, or to add and check after it, only where a
solution is found. Whether it still stops just when it did takes more than for a last call:

- **Nothing added is below 0**, as before, and **the additions are all at one place**.
- **Nothing that's added is thrown away.** A call that adds up 100 and then gives 0 is fine by itself, but
  would be too much on top of 100 from its caller. So after an addition no total from before it may be read,
  and none may start again.
- **Nothing else in the function acts, or stops the program**, as the overflow is found during a call and
  not after it. Here `ranges.rs` was needed again: `~free + 1` can't overflow where `free` isn't 0.

One difference can be told. If a total is sure to be too much, and a call after that would never have
ended, the program now says that it overflows. A backtrace also shows the calls it was in when the total
became too much, where it used to be back in an earlier one.

Best of 13 runs, taking turns:

| `nqueens`, 14 | |
|---|--:|
| Before | 268 ms |
| Now | 233 ms |
| Rust | 244 ms |
| Rust, checked | 260 ms |

It's only for calls in a loop. `fib` written that way took 312 ms, and 278 as it is. No program in
`tests/programs` had one but those written for it: folders, trees with a list of branches, and searches
are what do.

### What's left in `nqueens`

A third of its calls find that there's nowhere to go. They save six registers first, and so do Rust's.
Two more changes together got it to 223 ms:

- asking whether there's anything to do before the call and not in it, and
- `free & (free - 1)` to take a bit out, in place of `free ^ bit`, as `bit` then isn't kept across the call.

Once the total was passed, neither was any good without the other: 242 ms with only the first, and 233 with
only the second. The first makes programs larger, and gave `binary_trees` nothing when tried in C, so they aren't done.

## How ranges are found

For each integer, the least and the most it can be; for an object, that for each field, as a loop's
state often is one. Conditions narrow them in the blocks only run under them. Values start as
nothing and grow until going round the function changes none; one still growing after three rounds is
taken to its type's end, and two more rounds then bring it back to what conditions allow. It's
only asked about functions that recurse as above, so other programs take no longer to compile.

## Next: one check ahead of a loop

Whether a `for` can overflow can often be asked once, before it starts. That was measured again, and is
now designed in [cheaper-checks.md](cheaper-checks.md).

## Considered, and not done

- **`collatz` without its branch.** In C, no way of writing it that was tried came near the unchecked
  time. Changing the LLVM code `ds` makes did get most of the way, so
  [cheaper-checks.md](cheaper-checks.md) has it as a later step.
- **Aligning loops to 32 or 64 bytes.** One build of `collatz` can take 210 ms and
  another 300 with the same instructions in its loop. Aligning loops didn't change that, or make
  any of the nine programs tried reliably faster. What does cause it hasn't been found. (Later, with other
  changes made since, aligning them did help `fib` and `matmul`, and it's done: see `align_loops`.)
