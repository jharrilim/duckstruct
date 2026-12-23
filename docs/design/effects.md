# What a function can do besides give a value

Status: steps 1 to 4 are built (`mir/effects.rs` and `mir/merge.rs`). Step 5 isn't. The counts here
are from a throwaway version of the analysis, made before it.

## Goal

For each function in a native release build, know whether calling it can do anything but give its
result: print, stop the program, read a clock. Work can then be left out, shared, or done in another
order where nobody could tell.

Nothing a program does changes, nor does anything a programmer writes: there's no `pure` to declare,
and no error for not being it.

## What there is already

`TyCheck::is_pure` (`tycheck/src/purity.rs`) answers a narrower question: may this expression be
replaced by the value the checker worked out for it? It's a yes or a no about one typed expression.
It says no to anything recursive, and to `n + 1` on integers, which may overflow. That's right for
what it's for, and it stays, for both backends.

It can't say *why* not, and that decides what's still allowed. A function that may overflow can be
called once rather than twice. One that prints can't.

## Five facts, not one

| Fact | The function may | For example |
|---|---|---|
| `acts` | change something outside it | `print`, writing a file, a socket, starting or awaiting a task, calling C |
| `reads` | give something else next time | a clock, `random`, a file, the current folder, the environment |
| `stops` | end the program | an overflow, an index out of range, a division by zero, `exit` |
| `endless` | never return | `while`, recursion |
| none: it's *quiet* | only give its result | |

Not counted as anything:

- **Using memory, or running out of it.** Nearly every function allocates. This is also why LLVM can't
  do this for us: to it, a function that allocates has an effect.
- **When a value is freed.** Files, sockets and databases are numbers that are closed by a call, so
  freeing memory never does anything a program can see.
- **Reading a top-level name that's set once,** as nearly all are, before what uses it. Setting one
  that can be set again (`ReplaceGlobal`) `acts`, and reading it `reads`.

A `for` over an array or a range ends. No attempt is made to show that a `while` or a recursion does.

## Finding them

On MIR, in `mir/effects.rs`, after `loop_recursion`:

1. **Each operation has its own facts.** `Terminator::Fail`, `FailWith`, `Abort` and `Exit` are
   `stops`. A loop that doesn't count up to a length is `endless`.
2. **A function has those of its operations, and of the functions it calls.** All start with none, and
   facts are added until going round the program adds no more. One that can come back to itself is
   `endless`.
3. **A call of a coroutine has them all,** as it starts a task.

This can be done exactly because MIR names the function of every call. There are no calls through a
pointer but to C, and each version of a function is for the kinds it's given, so passing `print` as an
argument makes another version from passing something quiet.

It's on MIR rather than typed expressions because the checks are there, as the branches they are, and
gone where they were found not to be needed. JavaScript gets nothing from it. (Dividing by a constant
had a check that only LLVM took out, so `n / 2` was one that `stops`. Lowering leaves it out now.)

### Every operation is listed

The match on operations must have no `_ =>` case, and nor must the one on `StrMethod`. The throwaway
version had one, giving no facts. `StrMethod` reads as methods of strings, but `chdir`, the clocks,
`random`'s bytes and the terminal are there too. So it had `time::monotonic` as quiet, and listed two
readings of a clock as calls to make one of. With every case written out, adding an operation without
saying what it does is a compile error.

Those that call C or a C runtime (`Net`, `Sqlite`, `Foreign`, `Channel`, `Thread`) have every fact.
`Crypto` and `Compress` can start so, and be told apart if something needs it.

## What each fact allows

| Change | Allowed if it isn't |
|---|---|
| Leave out a call whose result isn't used | `acts`, `stops`, `endless` |
| Make two calls with the same arguments one | `acts`, `reads` |
| Move a call out of a loop that might not run | `acts`, `reads`, `stops`, `endless` |
| Work out both sides of an `if` and choose | the same, and it has to be cheap |

### Two loops as one

```
let doubled = for x in xs { x * 2 }
for y in doubled |0| |acc| acc + y
```

The first loop, the maker, runs to its end before the second, the user, starts. As one loop, each
`y` is made as it's needed, and there's no array. That puts the user's first steps before the maker's
last ones, which can be told only if:

| The maker | with a user that | shows if they're merged |
|---|---|---|
| `acts` or `reads` | `acts` or `reads` | things happen in another order, or something else is read |
| `stops` | `acts` | what the user printed before the maker stopped |
| `endless` | `acts` | the same, before it hung |
| `acts` or `stops` | is `endless` | that it hangs without what the maker did |

Those are left as they are. If both only `stops`, which error is reported could change: the user might
overflow at its first element, where the maker would have failed at its third. That can be put right
as `loop_recursion` does. Where the user would stop, the rest of the maker is run first, and only then
does it stop. A user that leaves early with `break` does the same, unless its maker is quiet, and then
there's nothing to run. That matters, as arithmetic on integers `stops` nearly always.

What's between the two loops counts as the user's, but the rest of the maker can't be run from there,
nor from a function the user calls. So a maker that `acts`, `stops` or is `endless` isn't merged where
one of those `stops`.

Each way out of the user gets its own copy of the maker's loop, with the elements left unused. If those
copies would come to over 200 instructions, the loops are left as they are.

### Where the maker chooses

A maker with a `where` doesn't make an element each time round. (Nor does one written as a fold that
pushes: `|[]| |all| if x > 0 { all.push(x) } else { all }`.) The merged loop is the maker's, which has
the user's running values too. Where no element is made, they go round again as they were.

How many there are isn't known until it's done, which matters in two places:

- The user's index is a running value like the others, kept only if something reads it. After the loop
  it's the array's length, so `ys.length()` can be asked there. Asked for sooner, the array stays.
- A user that makes an array itself reserves room for as many. It's pushed to instead.

A maker that's left early with `break`, or pushes twice in a round, isn't merged.

The rest is as for the pieces of a `split` ([split-loops.md](split-loops.md)): nothing else reads the
array, the user reads one element each time round, in order, and it isn't run again for the same array.

## What it would give

Counted over the programs in `tests/programs`, `bench` and `examples` (all but two of the 365, which
gave errors as they were built for this), 5,556 versions of functions:

| | Functions |
|---|--:|
| Quiet | 44% |
| Only `stops` | 21% |
| Not `acts`, but `reads` or `endless` | 12% |
| `acts` | 22% |

So most functions can be reasoned about. There's much less to use it on, with versions of one function
counted once:

| | Places |
|---|--:|
| An array made by one loop and read by one other | 29, of which 9 are in tests' top levels |
| An array from a call, read by one loop | 53 |
| Calls equal to an earlier one | 63, 43 of them quiet and many of those a default argument |
| Calls whose result isn't used, that needn't be made | 4 |

Those are upper bounds. Some of the 53 can't be merged, as a sorted array has to be there whole. LLVM
does some of the last two itself, once small functions are inlined.

Written by hand as two loops and as one (best of 9 runs; the lowest and highest of three tries):

| | Two loops | One | Memory's pages touched |
|---|--:|--:|--:|
| 40 times, a million `f64`s multiplied and added up | 55 to 63 ms | 29 to 32 ms | 5,900 to 2,000 |
| The same, choosing some with `where` | 71 to 81 ms | 63 to 74 ms | 5,900 to 2,000 |
| 10 times, 300,000 strings made and measured | 84 to 95 ms | 81 to 90 ms | 9,700 to 4,200 |

Simple arithmetic takes about half as long, and work on strings hardly changes. Memory falls each time.

**No benchmark had two such loops in one function.** `nbody` and `matmul` each read an array that a
call gives, both outside the loops where their time goes. So merging doesn't move the comparison with
Rust on those. `pipeline` was added for programs that go through data in steps.

## What it gave

`bench/duckstruct/pipeline.ds` corrects half a million readings, chooses some, converts them and adds
them up, a loop for each, a hundred times. It was written before the pass was. Of its three arrays, two
aren't made now. The third is from a `where`.

| | Before | After |
|---|--:|--:|
| `pipeline` | 275 ms | 137 ms |
| Against the same steps in Rust, an array for each | 2.07x | 1.03x |

Every other benchmark takes as long as it did, and so does compiling. Of the programs in
`tests/programs`, 18 allocate less, by a few arrays each, and none more.

Step 4 then merged all three. This is on another, slower machine, so it's only to be compared with
itself:

| | Step 3 | Step 4 |
|---|--:|--:|
| `pipeline` | 208 ms | 136 ms |
| Memory | 6 MB | 4 MB |

In a full run there it took 139 ms, against 206 ms for the same steps in Rust and 118 ms for Rust's
iterators.

Few programs have loops for step 4. Of those here, besides `pipeline` and the tests written for it, one
makes an array fewer (`folds_pushing_arrays`). There are only 27 loops with a `where` on one line in all
of `tests/programs`. The loops found above that push are mostly ones lowering writes to turn an array's
numbers into another type (`bytes.to_array()`, read as numbers). Those aren't merged as makers yet.

## Steps

1. **The facts** (built): `mir/effects.rs`. Small, and nothing changes by itself.
2. **A benchmark of the kind it's for** (built): numbers read, chosen, changed and added up in
   separate loops, against Rust's iterators, which merge them.
3. **Two loops in one function** (built), where the maker makes one for each. To stop here if the
   benchmark from step 2 didn't gain a quarter or more: it gained half.
4. **Makers with a `where`** (built), and users that stop or `break`, with the rest of the maker run
   first.
5. **Arrays from a call**, by bringing in the loop of a function that's little else. That's where most
   of the places are, and the most work.

Equal and unused calls are left out until some program is shown to gain from it.

Step 1 isn't worth building without step 3: a fact nothing uses gains nothing, as ranges showed
([range-analysis.md](range-analysis.md)).

## Tests

- `mir/tests.rs` has a table of functions and their facts, and one of pairs of loops and whether
  they're merged.
- `tests/programs/merged_loops*.ds` run on both backends. Four stop partway, for the order of what's
  printed and which error it is. Those that depend on a rule, or on the rest of the maker being run,
  fail without it.
- Random programs of up to five loops, that print, stop, leave early or don't end, were run by the
  compiler before and after each step, with six inputs each: 840 for step 3 and 345 for step 4 as it
  is. All did the same, and step 4's left nothing in memory. With the rules taken out, 12 of 90 did
  something else, and with the rest of the maker not run, 3 of 70. (The script isn't in the
  repository.)

## Considered, and not chosen

- **Making `is_pure` say why.** It works on typed expressions, before the checks exist and before
  functions have versions, and it follows calls by looking at the body again for each. It would need
  the loops found again in MIR anyway.
- **Telling LLVM.** Its `memory(none)` is for functions that don't touch memory at all, and it already
  finds those itself.
- **Letting which error is reported change.** Rust says that of some overflows. A Duckstruct program
  stops at the first thing that goes wrong, and an optimized build shouldn't say otherwise.
- **`pure` in the language.** Nothing here needs it, and functions would have to be marked all the way
  down to be any use.
