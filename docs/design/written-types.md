# Going by the types that are written

Status: steps 1 and 2 are built, of [the steps](#steps).

## Why

A call is checked by checking its function's body again with what the call gives it. That's how a function without types
works at all, and how a value is known through a call. But a function whose types are all written says what a call of it gives. Its
body is mostly checked again for nothing.

In the `git` package of `duckstruct-packages` (58,000 lines), 2,007 of the 2,134 named functions have all their types written.
Checking their bodies for calls makes about 79% of all the typed expressions that such checks do, which is also what fills the memory:

| `git`, `--dev`, after a comment changed | Time | Memory |
|---|--:|--:|
| Every call followed | 21 to 24 s | 4.4 GB |
| Going by the types that are written | 11 s | 1.7 GB |

## The rule

**A call of a function with all its types written goes by those types**, once the body is found to give what's written. That's checked
where the function is defined, always: called or not, in each profile, whatever is asked for.

```duckstruct
// All types written: checked once. A call gives an `i32`.
f share(total: i32, among: i32): i32 = total / among

// The result left off: checked again for each call, as every function is now.
f share(total: i32, among: i32) = total / among
```

Unless all that's given is known. Then the call is followed as it is now, so what can be worked out while compiling still is:

| Call | All types written | The result left off |
|---|---|---|
| `share(12, 4)` | `3`, while compiling | the same |
| `share(12, 0)` | an error while compiling | the same |
| `share(n, 0)`, `n` not known | stops the program when it runs | an error while compiling |

### What counts as written

- Each parameter's type and the result's. An `impl`'s `self` has its type written by the `impl`.
- A type that leaves something out doesn't count, wherever in it that is: `_`, `object`, and **`number`**, as it takes any number type
  and gives back the one it got. `f twice(x: number): number` stays as it is now.
- **A shape in the result doesn't count.** `{ x: i32 }` says what a value has at least, so `f same(p: { x: i32 }): { x: i32 } = p` may give back more, and
  natively that's another type. (One in a parameter is fine.)
- A function's type counts (`by: f(i32): i32`), if it leaves nothing out: what it's given, and what it gives. See [below](#functions-that-are-given).
- **It has to be the whole parameter.** A function inside another value (`{ by: f(i32): i32 }`, `[f(i32): i32]`), or one that's given a function
  (`f(f(i32): i32): i32`), isn't looked into there, so those calls are followed.
- Type parameters don't yet: see below.

### The body has to give what's written

Checking a definition has three outcomes, not two:

| The body | What happens |
|---|---|
| Gives what's written | Calls go by it |
| Gives something else | An error, there, as now |
| Can't be told | Its calls are followed, as now, and what each gives is checked against what's written |

The third isn't an error, as unknown fits anything, and it's its calls that find what's wrong (`result_fits`). If they went by the types, nothing would.
These three were let through and crashed when the rule was tried without this:

```duckstruct nocheck
f swap<A, B>(p: Pair<A, B>): Pair<B, A> = p
f pick<A, B>(a: A, b: B): A = b
f told(x: i32, by: f(i32)): string = by(x)   // what `by` gives isn't written
```

So "can't be told" is any part of the body's type that's unknown, if there's a value of it (`TyCheck::tells_all`). The error of a `Result::Ok<i32, _>` needn't
be known: it has none. In a generic function a type parameter is unknown in the body, so all of them are
followed for now. Checking those with each parameter as a type of its own (`Ty::Param`) would tell, also for one that's never called: `pick` isn't an error today
until something calls it. For `git` it'd gain nothing, so it's for later.

Nothing can tell what a struct's `by: f(i32)` gives, not even a call. So a function whose result that is, is an error where it's defined, since it's written to give
something. (Given to a `let` or a parameter with a type, it's still taken to fit. Natively that's refused when it's compiled, and in JavaScript it isn't.)

### What counts as known

All of it: each number, string and boolean in it, and each field and element. `has_value` isn't enough, as it's so for an array
of a known length with unknown elements. A variant without fields (`Option::None`) is all known. The limits on following calls stay. A function without
parameters is followed too, but once, as each call of it is the same.

### What the function needs has to be there

A function can call ones further down. Run too early, what those use may have no value yet:

```duckstruct fails
f twice(n: i32): i32 = more(n) * 2
print(twice(input.n))
let by = input.n
f more(n: i32): i32 = n + by
```

It's following `twice` that finds this. Going by its types, it was let through: JavaScript stopped with an error, and a native program used 0 for `by`.

And what's further down isn't known where it's used, nor is the function itself. So what's wrong with that isn't found at the definition, but by a call:

```duckstruct fails
f total(n: i32): i32 = if total > n { 1 } else { 2 }        // `total` is a function
f down(n: i32): i32 = if n > 1 { down("x") } else { n }     // what `down` is given isn't looked at yet
```

None of the 645 programs has either. So while a function is checked, it's noted (`Checking`):

- **What it needs** that has no definition yet: functions, and methods of the `impl` that it's in. A call goes by the types if all of those are defined by then, and
  what they need in turn. If it's in the body of another function, that one needs them as well.
- **Whether it's unsure:** something's used in it whose type isn't known (`TyCheck::uses_unknown`), such as a function without a definition as a value, or one
  that's being checked is given something that isn't sure to fit. Nor is a function sure that needs one that isn't. What never gives anything
  (`Result::Err(why)?`) has no type either, but needs none.

Otherwise the call is followed, and finds what it did.

### Functions further down

A function that calls one further down needs to know what that gives before it's been checked. So that was checked ahead (`call_ahead`), and
again when it was reached: a third of the check of `git`, once the rest of this was built. If all its types are written, a call of it goes by them right away (`gives_as_written_ahead`), and it's only checked where it's defined.
What calls it needs it, as above. So if it isn't sure to give what's written, calls of what calls it are followed.

It's still checked ahead where that may find something wrong with the call: an argument isn't sure to fit, one is a function, or all of them are known.

Nor is what's written always so: `f quit(n: i32): i32 = os::exit(n)` never gives anything, and is fine where a string is needed. So if there's something wrong with a definition that
went by such types, it's checked again with those functions checked ahead, before anything's said (`infer_body_with_ahead`).

### Functions that are given

```duckstruct nocheck
f over(n: i32, by: f(i32): i32): i32 = by(n) + 1
over(n, f(x) = x * 2.5)     // wrong for the `i32` that it's given
```

Following `over` is what finds that, and that what's given uses something too early, or waits. So in its place, **what's given is checked for the types that the
parameter says it's called with** (`given_do`). It's checked as any call is: once for the same types, and noting what it needs. If anything's wrong with it, or what it
gives isn't known or doesn't fit, `over` is followed as before, which says so. A parameter, which nothing can look into, is what its written type says.
For any other that can't be looked into, such as one that a call gives, `over` is followed.

A function that can be looked into counts as known: `over(3, f(x) = x * 2)` is still `7` while compiling.

### Functions that are stored

```duckstruct nocheck
struct Kept { by: f(i32): i32 }
Kept { by: f(x) = x * 2.5 }     // wrong for the `i32` that it's called with
```

A call of `k.by(n)` goes by the field's type, as nothing says which function that is. One that leaves out its parameters' types fits any,
so it's **checked where it's stored, for the types that are written there** (`stored_functions_do`, in `stored.rs`): in a struct's field, in a value with others in it
(`Option::Some(f(x) = ...)`, an array, a map) that's given to a parameter with a type, and in what a `let` or a function with a type gives. What's wrong in it is said there.

That it uses something which has no value yet isn't, as it's called later. And a function that's added to an array (`fs.push(f(x) = ...)`) is only checked if
the array's own type says what its functions take.

## How it's chosen

There's no new syntax: the types are the choice. A script without types has all that the checker can find out, and a large
program that writes its types builds quickly.

- **Not a word that turns it off for a function.** It'd be needed on hundreds of them to matter, and it takes a profiler to know which. The 10
  that cost most take the check from 17 s to 11, 50 to 9 s, and 200 to 7 s. Some of the worst are the standard library's.
- **Not a word that turns it on**, for now. Leaving the result off does that. Only a function that's to have its result written *and* be
  followed for some known values would need one, such as one of `tensor`'s for its shapes. It could go where `opaque` does, and be a name everywhere else.

### Folding more in a release build

(Step 3, which isn't built.) Following a body does two things: it finds types and mistakes, and it finds values, which are then written in place of the call. The second is an
optimization, so it can be asked for as one:

```toml
[profile.release]
fold = "full"     # "known" (the default): calls that are given only known values. "full": every call
```

`ds compile --fold` does it for one build, also of JavaScript. With it, a call of a function with its types written is followed as well, **for its value only**:

- **Its type stays what's written.** So a program that builds without it builds with it, and the other way around.
- **If the result comes to a known value**, and the call does nothing else, the value stands in its place: `label(n, true)` is `"short"` for
  `f label(x: i32, short: boolean): string = if short { "short" } else { "number " + x }`.
- **A mistake it meets is a warning**, as `share(n, 0)`: it's worth knowing before a release, but it may be in code that never runs.

It's off by default, as it costs all that this saves, and gave nothing that could be measured:

| `ds compile --incremental` of `git` | Every call followed | `"known"` |
|---|--:|--:|
| The program's code | 20.26 MB | 20.23 MB |
| `log`, `status`, `diff`, `blame`, `log -p`, `fsck` | | each within 1.5% |

The 23 benchmarks are the same byte for byte. The reason is that a function is compiled once for the kinds it's given, not for each call. What's worked out inside a
body for one call isn't used, unless it settles the whole result: `second("id,name", row)` splits its text each time it runs, followed or not. Natively,
LLVM does the rest by itself.

What would gain more is **a copy of a function for the values it's given**, with that work done. It belongs under this same setting, but needs a limit
([tensors.md](tensors.md) has 50 shapes that shouldn't make 50 copies of `matmul`), so it's a design of its own.

### What's bad about it

Nothing in the code says that writing a result changes how a function is checked. So the documentation has to, where
annotations are explained.

## What changes for programs

- **A result is as wide as it's written.** `f some(n: i32): Option<i32> = Option::Some(n)` gave an `Option::Some<i32>` before, and
  `match some(n) { Option::Some(v) => v }` was fine. It's an error, as `Option::None` isn't covered. In return, covering it
  isn't warned about any more ("unreachable `match` case"), and changing the body can't break who calls it.
- **A trait as the result is all that's known of it.** With `f same(a: Area): Area`, `same(Sq { r: n }).r` is an error, as an `Area` has no `r`.
- **Mistakes that depend on one known argument of several** are found when the program runs, as with `share(n, 0)`, or by a build with `fold = "full"`.
- **More may be worked out**, as less of what a statement may take (20,000 bodies) goes to calls that say nothing new.

None of the test programs, the examples or `git` needed a change.

What a program does is the same, but it may allocate a little more or less: fewer special versions of functions are made, and an array may be converted to what's
written once more. Of the 645 programs, 14 differ, by 6% of the bytes at most, and nearly all by less than 1%.

## How it's built

In `crates/tycheck/src/inference/written.rs`:

1. **The definition's check** (`infer_function`) notes the result of a function whose types are all written, if the body is sure to give it (`written_results`),
   and what it needs.
2. **Where a call's body would be checked** (`check_called_body`), it gives that instead.
3. **Such a call has no body to look into** (`TypedExpr::Unresolved`), like one that a function makes of itself. Giving it the definition's body looks right, but isn't:
   reading a field of what a call gives also teaches the call's body that it has that field (`propogate_object_field_constraint`), and it's then the
   definition that's taught. It refused 10 programs with "`f(V, i32): V` has no field `n`". Nor can what it gives be called (`one(2)`, with `let one = told(n)`).
4. **Whether a call does something** (`is_pure`) is as the definition does.
5. **Code generation doesn't change.** Natively a function is compiled for each combination of kinds it's given, and in JavaScript for number types, both apart from this.

`DS_FOLLOW_ALL=1` follows all calls, to compare with. What a program does should be the same.

### Steps

| | What | `git`'s check | Memory |
|---|---|--:|--:|
| | Every call followed | 17.7 s | 4.1 GB |
| 1 | The rule, for functions that aren't given functions, with the check of what the body gives. **Built** | 4.8 s | 1.1 GB |
| 2 | Functions that are given functions. **Built** | 2.8 s | 0.7 GB |
| 3 | `fold = "full"` | | |
| 4 | The documentation | | |

(Those are of the check alone, from trying it out, before what a function needs was looked at. Much of what step 2 seemed to give there was a recursion that was followed
where it may not go on, which was fixed by itself.)

After each of 1 to 3: every test, on both backends; the output of each program the same; random edits, where a message that isn't said any more has to
be of the kinds above; and the benchmarks.

Step 4 is `compile-time-evaluation.md` ("Calls are the important row"), `type-inference.md` ("Return types"), `type-annotations.md`,
and calls into modules in `modules-and-imports.md`. [modules.md](modules.md) has calls into modules checked through
their bodies, so that known values go through them. That stays for functions with a type left out, and where all that's given is known.

## What was compared

With step 1, against the same compiler with `DS_FOLLOW_ALL=1`. The same was done for step 2, with 6,500 random edits:

- **What's said.** 4,224 random edits of 320 test programs, 3,264 with mistakes, and 406 of projects with modules, 295 with mistakes. Where
  following every call finds a mistake, this does too, and the other way around. In 36, there were fewer messages after the first. The edits are made
  to be mean to this: names changed for those of functions, functions moved, and types left out. The 9,700 before those found three kinds of
  mistakes that were let through, which is where being unsure is from.
- **What programs do.** All 645 native test programs and 512 in JavaScript give what they should, and so do the 204 tests of `git` and `git/cli`.
- **Speed.** Each of the 23 benchmarks in `bench/duckstruct` compiles to the same program, byte for byte.
- **Small projects.** `ds check --json` of `examples/vector-db` takes 143 ms rather than 183, and of `examples/api-server` 82 rather than 95.

Tried out before that: step 2, for the table above, and the release builds of `git` with every call followed and not.

## Left for later

- **`"${x}"` above an `impl ToString` for `x`'s type**, run too early, has the same problem as a function further down, and had it before: what the
  `impl` uses may have no value yet.
- **What takes the time.** Nothing tells that a function is checked 1,152 times. `ds check` could list those that cost most, and say which would cost
  less with their result written.
- **Keeping checks between builds.** A body can't change what a call gives once its types are written. So a function whose code and whose used types are
  the same as in the build before needn't be checked again.
