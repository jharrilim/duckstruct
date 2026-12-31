# Going by the types that are written

Status: designed, and tried out in a copy of the compiler. Not built yet.

## Why

A call is checked by checking its function's body again with what the call gives it. That's how a function without types
works at all, and how a value is known through a call. But a function whose types are all written says what a call of it gives. Its
body is mostly checked again for nothing.

In the `git` package of `duckstruct-packages` (58,000 lines), 2,007 of the 2,134 named functions have all their types written.
Checking their bodies for calls makes about 79% of all the typed expressions that such checks do, which is also what fills the memory:

| Checking `git`'s program | Time | Memory |
|---|--:|--:|
| Now | 17.7 s | 4.1 GB |
| Going by the types that are written | 2.8 s | 0.7 GB |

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
- A function's type counts (`by: f(i32): i32`), if it leaves nothing out. A function given for it is checked against it, as now.
- Type parameters don't yet: see below.

### The body has to give what's written

Checking a definition has three outcomes, not two:

| The body | What happens |
|---|---|
| Gives what's written | Calls go by it |
| Gives something else | An error, there, as now |
| Can't be told | Its calls are followed, as now, and what each gives is checked against what's written |

The third is let through now, as unknown fits anything, and it's its calls that find what's wrong. If they went by the types, nothing would. (What a call gives is
only checked for generic functions and those with a parameter's type left out: `result_fits`. It has to be for all of the third kind.) These three are refused now,
and were let through and crashed when the rule was tried without this:

```duckstruct nocheck
f swap<A, B>(p: Pair<A, B>): Pair<B, A> = p
f pick<A, B>(a: A, b: B): A = b
f told(x: i32, by: f(i32)): string = by(x)   // what `by` gives isn't written
```

So "can't be told" is any part of the body's type that's unknown (`Ty::has_unknown`). In a generic function a type parameter is unknown in the body, so all of them are
followed for now. Checking those with each parameter as a type of its own (`Ty::Param`) would tell, also for one that's never called: `pick` isn't an error today
until something calls it. For `git` it'd gain nothing, so it's for later.

### What counts as known

All of it: each number, string and boolean in it, and each field and element. `has_value` isn't enough, as it's so for an array
of a known length with unknown elements. The limits on following calls stay. A function without parameters is followed too, but once, as each call of
it is the same.

## How it's chosen

There's no new syntax: the types are the choice. A script without types has all that the checker can find out, and a large
program that writes its types builds quickly.

- **Not a word that turns it off for a function.** It'd be needed on hundreds of them to matter, and it takes a profiler to know which. The 10
  that cost most take the check from 17 s to 11, 50 to 9 s, and 200 to 7 s. Some of the worst are the standard library's.
- **Not a word that turns it on**, for now. Leaving the result off does that. Only a function that's to have its result written *and* be
  followed for some known values would need one, such as one of `tensor`'s for its shapes. It could go where `opaque` does, and be a name everywhere else.

### Folding more in a release build

Following a body does two things: it finds types and mistakes, and it finds values, which are then written in place of the call. The second is an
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

- **A result is as wide as it's written.** `f some(n: i32): Option<i32> = Option::Some(n)` gives an `Option::Some<i32>` now, and
  `match some(n) { Option::Some(v) => v }` is fine. It'd be an error, as `Option::None` isn't covered. In return, covering it
  isn't warned about any more ("unreachable `match` case"), and changing the body can't break who calls it.
- **A trait as the result is all that's known of it.** With `f same(a: Area): Area`, `same(Sq { r: n }).r` is an error, as an `Area` has no `r`.
- **Mistakes that depend on one known argument of several** are found when the program runs, as with `share(n, 0)`, or by a build with `fold = "full"`.

None of the test programs, the examples or `git` needed a change.

## How it's built

1. **Where a call's body would be checked** (`check_called_body`), a function with all its types written gives its declared result instead. That's in
   `declared_ret_types`: it's what a call that a function makes of itself goes by now. The definition's check notes which are confirmed.
2. **Such a call has no body to look into** (`TypedExpr::Unresolved`, as those have). Giving it the definition's body looks right, but isn't: reading a
   field of what a call gives also teaches the call's body that it has that field (`propogate_object_field_constraint`), and it's then the
   definition that's taught. It refused 10 programs with "`f(V, i32): V` has no field `n`".
3. **Whether a call does something** (`is_pure`) is looked up in its body, so without one it's taken to. That's safe, but a call whose result nothing
   uses stays in the program. The definition should be asked instead.
4. **Code generation doesn't change.** Natively a function is compiled for each combination of kinds it's given, and in JavaScript for number types, both apart from this.

`DS_FOLLOW_ALL=1` follows all calls as now, to compare with while it's being built.

### Steps

| | What | `git`'s check | Memory |
|---|---|--:|--:|
| | Now | 17.7 s | 4.1 GB |
| 1 | The rule, for functions that aren't given functions, with the check of what the body gives | 4.8 s | 1.1 GB |
| 2 | Functions that are given functions | 2.8 s | 0.7 GB |
| 3 | `fold = "full"` | | |
| 4 | The documentation | | |

After each of 1 to 3: every test, on both backends; the output of each program the same; random edits, where a message that isn't said any more has to
be of the kinds above; and the benchmarks.

Step 4 is `compile-time-evaluation.md` ("Calls are the important row"), `type-inference.md` ("Return types"), `type-annotations.md`,
and calls into modules in `modules-and-imports.md`. [modules.md](modules.md) has calls into modules checked through
their bodies, so that known values go through them. That stays for functions with a type left out, and where all that's given is known.

## What was tried

Steps 1 and 2, in a copy of the compiler from before #337 that has the changes of #340, against the same copy without them:

- **`git`, `--dev`, after a comment changed:** 9.7 to 9.9 s rather than 25.4, and 1.4 GB rather than 4.8.
- **Small projects:** `ds check --json` of `examples/vector-db` takes 143 ms rather than 197, and of `examples/api-server` 85 rather than 102.
- **Tests:** the checker's 429 and the error messages' pass, and so do all 204 of `git` and `git/cli`.
- **Programs:** the 512 in JavaScript and 323 of the 645 that run natively give what they did.
- **Speed:** each of the 23 benchmarks in `bench/duckstruct` compiles to the same program, byte for byte.

The small projects, the 204 tests, the benchmarks and the release builds were tried before the check of what a body gives was in it.
With that, fewer functions go by their types.

Not tried: `fold = "full"`, mistakes made at random, what an editor shows, and the examples in the documentation.

## A bug to fix first

`struct S { by: f(i32) }` with `f a(s: S, x: i32): string = s.by(x)` is let through today and crashes, as nothing says that what a field's function gives isn't
known. It's the third outcome above, with nothing at the call to find it.

## Left for later

- **What takes the time.** Nothing tells that a function is checked 1,152 times. `ds check` could list those that cost most, and say which would cost
  less with their result written.
- **Keeping checks between builds.** A body can't change what a call gives once its types are written. So a function whose code and whose used types are
  the same as in the build before needn't be checked again.
