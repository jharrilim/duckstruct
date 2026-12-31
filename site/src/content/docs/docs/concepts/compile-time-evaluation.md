---
title: Compile-time evaluation
description: How the Duckstruct type checker works out values while it checks a program, what it can and can't work out, and what the compiled code looks like as a result.
---

A value the compiler can work out is part of its type. The type of `"a"` is `"a"`, the
type of `1 + 2` is `3`, and the type of `"a b".split(" ")` is the array `["a", "b"]`. The
type checker works these out as it checks each expression, and the code generators write
the result in place of the code that computes it. There's no separate optimizing pass for
this and nothing to switch on: it's how checking works.

[Literal types](../../core-types/#literal-types) introduces the idea. This page covers how
far it goes, where it stops and what it costs.

## What it looks like

```duckstruct
f fact(n) { if n <= 1 { 1 } else { n * fact(n - 1) } }
let words = "the quick brown fox".split(" ")
let total = for w in words |0| |acc| acc + w.length()
print(fact(10))
print(words.join("-").to_uppercase())
print(if total > 15 { "long" } else { "short" })
```

`ds compile` turns that into this JavaScript, and nothing else:

```js
function fact(n) { return (() => { return n <= 1 ? 1 : (() => { return n * fact(n - 1); })(); })(); }
const words = ['the', 'quick', 'brown', 'fox'];
const total = 16;
console.log(3628800);
console.log('THE-QUICK-BROWN-FOX');
console.log('long');
```

The split, the loop, the ten calls of `fact`, the join and the comparison all happened
while compiling. None of the standard library is included, because nothing calls it any
more.

## What is worked out

| Code | When its value is known |
| --- | --- |
| Arithmetic, comparisons, `&&`, string `+`, `"${...}"` | Both sides, or every part, are known. |
| `if` and `match` | The condition or subject is known: the value is the chosen branch's. |
| A call to a function | The body, checked with this call's arguments, gives a known value. |
| `for` over an array or range | The elements are known: the body is checked once for each. |
| Indexing, `.field`, tuple parts | The array, object or struct was built from known values. |
| Built-in methods on strings, arrays and bytes | The receiver and arguments are known. |
| `x is T` | The type of `x` already answers it. |

Calls are the important row. A call is checked by checking the function's body again with
the types of that call's arguments, and those types carry their values. So `fact(10)`
needs no special rule: the checker goes through the body with `n` as `10`, meets
`fact(9)`, and so on down. The same goes for functions [from other
modules](../../modules-and-imports/#calls-into-modules), for trait methods on a struct
whose fields are known, and for the standard library methods that are written in
Duckstruct, such as `replace` and `sort`.

The methods from [`math`](../../reference/math/) that give the same answer on every
platform are worked out for known numbers: `floor`, `ceil`, `trunc`, `round`, `abs` and
`sqrt`. The ones that can differ in the last digit between platforms, such as `pow`, `exp`
and `sin`, always run in the program, so a program never mixes a number from the compiler
with one from the machine it runs on.

## Mistakes found early

Working with values means some failures that would stop a running program are compile
errors instead: dividing an integer by a known zero, arithmetic that overflows its type,
and an index known to be out of range.

```duckstruct fails
let scores = [70, 85, 90]
let last = scores.length()
print(scores[last])
```

```text
error[type::index]: index 3 is past the end of an array of 3 elements
 --> main.ds:3:14
  |
3 | print(scores[last])
  |              ^^^^ the last element is at 2
```

## When only part is known

Anything that comes from outside the program has a type without a value: what it reads
from a file, the network, its arguments or the environment, a random number, the time, or
the result of a C function. What's built on such a value is computed when the program
runs, and the known parts around it are still worked out:

```duckstruct
use random::{ int }
let roll = int(1, 6)
let width = 4 * 10
print((2 + 3) * roll)
print("id-" + 7 + "-" + roll)
print(if width > 30 { "wide" } else { "narrow " + roll })
print([roll, 1, 2].length())
let side = if roll > 3 { 5 } else { 5 }
print(side + 1)
```

```js
const roll = random$int(1, 6);
const width = 40;
console.log(Duckstruct.Lib.Values.fit(5 * roll, "i32"));
console.log(('id-7-') + roll);
console.log('wide');
console.log(3);
const side = roll > 3 ? 5 : 5;
console.log(Duckstruct.Lib.Values.fit(side + 1, "i32"));
```

The array's length is known though one element isn't. The last two lines show where a
value is lost: when an `if` can go either way, its type is the two branches' types joined,
and joining drops the values, even when they're equal.

## Code that does something

An expression is replaced by its value only if evaluating it does nothing else. A function
that prints still has to print:

```duckstruct
f loud() {
  print("called")
  3
}
print(loud() + 1)
print(if loud() == 3 { "three" } else { "other" })
```

```js
function loud() { return (() => { console.log('called'); return 3; })(); }
console.log(Duckstruct.Lib.Values.fit(loud() + 1, "i32"));
console.log((() => { loud() === 3; return 'three'; })());
```

The checker knows both results (`4` and `"three"`), and the second line uses that to pick
the branch, but the calls stay. Besides printing and other input and output, these are
never replaced: `await`, `sync`, `?`, `break`, a `with let` block, and a call to a C
function. Integer arithmetic whose result isn't known counts too, since it can overflow
and stop the program: a call that does some on its way to a known result stays a call.

## Limits

The checker can't run forever, so it gives up on working a value out in these cases. The
program still compiles and gives the same answer; the work is done when it runs.

| What | Limit |
| --- | --- |
| A `while` loop | Never worked out: it may not end. |
| A function calling itself with known arguments | 64 calls deep. |
| A function calling itself where it may not, as in an `if` whose condition isn't known | Not followed: nothing says when it stops. |
| Function bodies checked for one top-level statement | 20,000. |
| Loop bodies checked for one top-level statement | 4,096, one for each element. |
| A range with known ends | 64 numbers. A longer one is an array of unknown numbers. |
| `"ab".repeat(n)`, and results made of bytes | 4,096 bytes. |
| What's in a map | Not tracked. |

So with `f fib(n) { if n < 2 { n } else { fib(n - 1) + fib(n - 2) } }`, `fib(15)` is
written as `610`, and `fib(30)`, which would take over a million calls, is compiled as a
call. A fold over `0..64` becomes a number, and the same fold over `0..65` becomes a loop.
Nothing tells you which happened, other than the ways below.

## Seeing what the compiler knows

- Hovering over a name in an editor shows its value when it's a known number, boolean or
  short string: `total: i32 = 16` in the first example.
- `ds --eval` prints what an expression is worked out to: `ds --eval '"a b".split(" ")'`
  prints `['a', 'b']`.
- The JavaScript from `ds compile` shows what's left to run, as above.

## In native programs

The LLVM backend takes values from the checker the same way. A pure expression with a
known number, boolean, string or bytes value, or an array of one of those, becomes a
constant, so the instructions that would have computed it are never generated. A top-level
`let` that nothing reads any more, because each use was replaced, isn't built at all.

LLVM's own optimizer then runs on what's left, as much as the
[profile](../../cli/#profiles) asks for: fully in a release build, and as little as it can
in a dev build. What the checker worked out is the same in both, since it happens before
LLVM sees the program. This makes no promise about the instructions that are generated
for the code that's left: that is LLVM's work.

[Comparing Duckstruct binaries with
Rust](../../../blog/comparing-duckstruct-binaries-with-rust/) has measurements. With known
inputs, its three programs each compile to a single print, where LLVM working on the same
programs written in Rust folded the arithmetic but left splitting a string and a recursive
`fib` to run time. With inputs read at run time, nothing is worked out ahead, and the
comparison is of the generated code alone.

## What it costs

- **Compile time.** Checking a function's body for each call, and a loop's body for each
  element, is more work than checking each once. The limits above bound it, and checks
  are kept and reused for calls that are alike.
- **Only known inputs help.** A program that spends its time on data it reads does that
  work when it runs.
- **Tests and benchmarks with literal inputs.** Calling a function with literals checks
  what the compiler worked out, and times nothing. To exercise the code that runs, give
  it values the compiler can't know, with
  [`hidden`](../../reference/bench/#hidden) for one written in the program.
- **Struct values and maps aren't written out whole.** A known field read from a struct
  is replaced, but the struct itself is still built when the program runs.
