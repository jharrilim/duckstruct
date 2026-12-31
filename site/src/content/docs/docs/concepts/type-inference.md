---
title: Type inference
description: How Duckstruct works out the type of every value and function in a program that has no annotations, and what an annotation adds.
---

A Duckstruct program needs no type annotations, apart from a struct's fields. The checker
gives every expression a type from what the expression is made of, and it checks a
function's body again at each call, with the types of that call's arguments.

## Where types come from

Types flow from the parts of an expression to the whole, and from a value to the name
it's given.

| Expression | Its type |
| --- | --- |
| A literal | The value itself (see below). |
| An operator | What that operator gives for its operands' types: `*` on two `i32`s is an `i32`, `>` is a `boolean`. |
| A field access | The type the value has for that field. |
| A call | What the function's body gives, checked with this call's arguments. |
| `if`/`else`, `match` | The branches' types joined: one type when they agree, a union when they don't. |
| An array | An array of its elements' types joined. |

Nothing is worked out from a function's callers taken together: each call is checked on
its own, as described below.

## A literal's type is its value

The type of `5` is `5`, not a number type, and an expression made of known values has a
known value too:

```duckstruct
let n = 5                      // 5
let total = n + 2              // 7
let text = "n is " + total     // "n is 7"
let pick = if total > 3 { "big" } else { n }
print(pick)                    // big: the condition is known, so `pick` is "big"
```

A value stays known through variables, fields, array elements and calls. What the
compiler does with that is the subject of
[compile-time evaluation](../compile-time-evaluation/). Where the checker can't tell which
value it will be, the value is lost and the type becomes the general one:

| Literal | Without its value |
| --- | --- |
| `5` | `i32` (`i64`, then `u64`, when it doesn't fit) |
| `2.5` | `f64` |
| `5u8`, `1.5f32` | The type its suffix names. |
| `"a"` | `string` |
| `true` | `boolean` |

That happens in these places:

```duckstruct
use random::{ int }

let roll = int(1, 7)                        // i32: a value from when the program runs
let a = roll + 5                            // i32: the 5 meets an i32, so it is one
let b = if roll > 3 { 5 } else { 7 }        // i32: either branch may run
let c = if roll > 3 { 5 } else { 2.5 }      // f64
let d = if roll > 3 { 5 } else { "five" }   // i32 | string
let e = for x in [roll, roll] |0| |sum| sum + x   // i32
```

- **An operator with an operand that isn't known.** A number without a suffix takes the
  number type of what it meets ([number types](../../core-types/#number-types)), so `5`
  is an `i32` beside `roll`.
- **Branches of a condition that isn't known.** Both values go, even when they're equal.
  Two number literals settle on one number type. Types that don't join make a union,
  which [unions and narrowing](../unions-and-narrowing/) covers.
- **A loop over elements that aren't known.** The accumulator has its starting value's
  general type. If that's some of an enum's variants and the body gives another, it's the
  enum.
- **A call that's left for when the program runs** (see recursion, below).

## Functions without annotations

An unannotated function has no one type. It's checked twice over:

**Where it's defined**, its body is checked once with each unannotated parameter unknown.
An operator on an unknown value gives what the operator always gives (`x * 2` is some
number). A field read or a method called on a parameter is recorded as something the
parameter must have: those are its [duck constraints](../duck-constraints/). Mistakes that
don't depend on the arguments are reported here, so `f g(x) { x + missing }` is an error
whether or not `g` is ever called.

**At each call**, the body is checked again with the arguments in place of the
parameters, values included:

```duckstruct
use random::{ int }

f double(x) { x * 2 }
f describe(n) { if n > 10 { "big" } else { n } }

let a = double(4)             // 8
let b = double(2.5)           // 5, a decimal
let c = double(int(1, 7))     // i32
let d = describe(3)           // 3
let e = describe(int(1, 7))   // string | i32
```

So one function takes any types its body works for, and each call is typed as precisely
as its arguments are. A call the body doesn't work for is an error, reported where the
body goes wrong:

```duckstruct fails
f double(x) { x * 2 }
print(double("four"))
```

```text
error[type::operand]: cannot multiply a `string` by a `number`
 --> main.ds:1:15
  |
1 | f double(x) { x * 2 }
  |               ^^^^^ `*` needs two numbers

error: could not compile `main.ds` due to 1 error
```

A function passed as an argument is followed the same way: with `f apply(g, x) { g(x) }`,
`apply(f(y) = y * 3, 4)` is `12`. A check is kept and stands for later calls of the same
function with the same types of arguments. The native backend compiles one copy of a
function for each combination of argument types: see
[how programs are compiled](../how-programs-are-compiled/).

## Return types

A function's result is its body's type, worked out for each call, so it needs no
declaration. The same function can give a value at one call and a union at another, as
`describe` does above: its two branches join only when the condition isn't known.

## Recursion and functions defined later

When every argument is a known value, a recursive call is followed like any other, to the
end: with `f fact(n) { if n <= 1 { 1 } else { n * fact(n - 1) } }`, `fact(5)` is `120`.
There are limits: a function is followed 64 calls deep, and one top-level statement
follows 20,000 calls in all. Past either, the call is left for when the program runs and
its value isn't known.

When an argument isn't known, or what decides whether the call is made isn't, following
the call would never end, so a call from inside the function is given a type without
checking the body again:

- the function's **declared result**, if it has one;
- otherwise a **settled guess**. Where the function is defined, its body is checked with
  the inner call unknown, then again with what that gave as the call's type, until the
  guess and the result agree. It gives up after four rounds, or when a guess causes an
  error that wasn't there without it.

```duckstruct
use random::{ int }

f count_up(n) = match n {
  0 => "done",
  _ => if n > 100 { n } else { count_up(n + 1) },
}

let a = count_up(int(1, 7))   // i32 | string
```

A function's body can call a function defined further down in the same block, so two
functions can call each other. The later one is checked ahead of its definition for the
call. Code that runs before a function's definition can't call it, and that's an error
(`type::used_before_definition`). A struct can be used anywhere in its block.

## What an annotation adds

Annotations don't turn inference off. They add checks, and they give the checker a type
where it would otherwise have none. [Type annotations](../../type-annotations/) has the
syntax and the full list of what's checked.

| Annotation | What changes |
| --- | --- |
| A parameter | The argument is checked at the call, and a misfit is reported there. In the body, a use the type doesn't allow is an error even if the function is never called. |
| A parameter with a number type | A literal without a suffix given for it becomes that type: with `x: f64`, a `5` is an `f64`. |
| A result | The body must give it. A recursive call gives it, and so does a call whose body gives a type that isn't known. |
| A `let` | The value is checked against it. The variable keeps the value's own type. |

A call still sees its own arguments: with `f inc(x: number) { x + 1 }`, `inc(4)` is `5`,
not just a `number`. And a number type changes what the body does:

```duckstruct
f half(x) = x / 2
f half_exact(x: f64) = x / 2

print(half(5))         // 2: integer division
print(half_exact(5))   // 2.5
```

## Generics

An unannotated function is already generic, since each call is checked with its own
types. [Type parameters](../../functions-and-traits/#generic-functions) are for annotated
code. In `f same<T>(a: T, b: T)`, `T` is taken from the arguments at each call and must
stand for one type, and a declared result written with type parameters is checked at each
call with those types in place. Inside the body, a parameter typed `T` is unknown, like
an unannotated one, or is its bound's trait.

A struct literal's type arguments come from its fields and are never written in an
expression: with `struct Pair<A, B> { first: A, second: B }`,
`Pair { first: 1, second: "a" }` is a `Pair<i32, string>`. One that nothing decides stays
open until it's joined with a value that knows it: `Option::None` beside an
`Option::Some(1)` is an `Option<i32>`.

## Where inference stops

**A function value chosen when the program runs must have one type.** A variable holding
one of two functions can be called when their types join: `f(x) = x + 1` and
`f(x) = x * 2` do, and one giving a number beside one giving a string don't.

**An empty array has no element type.** `[]` takes the element type of what it's joined
with or of what's pushed onto it.
