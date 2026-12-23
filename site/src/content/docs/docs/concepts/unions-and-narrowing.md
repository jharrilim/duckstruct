---
title: Unions and narrowing
description: How Duckstruct types a value that may be one of several types, and how a type test tells each branch which of them it has.
---

Sometimes the compiler can't say which type a value has, only which types it could have.
That value's type is a *union*, written `number | string`, and its possible types are the
union's *members*. A type test (`is`, or a `match` case) splits the members between
branches, so each branch works with a value whose type it knows. That is *narrowing*.

The syntax is in [Type Annotations](../../type-annotations/#union-types). This page is
about what the checker does with a union, and what a union is in a running program.

## Where unions come from

```duckstruct
use random

let n = random::int(0, 9)
let v = if n > 5 { n } else { "low" }    // an i32 | string
let g = if 3 > 1 { 5 } else { "five" }   // 5: only the first branch can run
let items = [n, "two", true]             // an [i32 | string | boolean]
print(v)
print(g + 1)
```

- **Branches of different types.** An `if` or `match` whose branches give different types
  gives their union, but only when the condition isn't known until the program runs. `g`
  above is no union: the checker [knows the condition](../compile-time-evaluation/) and
  takes the one branch. An `if` with no `else` gives its branch's type or no value.
- **Mixed arrays.** The elements of an array of different kinds are a union.
- **Annotations.** A parameter, field or return type written `number | string`.
- **Enums.** An [enum](../../core-types/#enums) is a union with a name: each variant is a
  struct, and `Shape` stands for any of them. `Option` and `Result` are enums, so a
  function that may fail returns a union of an `Ok` and an `Err`.
- **Data from outside.** There is no "any" type for it. `json::parse` gives a `Json`, an
  enum with a variant for each kind of JSON value, and you `match` on it.

## Which members a union keeps

Before making a union, the checker tries to *join* the types into one. Only types that
don't join stay as separate members.

| Branches give | Type |
| --- | --- |
| `1` and `2` | a number: a member never keeps its value |
| `"a"` and `"b"` | `string` |
| `[1]` and `["a"]` | `[i32 \| string]`: one array, of a union of the elements |
| `(1, "a")` and `("a", 1)` | `(i32, string) \| (string, i32)` |
| a `u8` and `1.5` | `u8 \| f64` |
| `Option::Some { value: n }` and `Option::None` | `Option<i32>` |

So a union is never `1 | 2`.
[Literal types](../type-inference/#a-literals-type-is-its-value) belong to values the
compiler knows; a value that needs a union isn't known, and its members widen to their
types. Members are kept flat (a union inside a union becomes one list), each once, in the
order they first appear. Two unions with the same members are the same type in any order.

## Using a union before narrowing

A use is accepted when it's right for every member:

- printing it, putting it in a string, comparing it with `==`;
- reading a field every member has;
- calling a trait method every member implements (which `impl` runs is chosen when the
  program runs);
- passing it to a parameter whose type takes every member.

A built-in method isn't one of these, even one that every member has: `.length()` on a
`string | [i32]` is an error until the value is narrowed.

```duckstruct fails
use random

let n = random::int(0, 9)
let v = if n > 5 { n } else { "low" }
print(v.length())
```

```text
error[type::unknown_method]: `i32 | string` has no method `length`
 --> main.ds:5:7
  |
5 | print(v.length())
  |       ^^^^^^^^^^ `v` is an `i32 | string`
```

Passing `v` to a parameter declared `x: number` fails the same way:
``expected `number`, found `i32 | string` ``.

A union doesn't meet a [duck constraint](../duck-constraints/) for a field or method
either. With `f size_of(shape) { shape.size }` and a `shape` that is a `Circle | Square`,
both with a `size`, `shape.size` is fine but `size_of(shape)` is an error:
`` `size_of`'s `shape` parameter needs `.size` ``. Annotate the parameter with the union,
an enum or a trait, or narrow before the call.

## What a test tells each branch

The checker asks each member whether it passes the test. Members that pass go to the
first branch and the rest to the `else`. For `v: number | string | Point`, where `string`
and `Point` implement a trait `Named`:

| Condition | `v` when true | `v` when false |
| --- | --- | --- |
| `v is number` | `number` | `string \| Point` |
| `v is Named` | `string \| Point` | `number` |
| `v is object` | `Point` | `number \| string` |
| `!(v is number)` | `string \| Point` | `number` |
| `v is number \|\| v is string` | `number \| string` | `Point` |

The right side of `&&` is checked with the left side's narrowing, so `v is number && v > 1`
compares a number. A `match` works down its cases the same way: each case sees what the
cases before it left, and when something is left at the end, that's the error
(`` `match` doesn't cover `Shape::Square` ``). A literal case narrows to the value:
after `true => ...`, the next case knows a boolean is `false`.

There's no `return`, so leaving early is a [guard](../../syntax/#guards). A guard is
rewritten as an `if` or a `match` with the rest of the function as one branch, so the
rest is narrowed like any branch:

```duckstruct
struct Point { x: number }

f describe(v: number | string | Point) {
  guard !(v is string) else { "text " + v }
  // from here on, v is a number | Point
  if v is number { "number " + v } else { "point at " + v.x }
}

print(describe(Point { x: 7 }))
```

A narrowed variable stays narrowed for the whole branch, closures included. Nothing can
[assign to it](../immutability/), so the test never stops holding.

## Tests on types that are known, or not known at all

When every member answers a test the same way, the test is decided while compiling, and
only one branch is checked and emitted. A call with an argument of known type gets this
too:

```duckstruct
use random

f describe(v: number | string) { if v is string { "text" } else { "a number" } }

let n = random::int(0, 9)
let v = if n > 5 { n } else { "none" }
print(describe(7))
print(describe(v))
```

```js
function describe(v) { return (() => { return (typeof (v) === "string") ? 'text' : 'a number'; })(); }
console.log('a number');
console.log(describe(v));
```

A parameter with no annotation has no members to split. In its first branch it is the
tested type; in the `else` it is still unknown, and what that branch does with it is
checked at each call. `f area(v) { if v is number { v * v } else { v.w * v.h } }` takes
`3` and `{ w: 2, h: 5 }`, and `area("3")` is an error in the `else` branch:
`` `string` has no field or method `w` ``.
A value typed by a trait is similar: with `v: Named`, `v is Point` gives a `Point` in the
first branch and leaves `Named` in the other.

## In a native program

A value of a single type carries no tag ([Memory management](../memory-management/)). A
union is the exception. It is a struct of a 64-bit tag, saying which member it holds, and
then one slot for each member. The slots sit side by side rather than sharing space, so a
union is as large as all of its members together. Members are kept in a fixed order, so
the same set of members always has the same layout.

A type test reads the tag and compares integers. Which members pass is settled when
compiling, for a struct or a trait as much as for `number`, so no test looks anything up
at run time. An `if` on a test compiles its branches once for each member that can reach
them, with the variable held as that plain member. Inside, the code is the same as for a
value that was never a union. Using a union without narrowing (`print(v)`, `v == w`)
switches on the tag in the same way.

JavaScript values carry their own types, so there a union is just the value, and a test is
`typeof`, `Array.isArray`, or a lookup of the struct's name or the trait's `impl`s.

## Limits

- **Only a test on a variable narrows.** `if r.value is number { r.value.to_fixed(1) }`
  fails with `` `number | string` has no method `to_fixed` ``, and so does a test saved
  with `let ok = v is number` and used later. Name the part first (`let value = r.value`),
  or `match r.value { number x => ... }`.
- **`==` doesn't narrow.** After `if v == 3`, `v` is still the whole union. A literal
  `match` case does narrow.
- **Some types can't be tested.** `[number]`, shapes and function types would need the
  value's contents inspected: `` `[number]` can't be tested with `is` ``. Test for
  `array` instead. Two number types in one union can't be told apart either
  (`` `is u8` can't tell a `u8` from an `f64` ``), since both are held alike at run time.
