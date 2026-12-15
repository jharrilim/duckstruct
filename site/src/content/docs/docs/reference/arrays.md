---
title: Arrays
description: The methods every array has.
---

Every array has these methods, with no `use` needed. None of them changes the array:
arrays are immutable, so `push` gives a new one.

| Method | Gives |
| --- | --- |
| `xs.length()` | how many elements |
| `xs.push(x)` | a new array with `x` added at the end |
| `xs.join(sep)` | an array of strings' elements in one string, with `sep` between each two |
| `xs.get(i)` | `Option::Some { value }` with the element at index `i`, or `Option::None` |
| `xs.find(keep)` | `Option::Some { value }` with the first element `keep` accepts, or `Option::None` |
| `xs.position(keep)` | `Option::Some { value }` with that element's index, or `Option::None` |
| `xs.any(test)` | `true` if `test` accepts some element |
| `xs.all(test)` | `true` if `test` accepts every element |

`find`, `position`, `any` and `all` take a function that tests an element, and stop at
the first element that settles the answer.

When the array is known as the program is compiled, so are these methods' results: the
checker works out that `xs.any(big)` below is `true`, and warns about a `match` case
that can't happen, as for any other value it knows.

```duckstruct
print(["a", "b", "c"].join(", "))   // a, b, c
print("1 2 3".split(" ").join("+")) // 1+2+3
```

`join` takes an array of strings; make one of numbers into strings first, with
`for n in ns { "" + n }`.

## Taking elements out

`xs[i]` (see [Arrays](../../core-types/#arrays)) is for an index that should be
there, where one that isn't is a bug: it stops the program. `xs.get(i)` is for an
index that may not be an element's, and gives `Option::None` for one that isn't.

```duckstruct
f describe(o: Option<number>) = match o {
  Option::Some { value } => "got " + value,
  Option::None => "nothing",
}
let xs = [10, 20, 30]

print(describe(xs.get(1)))   // got 20
print(describe(xs.get(5)))   // nothing
```

## Searching

To look for an element by what it holds rather than where it is:

```duckstruct
f big(x) = x > 10
f first_big(xs) = match xs.find(big) {
  Option::Some { value } => "first big: " + value,
  Option::None => "none",
}

let xs = [3, 12, 40]
print(first_big(xs))       // first big: 12
print(first_big([1, 2]))   // none
print(xs.any(big))         // true
print(xs.all(big))         // false
```

## Where they come from

`length`, `push` and `join` are built into the compiler. The others are written in Duckstruct,
in the [prelude](../prelude/): `get` in its `Get` trait and the searches in its `Search`
trait, as `impl Search for array`, using
[`break`](../../syntax/#leaving-a-loop-early). A program can give arrays methods
the same way, with its own trait and `impl ... for array`.
