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
| `xs.contains(x)` | `true` if some element is `== x` |
| `xs.slice(start, end)` | a new array of the elements from index `start` up to `end`; `end` can be left out |
| `xs.reverse()` | a new array of the elements, last first |
| `xs.sort()` | a new array of the elements, all numbers or all strings, smallest first |
| `xs.sort_by(key)` | a new array of the elements in the order of `key(x)`, a number or a string |

To change every element, or keep some, use a [loop](../../syntax/#loops): `for x in xs { x * 2 }`
and `for x in xs where x > 1 { x }`.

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

`slice` takes several. Its positions are rounded down and kept within the array, as a
string's are, so it never fails:

```duckstruct
let xs = ["a", "b", "c", "d"]

print(xs.slice(1, 3).join(" "))      // b c
print(xs.slice(2).join(" "))         // c d
print(xs.slice(3, 100).join(" "))    // d
print(xs.reverse().join(" "))        // d c b a
```

## Sorting

```duckstruct
struct Duck { name: string, quacks: number }

let ducks = [Duck { name: "Dot", quacks: 3 }, Duck { name: "Bo", quacks: 9 }, Duck { name: "Al", quacks: 3 }]

print(["pear", "fig", "apple"].sort().join(" "))         // apple fig pear
print([3, 1, 2].sort(descending=true)[0])                // 3
for d in ducks.sort_by(f(d) = d.name) { print(d.name) }  // Al, Bo, Dot

// The duck that quacks most.
let top = ducks.sort_by(f(d) = d.quacks, descending=true)[0]
print(top.name)                                          // Bo
```

`sort` and `sort_by` put the smallest first, or the largest with `descending=true`.

- **Equal elements keep their order,** whichever way it goes. So to sort by two things, sort
  twice, by the one that matters most last: `ducks.sort_by(f(d) = d.name).sort_by(f(d) = d.quacks)`
  has Al before Dot.
- **Numbers or strings,** but not both, and nothing else: sort other values by one of their
  fields, or by a number you give each.
- **Strings** go by their characters' codes, as `<` does: capitals before small letters,
  and accented letters after `z`.
- **`nan`** goes last either way.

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
print(xs.contains(12))     // true
```

## Where they come from

`length`, `push` and `join` are built into the compiler. The others are written in Duckstruct,
in the [prelude](../prelude/), in its traits `Get`, `Search`, `Sequence` (`slice`, `reverse` and
`contains`) and `Sort`: `find` is in `impl Search for array`, using
[`break`](../../syntax/#leaving-a-loop-early). A program can give arrays methods
the same way, with its own trait and `impl ... for array`. One with the name of a method
here is an error where it's called, as it isn't clear which is meant.
