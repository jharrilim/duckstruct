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
| `xs.sort()` | a new array of the elements, smallest first: numbers, strings, or tuples or arrays of them |
| `xs.sort_by(key)` | a new array of the elements in the order of `key(x)`: a number, a string, or a tuple or array of them |
| `xs.first()`, `xs.last()` | `Option::Some { value }` with the first or last element, or `Option::None` |
| `xs.min_by(key)`, `xs.max_by(key)` | `Option::Some { value }` with the element whose `key(x)` is smallest or largest, or `Option::None` |
| `xs.count(test)` | how many elements `test` accepts |
| `xs.take_while(test)` | a new array of the elements up to the first one `test` doesn't accept |
| `xs.skip_while(test)` | a new array of the elements from the first one `test` doesn't accept |
| `xs.enumerate()` | a new array of `(i, x)` tuples: each element with its index |
| `xs.zip(ys)` | a new array of `(x, y)` tuples: each element with the one at its index in `ys` |
| `xs.chunks(n)` | a new array of the elements `n` at a time, the last shorter if they don't divide |
| `xs.windows(n)` | a new array of each run of `n` elements next to each other |
| `xs.flatten()` | an array of arrays' elements in one array |
| `xs.flat_map(each)` | the arrays `each(x)` gives, in one array |
| `xs.distinct()` | a new array of the elements, each once, where it first appears |
| `xs.to_set()` | a [set](../sets/) of the elements |
| `xs.group_by(key)` | a map from each `key(x)` to the elements with that key |
| `xs.join_by(ys, key, ys_key, combine)` | `combine(x, y)` for each `x` and `y` whose keys are equal |

To change every element, or keep some, use a [loop](../../syntax/#loops): `for x in xs { x * 2 }`
and `for x in xs where x > 1 { x }`. [Chaining](#chaining) says when one loop does better than a chain of
methods, and [From LINQ and iterators](#from-linq-and-iterators) gives these methods' names
in other languages.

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

// By quacks, then by name where those are equal.
for d in ducks.sort_by(f(d) = (d.quacks, d.name)) { print(d.name) }   // Al, Dot, Bo
```

`sort` and `sort_by` put the smallest first, or the largest with `descending=true`.

- **Equal elements keep their order,** whichever way it goes.
- **Numbers or strings,** but not both at one place: sort other values by one of their
  fields, or by a number you give each.
- **To sort by more than one thing,** give a [tuple](../../core-types/#tuples) of them, the one
  that matters most first: `(d.quacks, d.name)`. Keys are compared part by part, and the first
  part that differs decides. An array works too, its elements compared the same way, and one
  that runs out first is less: `[1, 2]` comes before `[1, 2, 0]` and `[2]`. `descending=true`
  turns the whole order round. To go one way by one part and the other way by another, sort
  twice, by the one that matters most last: `ducks.sort_by(f(d) = d.name, descending=true).sort_by(f(d) = d.quacks)`.
- **Strings** go by their characters' codes, as `<` does: capitals before small letters,
  and accented letters after `z`.
- **`nan`** goes last either way, and in a tuple or an array last at its place.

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

## Ends and runs

```duckstruct
f show(o: Option<number>) = match o {
  Option::Some { value } => "" + value,
  Option::None => "none",
}
let xs = [4, 8, 15, 16, 23, 42]

print(show(xs.first()))                                // 4
print(show(xs.last()))                                 // 42
print(show([].first()))                                // none
print(xs.count(f(x) = x % 2 == 0))                     // 4
print(xs.take_while(f(x) = x < 16))                    // [4, 8, 15]
print(xs.skip_while(f(x) = x < 16))                    // [16, 23, 42]
```

`take_while` and `skip_while` stop at the first element `test` doesn't accept, and split
the array there: together they give back every element, in order.

## Chunks and windows

```duckstruct
let xs = [1, 4, 9, 16, 25]

print(xs.chunks(2))       // [[1, 4], [9, 16], [25]]
print(xs.windows(3))      // [[1, 4, 9], [4, 9, 16], [9, 16, 25]]
print(xs.windows(9))      // []

// The difference between each element and the next.
for w in xs.windows(2) { print(w[1] - w[0]) }   // 3, 5, 7, 9
```

`chunks(n)` splits the array into arrays of `n` elements, in order, so that joining them gives
the array back. `windows(n)` gives each run of `n` elements next to each other, one starting at
each index, so an array shorter than `n` has none. Both round `n` toward zero, as `slice` does
its positions, and give `[]` for an `n` below 1.

## Smallest and largest

```duckstruct
struct Duck { name: string, quacks: number }

f name_of(o: Option<Duck>) = match o {
  Option::Some { value } => value.name,
  Option::None => "no ducks",
}
let ducks = [Duck { name: "Dot", quacks: 3 }, Duck { name: "Bo", quacks: 9 }, Duck { name: "Al", quacks: 3 }]

print(name_of(ducks.max_by(f(d) = d.quacks)))   // Bo
print(name_of(ducks.min_by(f(d) = d.quacks)))   // Dot
print(name_of([].min_by(f(d) = d.quacks)))      // no ducks
```

`min_by` and `max_by` compare keys as `sort_by` does: numbers or strings, and `nan` is never
the smallest or largest unless every key is `nan`. Of elements with equal keys, the first is
the one given, so Dot rather than Al above.

## Pairing and flattening

```duckstruct
let names = ["Ada", "Bo", "Cy"]

for (i, name) in names.enumerate() { print("${i + 1}. ${name}") }   // 1. Ada, 2. Bo, 3. Cy
print(names.zip([36, 29]))                                         // [("Ada", 36), ("Bo", 29)]
print([[1, 2], [], [3]].flatten())                                  // [1, 2, 3]
print(names.flat_map(f(n) = n.split("")))                           // ["A", "d", "a", "B", "o", "C", "y"]
print(["b", "a", "b", "c", "a"].distinct())                         // ["b", "a", "c"]
```

`zip` stops at the end of the shorter array. Its pairs, and `enumerate`'s, are
[tuples](../../core-types/#tuples), so a `for` loop can take them apart.

`distinct` keeps the first of the elements that are `==`, which works for structs and tuples
as well as numbers and strings, in the order they first appear.

## Grouping and joining

```duckstruct
struct Person { name: string, team: string }
struct Team { name: string, colour: string }

let people = [Person { name: "Ada", team: "red" }, Person { name: "Bo", team: "blue" }, Person { name: "Cy", team: "red" }]
let teams = [Team { name: "red", colour: "#f00" }, Team { name: "blue", colour: "#00f" }]

let by_team = people.group_by(f(p) = p.team)
print(by_team["red"].length())   // 2

let labels = people.join_by(teams, f(p) = p.team, f(t) = t.name, f(p, t) = p.name + " " + t.colour)
print(labels)                    // ["Ada #f00", "Bo #00f", "Cy #f00"]
```

`group_by` gives a [map](../maps/) whose keys are in the order they first appear, and whose
arrays keep the elements' order. A key can be anything a map's can.

`join_by` pairs each element of `xs` with each element of `ys` that has an equal key, and
gives what `combine` makes of each pair, in the order of `xs` and then of `ys`. An element
with no partner is left out; one with several gives a result for each. It looks at each
array once, rather than comparing every pair.

## Chaining

Each method gives a new array, so they chain, each step reading what the one before made:

```duckstruct
struct Sale { item: string, amount: number }

let sales = [
  Sale { item: "bread", amount: 3 },
  Sale { item: "seed", amount: 12 },
  Sale { item: "bread", amount: 5 },
  Sale { item: "pond", amount: 40 },
]

// The items with sales over 4, by how much they sold, most first.
let totals = sales.group_by(f(s) = s.item).entries()
let big = for e in totals where e.value.any(f(s) = s.amount > 4) {
  (e.key, for s in e.value |0| |sum| sum + s.amount)
}
print(big.sort_by(f(t) = t.1, descending=true))   // [("pond", 40), ("seed", 12), ("bread", 8)]
```

The methods are eager, as loops are: each step makes its whole array before the next one
starts, rather than passing elements along one at a time. That's simple to follow, and fine
for most arrays. Where it matters, in a loop that runs often over a big array, write the steps
as one `for` loop, which makes no array between them:

```duckstruct
let xs = [5, 2, 8, 1, 9, 4]

// The squares of the even numbers before the first 9 or more, added up: two arrays
// (the run before 9, then the squares), then the sum.
let chained = for x in (for y in xs.take_while(f(y) = y < 9) where y % 2 == 0 { y * y }) |0| |sum| sum + x

// One loop, and no array in between.
let looped = for x in xs |0| |sum| if x >= 9 { break sum } else if x % 2 == 0 { sum + x * x } else { sum }

print(chained)   // 68
print(looped)    // 68
```

`where` keeps some elements, `{ ... }` makes each into something else, `|init| |acc|` folds them
into one value, and [`break`](../../syntax/#leaving-a-loop-early) stops early: together they do
what `take_while`, `count`, `find` and the rest do, in one pass.

## From LINQ and iterators

What C#'s LINQ, or another language's iterators, call these:

| LINQ | Duckstruct |
| --- | --- |
| `Where`, `Select` | `for x in xs where test(x) { f(x) }` |
| `Aggregate`, `Sum` | `for x in xs \|init\| \|acc\| ...` |
| `First`, `FirstOrDefault` | `xs.first()`, `xs.find(test)` |
| `Last` | `xs.last()` |
| `Any`, `All`, `Contains`, `Count` | `xs.any(test)`, `xs.all(test)`, `xs.contains(x)`, `xs.count(test)` |
| `Skip`, `Take` | `xs.slice(n)`, `xs.slice(0, n)` |
| `SkipWhile`, `TakeWhile` | `xs.skip_while(test)`, `xs.take_while(test)` |
| `OrderBy`, `ThenBy` | `xs.sort_by(f(x) = (x.a, x.b))` |
| `OrderByDescending` | `xs.sort_by(key, descending=true)` |
| `Reverse` | `xs.reverse()` |
| `MinBy`, `MaxBy` | `xs.min_by(key)`, `xs.max_by(key)` |
| `Distinct` | `xs.distinct()` |
| `GroupBy` | `xs.group_by(key)` |
| `Join` | `xs.join_by(ys, key, ys_key, combine)` |
| `SelectMany` | `xs.flat_map(each)` |
| `Zip` | `xs.zip(ys)` |
| `Select((x, i) => ...)` | `for (i, x) in xs.enumerate() { ... }` |
| `Chunk` | `xs.chunks(n)` |
| `ToHashSet`, `Union`, `Intersect`, `Except` | `xs.to_set()`, then a [set](../sets/)'s `union`, `intersect`, `difference` |

## Where they come from

`length`, `push` and `join` are built into the compiler. The others are written in Duckstruct,
in the [prelude](../prelude/), in its traits `Get`, `Search`, `Sequence` (`slice`, `reverse` and
`contains`), `Sort`, `Edges` (`first` and `last`), `Extremes` (`min_by` and `max_by`), `Runs`
(`count`, `take_while` and `skip_while`), `Chunks` (`chunks` and `windows`), `ToSet` (`to_set`), `Pairs` (`enumerate` and `zip`), `Flatten`
(`flatten` and `flat_map`) and `Grouping` (`group_by`, `join_by` and `distinct`): `find` is in
`impl Search for array`, using [`break`](../../syntax/#leaving-a-loop-early). A program can give arrays methods
the same way, with its own trait and `impl ... for array`. One with the name of a method
here is an error where it's called, as it isn't clear which is meant.
