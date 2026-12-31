---
title: Arrays
description: The methods every array has.
tableOfContents:
  maxHeadingLevel: 4
---

The methods every array has. They're built in, so they need no `use`. None of them changes the
array: arrays are immutable, so `push` and `set` return a new one.

**Backends:** both. When the array is known as the program is compiled, so are these methods'
results: the checker works out that `xs.any(big)` below is `true`, and warns about a `match`
case that can't happen, as for any other value it knows.

To change every element, or keep some, use a [loop](../../syntax/#loops) rather than a method:
`for x in xs { x * 2 }` and `for x in xs where x > 1 { x }`.

```duckstruct
f big(x) = x > 10
let xs = [3, 12, 40]

print(["a", "b", "c"].join(", "))   // a, b, c
print(xs.push(7))                   // [3, 12, 40, 7]
print(xs.any(big))                  // true
print(xs.sort(descending=true))     // [40, 12, 3]
print(xs.slice(1))                  // [12, 40]
```

## Index

### Methods

| Name | Description |
| --- | --- |
| [`all`](#all) | Returns whether `test` accepts every element. |
| [`any`](#any) | Returns whether `test` accepts some element. |
| [`chunks`](#chunks) | Returns the elements `n` at a time. |
| [`contains`](#contains) | Returns whether some element is `== x`. |
| [`count`](#count) | Returns how many elements `test` accepts. |
| [`distinct`](#distinct) | Returns the elements, each once, where it first appears. |
| [`dot`](#dot) | Returns the dot product of two arrays of floats. |
| [`enumerate`](#enumerate) | Returns each element with its index, as `(i, x)` tuples. |
| [`find`](#find) | Returns the first element `keep` accepts, if there's one. |
| [`first`](#first) | Returns the first element, if there's one. |
| [`flat_map`](#flat_map) | Returns the arrays `each` returns for the elements, in one array. |
| [`flatten`](#flatten) | Returns an array of arrays' elements in one array. |
| [`get`](#get) | Returns the element at index `i`, if there's one. |
| [`group_by`](#group_by) | Returns a map from each key to the elements with that key. |
| [`join`](#join) | Returns an array of strings' elements in one string, with `sep` between each two, or one of bytes' in one `bytes`. |
| [`join_by`](#join_by) | Returns what `combine` makes of each element and each element of `other` whose keys are equal. |
| [`last`](#last) | Returns the last element, if there's one. |
| [`length`](#length) | Returns how many elements the array has. |
| [`max_by`](#max_by) | Returns the element whose key is largest, if there's one. |
| [`min_by`](#min_by) | Returns the element whose key is smallest, if there's one. |
| [`position`](#position) | Returns the index of the first element `keep` accepts, if there's one. |
| [`push`](#push) | Returns a new array with `x` added at the end. |
| [`reverse`](#reverse) | Returns the elements, last first. |
| [`set`](#set) | Returns a new array with `x` at index `i`. |
| [`skip_while`](#skip_while) | Returns the elements from the first one `test` doesn't accept. |
| [`slice`](#slice) | Returns the elements from index `start` up to `end`. |
| [`sort`](#sort) | Returns the elements, smallest first. |
| [`sort_by`](#sort_by) | Returns the elements in the order of their keys. |
| [`swap`](#swap) | Returns a new array with the elements at `i` and `j` in each other's place. |
| [`take_while`](#take_while) | Returns the elements up to the first one `test` doesn't accept. |
| [`to_be_bytes`](#to_be_bytes) | Returns each number as the bytes of its type, the most significant first. |
| [`to_bytes`](#to_bytes) | Returns an array of numbers as bytes. |
| [`to_le_bytes`](#to_le_bytes) | Returns each number as the bytes of its type, the least significant first. |
| [`to_set`](#to_set) | Returns a set of the elements. |
| [`update`](#update) | Returns a new array with what `change` returns for the element at index `i` in its place. |
| [`windows`](#windows) | Returns each run of `n` elements next to each other. |
| [`zip`](#zip) | Returns each element paired with the one at its index in `other`. |

## Methods

In the signatures, `T` is the type of the array's elements, so `self` is a `[T]`.

### `all`

```duckstruct nocheck
f all(self, test: f(T): boolean): boolean
```

Returns whether `test` accepts every element. It's `true` for `[]`.

It stops at the first element `test` doesn't accept, as that settles the answer.

```duckstruct
f big(x) = x > 10

print([3, 12, 40].all(big))     // false
print([12, 40].all(big))        // true
```

### `any`

```duckstruct nocheck
f any(self, test: f(T): boolean): boolean
```

Returns whether `test` accepts some element. It's `false` for `[]`.

It stops at the first element `test` accepts, as that settles the answer.

```duckstruct
f big(x) = x > 10

print([3, 12, 40].any(big))     // true
print([1, 2].any(big))          // false
```

### `chunks`

```duckstruct nocheck
f chunks(self, n: number): [[T]]
```

Returns the elements `n` at a time.

The arrays are in order, the last one shorter if they don't divide, so that joining them
returns the array.

`n` is rounded toward zero, as [`slice`](#slice) rounds its positions, and an `n` below 1
returns `[]`.

```duckstruct
print([1, 4, 9, 16, 25].chunks(2))    // [[1, 4], [9, 16], [25]]
```

### `contains`

```duckstruct nocheck
f contains(self, x: T): boolean
```

Returns whether some element is `== x`.

```duckstruct
print([3, 12, 40].contains(12))   // true
```

### `count`

```duckstruct nocheck
f count(self, test: f(T): boolean): number
```

Returns how many elements `test` accepts.

```duckstruct
print([4, 8, 15, 16, 23, 42].count(f(x) = x % 2 == 0))   // 4
```

### `distinct`

```duckstruct nocheck
f distinct(self): [T]
```

Returns the elements, each once, where it first appears.

Of the elements that are `==`, it keeps the first, which works for structs and tuples as well
as numbers and strings. The elements are a [map](../maps/)'s keys as it works, so they must be
[what a map's keys can be](../maps/#what-can-be-a-key).

```duckstruct
print(["b", "a", "b", "c", "a"].distinct())   // ["b", "a", "c"]
```

### `dot`

```duckstruct nocheck
f dot(self, other: [T]): T        // T: a float
```

Returns the dot product of two arrays of floats: each element times the one at its index in `other`,
added up. For `[]` it's 0.

The elements are all `f64`s, or another float type, the same in both. For integers, use a loop.

**Stops the program** when the arrays aren't of the same length. Where the lengths are known when the
program is compiled, that's an error there.

It's many times as fast as a loop that adds up `x * other[i]`, as it adds up 16 or more at a time: see
[The order `dot` adds in](#the-order-dot-adds-in). To multiply one array with many, use
[`Rows`](../rows/#rows).

```duckstruct
let (apples, pears) = ([1.5, 0.5, 2.0], [2.0, 4.0, 1.0])
print(apples.dot(pears))                        // 7

// How alike the directions of two vectors are, from -1 to 1.
use math::{ Math }
f cosine(a: [f64], b: [f64]): f64 = a.dot(b) / (a.dot(a) * b.dot(b)).sqrt()
print(cosine([1.0, 0.0], [3.0, 0.0]))           // 1
print(cosine([1.0, 0.0], [0.0, 2.0]))           // 0
```

### `enumerate`

```duckstruct nocheck
f enumerate(self): [(i32, T)]
```

Returns each element with its index, as `(i, x)` tuples.

They're [tuples](../../core-types/#tuples), so a `for` loop can take them apart.

```duckstruct
let names = ["Ada", "Bo", "Cy"]

for (i, name) in names.enumerate() { print("${i + 1}. ${name}") }   // 1. Ada, 2. Bo, 3. Cy
```

### `find`

```duckstruct nocheck
f find(self, keep: f(T): boolean): Option<T>
```

Returns the first element `keep` accepts, if there's one.

That's `Option::Some(value)` with it, or `Option::None`.

It stops at the first element `keep` accepts. [`position`](#position) returns its index
instead.

```duckstruct
f big(x) = x > 10
f first_big(xs) = match xs.find(big) {
  Option::Some(value) => "first big: " + value,
  Option::None => "none",
}

print(first_big([3, 12, 40]))   // first big: 12
print(first_big([1, 2]))        // none
```

### `first`

```duckstruct nocheck
f first(self): Option<T>
```

Returns the first element, if there's one.

That's `Option::Some(value)` with it, or `Option::None` for `[]`.

```duckstruct
f show(o: Option<number>) = match o {
  Option::Some(value) => "" + value,
  Option::None => "none",
}

print(show([4, 8, 15].first()))   // 4
print(show([].first()))           // none
```

### `flat_map`

```duckstruct nocheck
f flat_map<U>(self, each: f(T): [U]): [U]
```

Returns the arrays `each` returns for the elements, in one array.

They're in the order of the elements.

```duckstruct
print(["Ada", "Bo"].flat_map(f(n) = n.split("")))   // ["A", "d", "a", "B", "o"]
```

### `flatten`

```duckstruct nocheck
f flatten(self): [U]        // self: [[U]]
```

Returns an array of arrays' elements in one array.

They're in order: the first array's, then the next one's.

```duckstruct
print([[1, 2], [], [3]].flatten())   // [1, 2, 3]
```

### `get`

```duckstruct nocheck
f get(self, i: number): Option<T>
```

Returns the element at index `i`, if there's one.

That's `Option::Some(value)` with it, or `Option::None` when `i` isn't a whole number
from 0 up to the length.

`xs[i]` (see [Arrays](../../core-types/#arrays)) is for an index that should be there, where
one that isn't is a bug: it stops the program. `get` is for an index that may not be an
element's.

```duckstruct
f describe(o: Option<number>) = match o {
  Option::Some(value) => "got " + value,
  Option::None => "nothing",
}
let xs = [10, 20, 30]

print(describe(xs.get(1)))   // got 20
print(describe(xs.get(5)))   // nothing
```

### `group_by`

```duckstruct nocheck
f group_by<K>(self, key: f(T): K): Map<K, [T]>
```

Returns a map from each key to the elements with that key.

It's a [map](../maps/) from each `key(x)`. Its keys are in the order they first appear, and its arrays keep the elements' order. A
key can be anything [a map's can](../maps/#what-can-be-a-key).

```duckstruct
struct Person { name: string, team: string }

let people = [Person { name: "Ada", team: "red" }, Person { name: "Bo", team: "blue" }, Person { name: "Cy", team: "red" }]
let by_team = people.group_by(f(p) = p.team)

print(by_team["red"].length())   // 2
print(by_team.keys())            // ["red", "blue"]
```

### `join`

```duckstruct nocheck
f join(self, sep: string): string        // self: [string]
f join(self, sep: bytes): bytes          // self: [bytes]
```

Returns an array of strings' elements in one string, with `sep` between each two, or one of bytes' in one
`bytes`. The join of `[]` is `""`, or `b""` with a `sep` of bytes.

It copies each element once, so it's far quicker than adding many up with `+`. It takes an array of strings or of
bytes; make one of numbers into strings first, with
`for n in ns { "" + n }`.

```duckstruct
print(["a", "b", "c"].join(", "))      // a, b, c
print("1 2 3".split(" ").join("+"))    // 1+2+3
print((for n in [1, 2] { "" + n }).join(" < "))   // 1 < 2
print([b"a", b"b"].join(b"\0").to_hex())          // 610062
```

### `join_by`

```duckstruct nocheck
f join_by<U, K, R>(self, other: [U], key: f(T): K, other_key: f(U): K, combine: f(T, U): R): [R]
```

Returns what `combine` makes of each element and each element of `other` whose keys are equal.

It pairs each element `x` with each element `y` of `other` where `key(x) == other_key(y)`,
and returns `combine(x, y)` for each pair, in the order of the array and then of `other`. An
element with no partner is left out; one with several returns a result for each. It looks at
each array once, rather than comparing every pair. Keys are a map's, so they can be anything
[a map's can](../maps/#what-can-be-a-key).

```duckstruct
struct Person { name: string, team: string }
struct Team { name: string, colour: string }

let people = [Person { name: "Ada", team: "red" }, Person { name: "Bo", team: "blue" }, Person { name: "Cy", team: "red" }]
let teams = [Team { name: "red", colour: "#f00" }, Team { name: "blue", colour: "#00f" }]

let labels = people.join_by(teams, f(p) = p.team, f(t) = t.name, f(p, t) = p.name + " " + t.colour)
print(labels)                    // ["Ada #f00", "Bo #00f", "Cy #f00"]
```

### `last`

```duckstruct nocheck
f last(self): Option<T>
```

Returns the last element, if there's one.

That's `Option::Some(value)` with it, or `Option::None` for `[]`.

```duckstruct
f show(o: Option<number>) = match o {
  Option::Some(value) => "" + value,
  Option::None => "none",
}

print(show([4, 8, 42].last()))   // 42
```

### `length`

```duckstruct nocheck
f length(self): i32
```

Returns how many elements the array has.

```duckstruct
print([4, 8, 15].length())   // 3
```

### `max_by`

```duckstruct nocheck
f max_by<K>(self, key: f(T): K): Option<T>
```

Returns the element whose key is largest, if there's one.

That's `Option::Some(value)` with it, or `Option::None` for `[]`.

Keys are compared as [`sort_by`](#sort_by) compares them, by the rules in
[Ordering](#ordering). Of elements with equal keys, it returns the first, and `nan` is never
the largest unless every key is `nan`.

```duckstruct
struct Duck { name: string, quacks: number }

f name_of(o: Option<Duck>) = match o {
  Option::Some(value) => value.name,
  Option::None => "no ducks",
}
let ducks = [Duck { name: "Dot", quacks: 3 }, Duck { name: "Bo", quacks: 9 }, Duck { name: "Al", quacks: 3 }]

print(name_of(ducks.max_by(f(d) = d.quacks)))   // Bo
```

### `min_by`

```duckstruct nocheck
f min_by<K>(self, key: f(T): K): Option<T>
```

Returns the element whose key is smallest, if there's one.

That's `Option::Some(value)` with it, or `Option::None` for `[]`.

Keys are compared as [`sort_by`](#sort_by) compares them, by the rules in
[Ordering](#ordering). Of elements with equal keys, it returns the first, so Dot rather than
Al below, and `nan` is never the smallest unless every key is `nan`.

```duckstruct
struct Duck { name: string, quacks: number }

f name_of(o: Option<Duck>) = match o {
  Option::Some(value) => value.name,
  Option::None => "no ducks",
}
let ducks = [Duck { name: "Dot", quacks: 3 }, Duck { name: "Bo", quacks: 9 }, Duck { name: "Al", quacks: 3 }]

print(name_of(ducks.min_by(f(d) = d.quacks)))   // Dot
print(name_of([].min_by(f(d) = d.quacks)))      // no ducks
```

### `position`

```duckstruct nocheck
f position(self, keep: f(T): boolean): Option<i32>
```

Returns the index of the first element `keep` accepts, if there's one.

That's `Option::Some(value)` with it, or `Option::None`.

It stops at the first element `keep` accepts. [`find`](#find) returns the element instead.

```duckstruct
f where_big(xs) = match xs.position(f(x) = x > 10) {
  Option::Some(value) => "at " + value,
  Option::None => "none",
}

print(where_big([3, 12, 40]))   // at 1
print(where_big([1, 2]))        // none
```

### `push`

```duckstruct nocheck
f push(self, x: T): [T]
```

Returns a new array with `x` added at the end. The array stays as it was.

```duckstruct
let xs = [1, 2]

print(xs.push(3))   // [1, 2, 3]
print(xs)           // [1, 2]
```

### `reverse`

```duckstruct nocheck
f reverse(self): [T]
```

Returns the elements, last first.

```duckstruct
print(["a", "b", "c", "d"].reverse().join(" "))   // d c b a
```

### `set`

```duckstruct nocheck
f set(self, i: i32, x: T): [T]
```

Returns a new array with `x` at index `i`. The array stays as it was.

`i` can be of any integer type. `x` must fit the type of the array's elements.

**Stops the program** when `i` isn't an element's index, saying why, as `xs[i]` does. An index
written in the program is checked when it compiles, where the array's length is known.

It's quick where nothing else uses the array: see [Changing elements in a loop](#changing-elements-in-a-loop).

```duckstruct
let xs = [3, 12, 40]

print(xs.set(1, 7))   // [3, 7, 40]
print(xs)             // [3, 12, 40]
```

### `skip_while`

```duckstruct nocheck
f skip_while(self, test: f(T): boolean): [T]
```

Returns the elements from the first one `test` doesn't accept.

It splits the array where [`take_while`](#take_while) does: together they return every
element, in order.

```duckstruct
print([4, 8, 15, 16, 23, 42].skip_while(f(x) = x < 16))   // [16, 23, 42]
```

### `slice`

```duckstruct nocheck
f slice(self, start: number): [T]
f slice(self, start: number, end: number): [T]
```

Returns the elements from index `start` up to `end`.

It leaves out the element at `end`, and goes to the end of the array when `end` is left out. Both are [positions](#positions), so `slice` never fails.

```duckstruct
let xs = ["a", "b", "c", "d"]

print(xs.slice(1, 3).join(" "))      // b c
print(xs.slice(2).join(" "))         // c d
print(xs.slice(3, 100).join(" "))    // d
```

### `sort`

```duckstruct nocheck
f sort(self, descending: boolean = false): [T]
```

Returns the elements, smallest first.

With `descending=true`, the largest is first.

The elements are numbers, strings or [bytes](../bytes/), or tuples or arrays of them, compared by the rules in
[Ordering](#ordering). To sort other values, use [`sort_by`](#sort_by).

```duckstruct
print(["pear", "fig", "apple"].sort().join(" "))   // apple fig pear
print([3, 1, 2].sort(descending=true)[0])          // 3
```

### `sort_by`

```duckstruct nocheck
f sort_by<K>(self, key: f(T): K, descending: boolean = false): [T]
```

Returns the elements in the order of their keys.

The keys are `key(x)`, smallest first, or largest first with `descending=true`.

A key is a number, a string, [bytes](../bytes/), or a tuple or array of them, compared by the rules in
[Ordering](#ordering). To sort by more than one thing, return a
[tuple](../../core-types/#tuples) of them, the one that matters most first.

```duckstruct
struct Duck { name: string, quacks: number }

let ducks = [Duck { name: "Dot", quacks: 3 }, Duck { name: "Bo", quacks: 9 }, Duck { name: "Al", quacks: 3 }]

for d in ducks.sort_by(f(d) = d.name) { print(d.name) }  // Al, Bo, Dot

// The duck that quacks most.
let top = ducks.sort_by(f(d) = d.quacks, descending=true)[0]
print(top.name)                                          // Bo

// By quacks, then by name where those are equal.
for d in ducks.sort_by(f(d) = (d.quacks, d.name)) { print(d.name) }   // Al, Dot, Bo
```

### `swap`

```duckstruct nocheck
f swap(self, i: number, j: number): [T]
```

Returns a new array with the elements at `i` and `j` in each other's place.

**Stops the program** when `i` or `j` isn't an element's index, as [`set`](#set) does.

```duckstruct
print(["a", "b", "c"].swap(0, 2).join(" "))   // c b a
```

### `take_while`

```duckstruct nocheck
f take_while(self, test: f(T): boolean): [T]
```

Returns the elements up to the first one `test` doesn't accept.

It stops at that element, and splits the array where [`skip_while`](#skip_while) does:
together they return every element, in order.

```duckstruct
print([4, 8, 15, 16, 23, 42].take_while(f(x) = x < 16))   // [4, 8, 15]
```

### `to_be_bytes`

```duckstruct nocheck
f to_be_bytes(self): bytes        // self: an array of numbers
```

Returns the numbers one after another, each as the bytes of its type, the most significant
first. A `NaN` is always written the same way. Bytes'
[`read_f32s_be`](../bytes/#read_f32s_be) and the rest read them back: see
[Many numbers at once](../bytes/#many-numbers-at-once).

```duckstruct
print([1, 258].to_be_bytes().to_hex())   // 0000000100000102
```

### `to_bytes`

```duckstruct nocheck
f to_bytes(self): bytes        // self: an array of numbers
```

Returns an array of numbers as bytes.

See [Bytes](../bytes/).

**Stops the program** when a number isn't a whole number from 0 to 255, saying which, as an
index out of range does: it's a mistake in the program rather than something to handle.

```duckstruct
print([202, 254].to_bytes().to_hex())   // cafe
```

### `to_le_bytes`

```duckstruct nocheck
f to_le_bytes(self): bytes        // self: an array of numbers
```

Returns the numbers one after another, each as the bytes of its type, the least significant
first. A `NaN` is always written the same way. Bytes'
[`read_f32s_le`](../bytes/#read_f32s_le) and the rest read them back: see
[Many numbers at once](../bytes/#many-numbers-at-once).

```duckstruct
print([1, 258].to_le_bytes().to_hex())   // 0100000002010000
```

### `to_set`

```duckstruct nocheck
f to_set(self): Set<T>
```

Returns a set of the elements.

The [set](../sets/) has each element once, in the order they first appear.
[`Set::of(xs)`](../sets/#setof) does the same.

```duckstruct
print(["duck", "pond", "duck"].to_set())   // Set {"duck", "pond"}
```

### `update`

```duckstruct nocheck
f update(self, i: number, change: f(T): T): [T]
```

Returns a new array with what `change` returns for the element at index `i` in its place.

**Stops the program** when `i` isn't an element's index, as [`set`](#set) does.

Use it for elements that are arrays or maps. `g.set(y, g[y].set(x, 1))` has to copy the row, as `g`
still holds it, where `g.update(y, f(row) = row.set(x, 1))` doesn't in a native program.

```duckstruct
let grid = [[0, 0], [0, 0]]

print(grid.update(1, f(row) = row.set(0, 5)))   // [[0, 0], [5, 0]]
```

### `windows`

```duckstruct nocheck
f windows(self, n: number): [[T]]
```

Returns each run of `n` elements next to each other.

There's one starting at each index, so an array shorter than `n` has none.

`n` is rounded toward zero, as [`slice`](#slice) rounds its positions, and an `n` below 1
returns `[]`.

```duckstruct
let xs = [1, 4, 9, 16, 25]

print(xs.windows(3))      // [[1, 4, 9], [4, 9, 16], [9, 16, 25]]
print(xs.windows(9))      // []

// The difference between each element and the next.
for w in xs.windows(2) { print(w[1] - w[0]) }   // 3, 5, 7, 9
```

### `zip`

```duckstruct nocheck
f zip<U>(self, other: [U]): [(T, U)]
```

Returns each element paired with the one at its index in `other`.

The pairs are `(x, y)` [tuples](../../core-types/#tuples), so a `for` loop can take them
apart. It stops at the end of the shorter array.

```duckstruct
print(["Ada", "Bo", "Cy"].zip([36, 29]))   // [("Ada", 36), ("Bo", 29)]
```

## Notes

### Positions

Positions, in [`slice`](#slice), and the sizes [`chunks`](#chunks) and [`windows`](#windows)
take, are rounded toward zero. `slice`'s are kept within the array, as a string's are: a
position past the end means the end, and a negative one means the start.

### Ordering

[`sort`](#sort), [`sort_by`](#sort_by), [`min_by`](#min_by) and [`max_by`](#max_by) compare
elements, or keys, by these rules:

- **Equal elements keep their order,** whichever way it goes.
- **Numbers, strings or bytes,** but only one of them at one place: sort other values by one of their
  fields, or by a number you give each.
- **To sort by more than one thing,** give a [tuple](../../core-types/#tuples) of them, the one
  that matters most first: `(d.quacks, d.name)`. Keys are compared part by part, and the first
  part that differs decides. An array works too, its elements compared the same way, and one
  that runs out first is less: `[1, 2]` comes before `[1, 2, 0]` and `[2]`. `descending=true`
  turns the whole order round. To go one way by one part and the other way by another, sort
  twice, by the one that matters most last:
  `ducks.sort_by(f(d) = d.name, descending=true).sort_by(f(d) = d.quacks)`.
- **Integers** go by their exact values, however large an `i64` or a `u64` is.
- **Strings** go by their characters' codes, as `<` does: capitals before small letters,
  and accented letters after `z`.
- **[Bytes](../bytes/#ordering)** go by their first byte that differs, from 0 to 255, and one
  that runs out first is less.
- **`nan`** goes last either way, and in a tuple or an array last at its place.

### The order `dot` adds in

Floats are rounded at each step, so adding the same numbers in another order can change the last digits of
the sum. [`dot`](#dot) adds in the order that's quickest on the processor it runs on, with 16, 32 or 64 running
sums, and where there are instructions that multiply and add with one rounding, it uses those. So the last digits may
differ between two kinds of processor, from JavaScript, and from a loop with one running sum. On one
processor it's always the same.

To compare results from different machines, allow for that: `(a - b).abs() < 0.0001` rather than `a == b`.

### Loops do the rest

There's no `map` or `filter`: a [loop](../../syntax/#loops) changes every element, or keeps
some, and returns the new array. `where` keeps some elements, `{ ... }` makes each into
something else, `|init| |acc|` folds them into one value, and
[`break`](../../syntax/#leaving-a-loop-early) stops early.

The methods are eager, as loops are: each makes its whole array before the next one starts.
[Chaining array methods](../../../guide/array-pipelines/) shows when one loop does better
than a chain of them.

### Changing elements in a loop

A new array for each `set` would be slow if every one were a copy. It isn't: where nothing else uses
the array, `set` changes it in place, as `push` adds to it in place. So a loop whose running value is an
array can set as many of its elements as it likes, and copies the array it starts with at most once.

```duckstruct
f counts(xs: [i32]): [i32] =
  for x in xs |for _ in 0..10 { 0 }| |counts| counts.set(x, counts[x] + 1)

print(counts([3, 1, 3]))   // [0, 1, 0, 2, 0, 0, 0, 0, 0, 0]
```

Something else uses it when the array is read after the `set`, or is kept in another value. In
`xs.set(i, xs[j]).set(j, xs[i])` the last `xs[i]` is read after the first `set`, so that one copies the
array: use [`swap`](#swap), or read both elements first, with `let`.

In JavaScript, `set` is done in place only on a loop's running value (or a field of it), in what the
loop's body returns. [`swap`](#swap) and [`update`](#update) copy the array there.

### Coming from other languages

What C#'s LINQ, or another language's iterators, call these:

| LINQ | Duckstruct |
| --- | --- |
| `Where`, `Select` | `for x in xs where test(x) { f(x) }` |
| `Aggregate`, `Sum` | `for x in xs \|init\| \|acc\| ...` |
| `First`, `FirstOrDefault` | [`xs.first()`](#first), [`xs.find(test)`](#find) |
| `Last` | [`xs.last()`](#last) |
| `Any`, `All`, `Contains`, `Count` | [`xs.any(test)`](#any), [`xs.all(test)`](#all), [`xs.contains(x)`](#contains), [`xs.count(test)`](#count) |
| `Skip`, `Take` | [`xs.slice(n)`](#slice), `xs.slice(0, n)` |
| `SkipWhile`, `TakeWhile` | [`xs.skip_while(test)`](#skip_while), [`xs.take_while(test)`](#take_while) |
| `OrderBy`, `ThenBy` | [`xs.sort_by(f(x) = (x.a, x.b))`](#sort_by) |
| `OrderByDescending` | `xs.sort_by(key, descending=true)` |
| `Reverse` | [`xs.reverse()`](#reverse) |
| `MinBy`, `MaxBy` | [`xs.min_by(key)`](#min_by), [`xs.max_by(key)`](#max_by) |
| `Distinct` | [`xs.distinct()`](#distinct) |
| `GroupBy` | [`xs.group_by(key)`](#group_by) |
| `Join` | [`xs.join_by(ys, key, ys_key, combine)`](#join_by) |
| `SelectMany` | [`xs.flat_map(each)`](#flat_map) |
| `Zip` | [`xs.zip(ys)`](#zip) |
| `Select((x, i) => ...)` | `for (i, x) in xs.enumerate() { ... }` |
| `Chunk` | [`xs.chunks(n)`](#chunks) |
| `ToHashSet`, `Union`, `Intersect`, `Except` | [`xs.to_set()`](#to_set), then a [set](../sets/)'s `union`, `intersect`, `difference` |

### Where they come from

`length`, `push`, `set`, `dot`, `join`, `to_bytes`, `to_le_bytes` and `to_be_bytes` are built into
the compiler. The others are written in duckstruct, in the [prelude](../prelude/), in its traits `Get`, `Search` (`find`, `any`, `all`
and `position`), `Sequence` (`slice`, `reverse` and `contains`), `Sort`, `Edges` (`first` and
`last`), `Extremes` (`min_by` and `max_by`), `Runs` (`count`, `take_while` and `skip_while`),
`Chunks` (`chunks` and `windows`), `Change` (`update` and `swap`), `ToSet` (`to_set`), `Pairs` (`enumerate` and `zip`),
`Flatten` (`flatten` and `flat_map`) and `Grouping` (`group_by`, `join_by` and `distinct`):
`find` is in `impl Search for array`, using [`break`](../../syntax/#leaving-a-loop-early).

A program can give arrays methods the same way, with its own trait and `impl ... for array`.
One with the name of a method here is an error where it's called, as it isn't clear which is
meant.

## See also

- [Arrays](../../core-types/#arrays): writing arrays, and `xs[i]`.
- [Loops](../../syntax/#loops): changing, keeping and folding elements.
- [Chaining array methods](../../../guide/array-pipelines/): a pipeline of methods, and when
  one loop does better.
- [Maps](../maps/) and [Sets](../sets/): what `group_by` and `to_set` return.
- [Strings](../strings/): `split`, which makes an array of strings.
