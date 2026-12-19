---
title: Maps
description: Looking values up by key, and the methods every map has.
---

A map holds values by key: how often each word comes up, or a user by their name. Its type
is `Map<K, V>`, of keys `K` and values `V`. Maps are immutable, like arrays: a method that
changes one gives a new map and leaves the old one alone.

```duckstruct
let ages = ["ana": 31, "bo": 27]
let older = ages.set("ana", 32)

print(ages["ana"])      // 31
print(older["ana"])     // 32
print(older.length())   // 2
```

`[key: value]` writes a map, and `[:]` one with nothing in it. A key is an expression, so
`[name: 1]` has the value of the variable `name` as its key.

| Expression | Gives |
| --- | --- |
| `m[k]` | the value at `k`; with no such key, the program stops |
| `m.get(k)` | `Option::Some { value }` with the value at `k`, or `Option::None` |
| `m.get_or(k, other)` | the value at `k`, or `other` |
| `m.has(k)` | `true` if there's a value at `k` |
| `m.set(k, v)` | a map with `v` at `k`, in place of any value there |
| `m.remove(k)` | a map without `k` |
| `m.update(k, start, change)` | a map with `change(value)` at `k`, or `change(start)` with no value there |
| `m.length()` | how many keys |
| `m.keys()`, `m.values()` | an array of them |
| `m.entries()` | an array of `{ key, value }` objects |
| `m == n` | whether they have the same keys with equal values, in any order |

## Counting and grouping

A loop that starts from `[:]` builds a map. `get_or` gives what to start each key from:

```duckstruct
let words = "the cat the dog".split(" ")
let counts = for word in words |[:]| |acc| acc.set(word, acc.get_or(word, 0) + 1)

print(counts["the"])   // 2
```

For the words there are most of, [sort](../arrays/#sorting) its entries:

```duckstruct
let words = "the cat the dog the cat".split(" ")
let counts = for word in words |[:]| |acc| acc.set(word, acc.get_or(word, 0) + 1)
let top = counts.entries().sort_by(f(e) = e.value, descending=true).slice(0, 2)

for { key, value } in top { print("${key}: ${value}") }
// the: 3
// cat: 2
```

To collect values in arrays, use `update`, which takes the array out of the map, changes it
and puts it back:

```duckstruct
let words = "cat dog horse bird".split(" ")
let by_length = for w in words |[:]| |acc| acc.update(w.length(), [], f(ws) = ws.push(w))

print(by_length[3].join(", "))   // cat, dog
```

In a native program, that adds to the array in place, however long it is. In JavaScript it
copies the array each time, which is only slow when one key has tens of thousands of values.

## Going through one

A loop over a map goes through its entries, each `{ key, value }`:

```duckstruct
let prices = ["tea": 2, "coffee": 3]

for { key, value } in prices { print("${key}: ${value}") }
// tea: 2
// coffee: 3
let total = for { value } in prices |0| |acc| acc + value
print(total)   // 5
```

Entries, `keys()` and `values()` come in the order their keys were added. Setting a key
that's there keeps its place; one that's removed and set again goes last.

## Keys that may not be there

`m[k]` is for a key that should be there, where a missing one is a bug. It stops the
program, as an index out of range does:

```text
the map has no key cy
```

For one that may not be, `m.get(k)` gives an `Option`:

```duckstruct
f age_of(ages: Map<string, number>, name) = match ages.get(name) {
  Option::Some { value } => "${name} is ${value}",
  Option::None => "no one called ${name}",
}

print(age_of(["ana": 31], "ana"))   // ana is 31
print(age_of(["ana": 31], "cy"))    // no one called cy
```

## Types

All of a map's keys have one type, and so do all of its values. The first `set` decides an
empty map's types, unless it's declared with them:

```duckstruct
let seen: Map<string, boolean> = [:]
let mixed: Map<string, number | string> = ["a": 1]

print(seen.set("a", true).length())   // 1
print(mixed.set("b", "two")["b"])     // two
```

## What can be a key

A key is a number, a string, a boolean or bytes, or an enum, struct or
[tuple](../../core-types/#tuples) whose parts are all of these. Two enum, struct or tuple
values are the same key when they're `==`:

```duckstruct
enum Suit { Clubs, Hearts }
struct Point { x: number, y: number }

let points = [Suit::Clubs: 3, Suit::Hearts: 10]
let grid = [Point { x: 0, y: 1 }: "wall"]
let cells = [(0, 1): "wall", (2, 3): "door"]

print(points[Suit::Hearts])           // 10
print(grid[Point { x: 0, y: 1 }])     // wall
print(cells[(2, 3)])                  // door
```

A map's keys can be of several types, as in `Map<string | number, boolean>`. `1` and `"1"`
are different keys; `0` and `-0` are the same one, and NaN is the same key as NaN. Arrays,
objects and other maps can't be keys.

## Other uses of the type

In a `match` or after `is`, `Map` is any map. `print` writes one as it's written in
a program, `["ana": 3]`, but `${m}` doesn't put one in a string: go through the entries.

A struct with a `Map<string, T>` field reads it from a JSON object with any keys, and writes
it as one: see [JSON](../json/#reading-into-your-own-types).

## Where they come from

`get` and `update` are written in Duckstruct, in the [prelude](../prelude/). The other
methods are built into the compiler. A program can give every map a method with its own
trait and `impl ... for Map`:

```duckstruct
trait Total { f total(self): number; }
impl Total for Map {
  f total(self) = for { value } in self |0| |acc| acc + value
}

print(["a": 1, "b": 2].total())   // 3
```
