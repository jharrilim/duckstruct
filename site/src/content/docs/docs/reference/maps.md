---
title: Maps
description: Looking values up by key, and the methods every map has.
tableOfContents:
  maxHeadingLevel: 4
---

A map holds values by key: how often each word comes up, or a user by their name. Its type
is `Map<K, V>`, of keys `K` and values `V`. Its methods are built in, so they need no `use`.
Maps are immutable, like arrays: a method that changes one returns a new map and leaves the
old one alone.

**Backends:** both.

`[key: value]` writes a map, and `[:]` one with nothing in it. A key is an expression, so
`[name: 1]` has the value of the variable `name` as its key. `m[k]` is the value at `k`, and
stops the program when there's none: see [Keys that may not be there](#keys-that-may-not-be-there).

```duckstruct
let ages = ["ana": 31, "bo": 27]
let older = ages.set("ana", 32)

print(ages["ana"])      // 31
print(older["ana"])     // 32
print(older.length())   // 2
```

## Index

### Methods

| Name | Description |
| --- | --- |
| [`entries`](#entries) | Returns the keys and values, as an array of `{ key, value }` objects. |
| [`get`](#get) | Returns the value at `key`, if there's one. |
| [`get_or`](#get_or) | Returns the value at `key`, or `other` when there's none. |
| [`has`](#has) | Returns whether there's a value at `key`. |
| [`keys`](#keys) | Returns the keys, as an array. |
| [`length`](#length) | Returns how many keys the map has. |
| [`remove`](#remove) | Returns a map without `key`. |
| [`set`](#set) | Returns a map with `value` at `key`, in place of any value there. |
| [`update`](#update) | Returns a map with the value at `key` changed by `change`. |
| [`values`](#values) | Returns the values, as an array. |

## Methods

In the signatures, `K` is the type of the map's keys and `V` that of its values, so `self` is a
`Map<K, V>`.

### `entries`

```duckstruct nocheck
f entries(self): [{ key: K, value: V }]
```

Returns the keys and values, as an array of `{ key, value }` objects.

They're in [order](#order).

A `for` loop over the map itself goes through the same entries: see
[Going through one](#going-through-one). As an array, they can be sorted, as here for the words
there are most of:

```duckstruct
let words = "the cat the dog the cat".split(" ")
let counts = for word in words |[:]| |acc| acc.set(word, acc.get_or(word, 0) + 1)
let top = counts.entries().sort_by(f(e) = e.value, descending=true).slice(0, 2)

for { key, value } in top { print("${key}: ${value}") }
// the: 3
// cat: 2
```

### `get`

```duckstruct nocheck
f get(self, key: K): Option<V>
```

Returns the value at `key`, if there's one.

That's `Option::Some { value }` with it, or `Option::None`.

It's for a key that may not be there; `m[k]` is for one that should be. See
[Keys that may not be there](#keys-that-may-not-be-there).

```duckstruct
f age_of(ages: Map<string, number>, name) = match ages.get(name) {
  Option::Some { value } => "${name} is ${value}",
  Option::None => "no one called ${name}",
}

print(age_of(["ana": 31], "ana"))   // ana is 31
print(age_of(["ana": 31], "cy"))    // no one called cy
```

### `get_or`

```duckstruct nocheck
f get_or(self, key: K, other: V): V
```

Returns the value at `key`, or `other` when there's none.

It's what to start each key from in a loop that builds a map from `[:]`, as here, counting
words:

```duckstruct
let words = "the cat the dog".split(" ")
let counts = for word in words |[:]| |acc| acc.set(word, acc.get_or(word, 0) + 1)

print(counts["the"])            // 2
print(counts.get_or("duck", 0)) // 0
```

### `has`

```duckstruct nocheck
f has(self, key: K): boolean
```

Returns whether there's a value at `key`.

```duckstruct
let ages = ["ana": 31]

print(ages.has("ana"))   // true
print(ages.has("cy"))    // false
```

### `keys`

```duckstruct nocheck
f keys(self): [K]
```

Returns the keys, as an array.

They're in [order](#order).

```duckstruct
print(["tea": 2, "coffee": 3].keys())   // ["tea", "coffee"]
```

### `length`

```duckstruct nocheck
f length(self): i32
```

Returns how many keys the map has.

```duckstruct
print(["tea": 2, "coffee": 3].length())   // 2
```

### `remove`

```duckstruct nocheck
f remove(self, key: K): Map<K, V>
```

Returns a map without `key`. A map without it already is returned as it is.

```duckstruct
print(["tea": 2, "coffee": 3].remove("tea"))   // ["coffee": 3]
```

### `set`

```duckstruct nocheck
f set(self, key: K, value: V): Map<K, V>
```

Returns a map with `value` at `key`, in place of any value there.

A key that's there keeps its place in the [order](#order); a new one goes last. The first
`set` on `[:]` decides its [types](#types), unless it's declared with them.

```duckstruct
let ages = ["ana": 31, "bo": 27]

print(ages.set("ana", 32))   // ["ana": 32, "bo": 27]
print(ages.set("cy", 40))    // ["ana": 31, "bo": 27, "cy": 40]
```

### `update`

```duckstruct nocheck
f update(self, key: K, start: V, change: f(V): V): Map<K, V>
```

Returns a map with the value at `key` changed by `change`.

The new value is `change(value)`, or `change(start)` when there's no value at `key`.

It takes the value out of the map, changes it and puts it back, which suits collecting values
in arrays. In a native program, that adds to the array in place, however long it is. In
JavaScript it copies the array each time, which is only slow when one key has tens of
thousands of values.

```duckstruct
let words = "cat dog horse bird".split(" ")
let by_length = for w in words |[:]| |acc| acc.update(w.length(), [], f(ws) = ws.push(w))

print(by_length[3].join(", "))   // cat, dog
```

### `values`

```duckstruct nocheck
f values(self): [V]
```

Returns the values, as an array.

They're in the [order](#order) of their keys.

```duckstruct
print(["tea": 2, "coffee": 3].values())   // [2, 3]
```

## Notes

### Keys that may not be there

`m[k]` is for a key that should be there, where a missing one is a bug. It stops the
program, as an index out of range does:

```text
the map has no key cy
```

For one that may not be, [`get`](#get) returns an `Option`, [`get_or`](#get_or) a value to
use instead, and [`has`](#has) whether it's there.

### Going through one

A loop over a map goes through its entries, each `{ key, value }`:

```duckstruct
let prices = ["tea": 2, "coffee": 3]

for { key, value } in prices { print("${key}: ${value}") }
// tea: 2
// coffee: 3
let total = for { value } in prices |0| |acc| acc + value
print(total)   // 5
```

### Order

Entries, [`keys`](#keys) and [`values`](#values) come in the order their keys were added.
Setting a key that's there keeps its place; one that's removed and set again goes last.

### Types

All of a map's keys have one type, and so do all of its values. The first [`set`](#set)
decides an empty map's types, unless it's declared with them:

```duckstruct
let seen: Map<string, boolean> = [:]
let mixed: Map<string, number | string> = ["a": 1]

print(seen.set("a", true).length())   // 1
print(mixed.set("b", "two")["b"])     // two
```

In a `match` or after `is`, `Map` is any map.

### What can be a key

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

### Equality

`m == n` is whether two maps have the same keys with equal values, in any order.

### Printing and JSON

`print` writes a map as it's written in a program, `["ana": 3]`, but `${m}` doesn't put one in
a string: go through the entries.

A struct with a `Map<string, T>` field reads it from a JSON object with any keys, and writes
it as one: see [JSON](../json/#reading-into-your-own-types).

### Where they come from

[`get`](#get) and [`update`](#update) are written in duckstruct, in the
[prelude](../prelude/). The other methods are built into the compiler. A program can give
every map a method with its own trait and `impl ... for Map`:

```duckstruct
trait Total { f total(self): number; }
impl Total for Map {
  f total(self) = for { value } in self |0| |acc| acc + value
}

print(["a": 1, "b": 2].total())   // 3
```

## See also

- [Maps](../../core-types/#maps): writing maps.
- [Arrays](../arrays/): `group_by`, which makes a map of arrays, and
  [sorting](../arrays/#sort_by) a map's entries.
- [Sets](../sets/): keys without values.
- [Chaining array methods](../../../guide/array-pipelines/): grouping, then summing and sorting
  what's grouped.
