---
title: Sets
description: Values each held once, and the methods every set has.
tableOfContents:
  maxHeadingLevel: 4
---

A set holds values each once: the tags on a post, or the words a text uses. Its type is
`Set<T>`, of elements `T`. It's in the [prelude](../prelude/), so it needs no `use`. Sets are
immutable, like arrays and maps: a method that changes one returns a new set and leaves the
old one alone.

**Backends:** both.

[`xs.to_set()`](../arrays/#to_set) or [`Set::of(xs)`](#setof) makes a set of an array's
elements, and [`Set::empty()`](#setempty) an empty one. A set keeps its elements in the order
they were first added, as a map keeps its keys, and returns them with
[`to_array()`](#to_array).

```duckstruct
let tags = ["duck", "pond", "duck"].to_set()

print(tags)                   // Set {"duck", "pond"}
print(tags.length())          // 2
print(tags.has("pond"))       // true
print(tags.add("bread"))      // Set {"duck", "pond", "bread"}
print(tags.remove("duck"))    // Set {"pond"}
```

## Index

### Methods

| Name | Description |
| --- | --- |
| [`add`](#add) | Returns a set with `x` in it. |
| [`difference`](#difference) | Returns a set of the elements that aren't in `other`. |
| [`has`](#has) | Returns whether `x` is in the set. |
| [`intersect`](#intersect) | Returns a set of the elements that are in both sets. |
| [`is_subset`](#is_subset) | Returns whether every element is in `other`. |
| [`length`](#length) | Returns how many elements the set has. |
| [`remove`](#remove) | Returns a set without `x`. |
| [`to_array`](#to_array) | Returns the elements, as an array, in the order they were added. |
| [`union`](#union) | Returns a set of the elements in either set. |

### Functions

| Name | Description |
| --- | --- |
| [`Set::empty`](#setempty) | Returns a set with nothing in it. |
| [`Set::of`](#setof) | Returns a set of the elements of an array. |

## Methods

In the signatures, `T` is the type of the set's elements, so `self` is a `Set<T>`.

### `add`

```duckstruct nocheck
f add(self, x: T): Set<T>
```

Returns a set with `x` in it. A set that has it already is returned as it is, so `x` keeps its
place in the order.

```duckstruct
let tags = ["duck", "pond"].to_set()

print(tags.add("bread"))   // Set {"duck", "pond", "bread"}
print(tags.add("duck"))    // Set {"duck", "pond"}
```

### `difference`

```duckstruct nocheck
f difference(self, other: Set<T>): Set<T>
```

Returns a set of the elements that aren't in `other`.

They're in the order of `self`.

```duckstruct
let mine = ["a", "b", "c"].to_set()
let yours = ["b", "c", "d"].to_set()

print(mine.difference(yours))     // Set {"a"}
```

### `has`

```duckstruct nocheck
f has(self, x: T): boolean
```

Returns whether `x` is in the set.

That's whether some element is `== x`. It takes as long as a
map's [`has`](../maps/#has).

```duckstruct
struct Point { x: number, y: number }

let seen = [Point { x: 1, y: 2 }, Point { x: 0, y: 0 }].to_set()
print(seen.has(Point { x: 0, y: 0 }))    // true
```

### `intersect`

```duckstruct nocheck
f intersect(self, other: Set<T>): Set<T>
```

Returns a set of the elements that are in both sets.

They're in the order of `self`.

```duckstruct
let mine = ["a", "b", "c"].to_set()
let yours = ["b", "c", "d"].to_set()

print(mine.intersect(yours))      // Set {"b", "c"}
```

### `is_subset`

```duckstruct nocheck
f is_subset(self, other: Set<T>): boolean
```

Returns whether every element is in `other`. An empty set is a subset of every set.

```duckstruct
let mine = ["a", "b", "c"].to_set()
let yours = ["b", "c", "d"].to_set()

print(mine.intersect(yours).is_subset(mine))   // true
print(mine.is_subset(yours))                   // false
```

### `length`

```duckstruct nocheck
f length(self): i32
```

Returns how many elements the set has.

```duckstruct
print(["duck", "pond", "duck"].to_set().length())   // 2
```

### `remove`

```duckstruct nocheck
f remove(self, x: T): Set<T>
```

Returns a set without `x`.

```duckstruct
print(["duck", "pond"].to_set().remove("duck"))   // Set {"pond"}
```

### `to_array`

```duckstruct nocheck
f to_array(self): [T]
```

Returns the elements, as an array, in the order they were added.

There's no loop over a set itself: to go over its elements, take them as an array,
`for x in s.to_array() { ... }`.

```duckstruct
let tags = ["duck", "pond", "duck"].to_set()

for t in tags.to_array() { print(t) }   // duck, pond
```

### `union`

```duckstruct nocheck
f union(self, other: Set<T>): Set<T>
```

Returns a set of the elements in either set.

They're those of `self`, then those only `other` has.

```duckstruct
let mine = ["a", "b", "c"].to_set()
let yours = ["b", "c", "d"].to_set()

print(mine.union(yours))          // Set {"a", "b", "c", "d"}
```

## Functions

### `Set::empty`

```duckstruct nocheck
f empty(): Set<T>
```

Returns a set with nothing in it. The first element [added](#add) decides its type, as the
first `set` on `[:]` decides a map's.

```duckstruct
print(Set::empty().add(1).add(2))   // Set {1, 2}
```

### `Set::of`

```duckstruct nocheck
f of<T>(xs: [T]): Set<T>
```

Returns a set of the elements of an array.

It has each once, in the order they first appear. It's the same as [`xs.to_set()`](../arrays/#to_set).

```duckstruct
print(Set::of([3, 1, 3]))   // Set {3, 1}
```

## Notes

### What a set can hold

A set's elements are what a [map](../maps/#what-can-be-a-key)'s keys can be: numbers, strings,
booleans, bytes, and enums, structs and [tuples](../../core-types/#tuples) of them. Two
elements are the same if they're `==`, so a set of structs holds each value once:

```duckstruct
struct Point { x: number, y: number }

let seen = [Point { x: 1, y: 2 }, Point { x: 1, y: 2 }, Point { x: 0, y: 0 }].to_set()
print(seen.length())                     // 2
print(seen.has(Point { x: 0, y: 0 }))    // true
```

### Equality

`s == t` is whether two sets hold the same elements, in any order.

```duckstruct
print(["a", "b", "c"].to_set() == ["c", "b", "a"].to_set())   // true
```

### Printing and JSON

`print` writes a set as `Set {` and its elements. [JSON](../json/) has no sets, so
`json::encode` writes one as an array of its elements, and a `Set<T>` field reads from an
array, each element repeated there kept once:

```duckstruct
use json

struct Post { title: string, tags: Set<string> }

match Post::decode("{\"title\": \"Ducks\", \"tags\": [\"duck\", \"pond\", \"duck\"]}") {
  Result::Ok { value } => {
    print(value.tags)               // Set {"duck", "pond"}
    print(Post::encode(value))      // {"title":"Ducks","tags":["duck","pond"]}
  },
  Result::Err { error } => print(error.message()),
}
```

### Where it comes from

`Set` and its methods are written in duckstruct, in the [prelude](../prelude/#set): a struct
holding a map from each element to `true`, the trait `ToSet` for arrays, `Members` for
sets, and `impl Set` for `Set::of` and `Set::empty`. So a set's `has` and `add` take as long
as a map's `has` and `set`.

## See also

- [Arrays](../arrays/): [`to_set`](../arrays/#to_set), and
  [`distinct`](../arrays/#distinct) for an array of each element once.
- [Maps](../maps/): what a set is made of.
