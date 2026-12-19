---
title: Sets
description: Values each held once, and the methods every set has.
---

A set holds values each once: the tags on a post, or the words a text uses. Its type is
`Set<T>`, of elements `T`. Sets are immutable, like arrays and maps: a method that changes
one gives a new set and leaves the old one alone.

```duckstruct
let tags = ["duck", "pond", "duck"].to_set()

print(tags)                   // Set {"duck", "pond"}
print(tags.length())          // 2
print(tags.has("pond"))       // true
print(tags.add("bread"))      // Set {"duck", "pond", "bread"}
print(tags.remove("duck"))    // Set {"pond"}
```

`xs.to_set()` or `Set::of(xs)` makes a set of an array's elements, and `Set::empty()` an
empty one. A set
keeps its elements in the order they were first added, as a map keeps its keys, and gives
them back with `to_array()`.

| Expression | Gives |
| --- | --- |
| `xs.to_set()`, `Set::of(xs)` | a set of the elements of the array `xs` |
| `Set::empty()` | a set with nothing in it |
| `s.has(x)` | `true` if `x` is in the set |
| `s.add(x)` | a set with `x` in it; one that has it already is unchanged |
| `s.remove(x)` | a set without `x` |
| `s.length()` | how many elements |
| `s.to_array()` | an array of the elements, in the order they were added |
| `s.union(t)` | a set of the elements in `s` or `t`: those of `s`, then those only `t` has |
| `s.intersect(t)` | a set of the elements in both, in the order of `s` |
| `s.difference(t)` | a set of the elements of `s` that aren't in `t`, in the order of `s` |
| `s.is_subset(t)` | `true` if every element of `s` is in `t` |
| `s == t` | whether they hold the same elements, in any order |

## Combining sets

```duckstruct
let mine = ["a", "b", "c"].to_set()
let yours = ["b", "c", "d"].to_set()

print(mine.union(yours))          // Set {"a", "b", "c", "d"}
print(mine.intersect(yours))      // Set {"b", "c"}
print(mine.difference(yours))     // Set {"a"}
print(mine.intersect(yours).is_subset(mine))   // true
print(mine == ["c", "b", "a"].to_set())          // true
```

## What a set can hold

A set's elements are what a [map](../maps/)'s keys can be: numbers, strings, booleans,
bytes, and enums, structs and [tuples](../../core-types/#tuples) of them. Two elements are
the same if they're `==`, so a set of structs holds each value once:

```duckstruct
struct Point { x: number, y: number }

let seen = [Point { x: 1, y: 2 }, Point { x: 1, y: 2 }, Point { x: 0, y: 0 }].to_set()
print(seen.length())                     // 2
print(seen.has(Point { x: 0, y: 0 }))    // true
```

To go over a set's elements, take them as an array: `for x in s.to_array() { ... }`.

## Printing and JSON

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

## Where it comes from

`Set` and its methods are written in Duckstruct, in the [prelude](../prelude/): a struct
holding a map from each element to `true`, the trait `ToSet` for arrays, `Members` for
sets, and `impl Set` for `Set::of` and `Set::empty`. So a set's `has` and `add` take as long as a map's `has` and `set`.
