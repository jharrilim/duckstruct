# Sequence helpers: tuples, `Set`, and the rest of the query operators

Status: built, all six steps (tuples in [tuples.md](tuples.md)).

Asked for in [jharrilim/duckstruct#66](https://github.com/jharrilim/duckstruct/issues/66), with
C#'s LINQ as the yardstick. Loops already cover much of it: `for x in xs where p { f(x) }` is
`Where` and `Select`, `|init| |acc|` is `Aggregate`, and `break` gives `First` and `Any`. Arrays
have `find`, `position`, `any`, `all`, `contains`, `slice`, `reverse`, `sort` and `sort_by`
([array-methods.md](array-methods.md)). Missing: a set, grouping, joining, pairing elements up,
flattening, and a handful of named operators that are a loop to write each time.

Pairing two values of different types needs tuples, which the language doesn't have, so they come
first. With them, `zip` and `enumerate` give `(a, b)`, and a sort key of several parts of
different types is `(d.age, d.name)`.

## The API

All on arrays, with no `use`, in the prelude:

| Method | Gives |
| --- | --- |
| `xs.enumerate()` | `[(i32, T)]`: each element after its index |
| `xs.zip(ys)` | `[(T, U)]`: the elements at each index of both, as many as the shorter has |
| `xs.flatten()` | `[T]`: an array of arrays' elements, in order |
| `xs.flat_map(f)` | `[U]`: `f(x)`'s arrays' elements, for each `x` in order |
| `xs.group_by(key)` | `Map<K, [T]>`: the elements by `key(x)`, keys in the order first seen |
| `xs.join_by(ys, key, other_key, combine)` | `[R]`: `combine(x, y)` for each `x` and `y` with `key(x) == other_key(y)` |
| `xs.min_by(key)`, `xs.max_by(key)` | `Option<T>`: the first element with the least or greatest `key(x)` |
| `xs.distinct()` | `[T]`: the elements without any `==` an earlier one |
| `xs.count(test)` | `i32`: how many elements `test` accepts |
| `xs.first()`, `xs.last()` | `Option<T>`: the first or last element |
| `xs.take_while(test)` | `[T]`: the elements before the first that `test` refuses |
| `xs.skip_while(test)` | `[T]`: the elements from the first that `test` refuses |
| `xs.chunks(n)` | `[[T]]`: the elements `n` at a time, the last chunk shorter if they don't divide |
| `xs.windows(n)` | `[[T]]`: each run of `n` elements next to each other |
| `xs.to_set()` | `Set<T>`: the elements, each once |

`sort_by(key)` takes keys of more than one part: a tuple or an array of numbers, strings and bytes,
compared part by part.

### `Set<T>`

A prelude type, over a `Map<T, boolean>`:

| | Gives |
| --- | --- |
| `xs.to_set()`, `Set::of(xs)` | a set of the elements of `xs` |
| `Set::empty()` | a set with nothing in it |
| `s.has(x)` | whether `x` is in it |
| `s.add(x)`, `s.remove(x)` | a set with `x` in it, or without it |
| `s.length()` | how many it holds |
| `s.to_array()` | its elements, in the order they were added |
| `s.union(t)`, `s.intersect(t)`, `s.difference(t)` | those in either, in both, or in `s` and not `t` |
| `s.is_subset(t)` | whether all of `s` is in `t` |
| `s == t` | whether they hold the same elements, in any order |

## Decisions

- **In the prelude, in Duckstruct.** Each is a loop or two over what arrays and maps already
  have, so both backends agree without code of their own, as for `slice` and `reverse`. Only the
  multi-key sort changes a built-in (`__order`).
- **Tuples for pairs, not objects.** `enumerate` and `zip` give `(i, x)` and `(x, y)`, taken
  apart with a pattern: `for (i, x) in xs.enumerate()`. An object, `{ index, value }`, would make
  up names for what has none; a two-element array can't hold two types.
- **`join_by`, not `join`,** as `xs.join(sep)` joins strings. It's an inner join done with a hash:
  `ys` is put in a `Map` by `other_key` once, then each `x` looks its key up. Pairs come in the
  order of `xs`, and for each `x` in the order of `ys`. Its keys are those a `Map` takes.
- **`group_by` gives a `Map`,** whose keys keep the order they're first seen, so groups come in
  the order their first element does, and each group's elements in their own order.
- **`distinct` and `Set` use `Map`'s keys:** numbers, strings, booleans, bytes, and enums, structs
  and tuples of those. `distinct` keeps the first of equal elements.
- **`min_by` and `max_by` take keys as `sort_by` does** (numbers, strings, and now tuples and
  arrays of those), and give the first of equal elements, as a stable sort's first would. They
  are built on `sort_by`'s `__order`, the indexes of the keys in order, so they agree with it
  everywhere: `nan` last both ways, and multi-key keys once step 5 is in. That sorts where a
  single pass would do; a pass that compares keys would need a third copy of the ordering rules,
  and can come later if it shows up in a profile.
- **No `Set::of` or `Set::empty`.** The language has no functions on a type without a value
  (only the built-in `Type::decode`), so the prelude can't write them. `xs.to_set()` and
  `[].to_set()` do the same; `Set::of` can come with such functions, if they're added.
  **Fixed after:** type functions ([type-functions.md](type-functions.md)) gave the prelude
  `impl Set { f of(xs); f empty() }`.
- **A `Set` prints and is JSON as its elements:** `Set {1, 2}`, and an array. Both backends know
  the prelude's set as a struct named `Set` whose one field is `__elements`, as they know
  `Option::None` by its name; a program's own `Set` has other fields, so it prints as a struct.
  `T::decode` reads a `Set<T>` field from an array (keeping a repeated element once) and
  `T::encode` writes one, as for `Option<T>`. The field's type is written `__ds_map`, so a program
  with its own `Map` doesn't change it, and `__` keeps it out of the help that lists what a
  struct has, which shows the set's methods instead.
- **`==` on sets is `==` on their maps,** which ignores order. On LLVM, a set made from `[]` has a
  map whose kinds aren't known, so two structs of one name whose fields' kinds don't meet are now
  compared field by field; and `xs == []` is `xs.length() == 0`, where it was always `false`.
- **`count(test)` takes a test,** as `any` does; `xs.length()` is the count of all. A string's
  `count(t)` is another trait's, on another type, as `get` is on arrays and maps.
- **`chunks(n)` and `windows(n)`** round `n` toward zero, as `slice` rounds its positions (the
  same as down for every `n` that gives any). Below 1, or `nan`, there are none (`[]`), as `slice`
  never fails. `windows(n)` of fewer than `n` elements is `[]`. `chunks` keeps `n` to the length,
  so `i + n` can't overflow an `i32` for an `n` like `1e300`.
- **`join_by` is a hash join:** `ys` goes into a `Map` from key to its elements once, and each
  element of `xs` looks its key up, with `get_or(k, [])` so an element with no partner adds
  nothing. (Indexing the map after `has` lowered badly on LLVM when `ys` was a literal `[]`,
  whose map has no known element kind.)
- **`take_while` and `skip_while`** are named for what `break` and `where` already do, as the
  issue asks: `take_while` stops at the first element refused, where `where` would go on.
- **Multi-key sorting** compares keys part by part, the first that differs deciding, and a key
  that runs out first being less (as strings are). Each part is a number or a string, and parts at
  the same place must be the same kind. `descending` turns the whole order round. One direction
  per part is left for later: `(d.age, d.name)` with `age` descending is two stable sorts, as now.
  `nan` goes after any number at its place, either way, as it does alone. The checker orders known
  keys this way (`array_order_evaluate`), JavaScript compares them part by part (`compareKeys`),
  and LLVM sorts by each part in turn, the last first, with `sort.c`'s stable sort of numbers or
  strings, which needed no change. An array key's places past its end sort by a stand-in, then
  by whether the key reaches that place. Its errors say which rule a key breaks: parts that
  don't line up, or tuples of different lengths.
- **Eager, as loops are.** `xs.zip(ys).enumerate()` makes each array in turn; LINQ is lazy, and an
  iterator type would be another design. The docs say so: in a hot path, write the pipeline as one
  `for ... where ... |init| |acc|` loop, which makes no array between steps.

## Tests

- Each operator on both backends, with its edges: empty arrays, one element, a `zip` of unequal
  lengths, `chunks` and `windows` with `n` of 0, 1, the length and more, `min_by` of ties, and
  `join_by` with repeated keys on both sides. Inputs read as the program runs, so neither the
  checker nor the backends see constants.
- `Set` algebra, and sets of structs and of tuples.
- Multi-key sorting checked against two stable sorts, on random arrays of tuples and of arrays.

## Steps

1. **Tuples** ([tuples.md](tuples.md)).
2. **The core operators** (built): `enumerate`, `zip`, `flatten`, `flat_map`, `group_by`, `join_by`,
   `min_by`, `max_by`, `distinct`, `count`, `first`, `last`, `take_while`, `skip_while`.
3. **`Set`** and `to_set`, with its reference page (built).
4. **`chunks` and `windows`** (built).
5. **Multi-key sorting** (built): `__order` with tuple and array keys, in `sort.c`, the JavaScript
   runtime and the checker.
6. **Docs** (built): each step's went in with it (the arrays page's sections, a Sets page); last,
   a section on chaining and when one loop does better, and one mapping LINQ's names to these.
