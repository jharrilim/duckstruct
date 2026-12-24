# `Map`: looking values up by key

Status: done on both backends. [map-speed.md](map-speed.md) and
[map-layout.md](map-layout.md) are about making it faster natively.

## Goal

A program can look something up by a key that's only known when it runs: count words,
group rows, remember what's been seen. `Map<K, V>` holds values by key, works the same on
both backends, and stays fast when it's built up one key at a time.

```duckstruct nocheck
let counts = for word in text.split(" ") |[:]| |acc| acc.set(word, acc.get_or(word, 0) + 1)

for { key, value } in counts { print("${key}: ${value}") }
```

## Why arrays can't do it

Today the choices are an array of pairs or an object. An object's fields are part of its
type, so `o[k]` with a string is an error, and should stay one. An array of pairs is
searched from the start each time: in JavaScript, counting 100,000 words of which 10,000
are different took 1.8 s that way, where a `Map` takes a few milliseconds. Nor can a
program replace one element of an array, so it can't write a hash table of its own. (Since, it can:
see [array-set.md](array-set.md).)

## Using one

```duckstruct nocheck
let ages = ["ana": 31, "bo": 27]          // Map<string, number>
let older = ages.set("ana", 32)           // a new map; `ages` still says 31
print(ages["bo"])                         // 27
print(older.length())                     // 2

match ages.get("cy") {
  Option::Some { value } => print(value),
  Option::None => print("no cy"),
}

f show(m: Map<string, number>) = m.length()
let none: Map<string, number> = [:]
```

| Expression | Gives |
|---|---|
| `["a": 1, "b": 2]`, `[:]` | A map with these keys; an empty one |
| `m[k]` | The value at `k`. If there's none, the program stops, as for an index out of range |
| `m.get(k)` | `Option::Some { value }`, or `Option::None` |
| `m.get_or(k, other)` | The value at `k`, or `other` |
| `m.has(k)` | Whether there's a value at `k` |
| `m.set(k, v)` | A map with `v` at `k`, in place of any value there |
| `m.remove(k)` | A map without `k` (`m` itself when it has none) |
| `m.update(k, start, change)` | A map with `change(value)` at `k`, or `change(start)` when there's none |
| `m.length()` | How many keys |
| `m.keys()`, `m.values()` | Arrays of them, in order |
| `m.entries()` | An array of `{ key, value }`, in order |
| `for { key, value } in m` | Each entry, in order |
| `m == n` | Whether they have the same keys with equal values, in any order |

## Decisions

1. **A built-in type, `Map<K, V>`,** written like `Task<T>`: capitalised, as it takes type
   arguments. A type of the program's own called `Map` hides it, as with the prelude's.
2. **`[k: v]` writes one, and `[:]` an empty one.** Keys are expressions: `[name: 1]` has
   the value of `name` as its key, where `{ name: 1 }` has a field called `name`. Nothing
   uses a `:` in brackets today. The alternative, `Map::new()`, needs functions on types,
   which the language doesn't have, and gives no way to write entries. The same key twice
   in a literal is an error when both are known; otherwise the last one counts.
3. **Immutable, like everything else.** `set` and `remove` give a new map and leave the old
   one as it was. They update in place where nothing can tell (below).
4. **In the order keys were added.** Setting a key that's there keeps its place, and one
   removed and set again goes last. The order doesn't depend on the hash, so a program
   prints the same thing on both backends and on every run. It's what JavaScript's `Map`
   does.
5. **`m[k]` stops the program and `m.get(k)` gives an `Option`**, the choice `xs[i]` and
   `xs.get(i)` already give.
6. **Keys are numbers, strings, booleans and bytes, enums and structs of those**
   (`Color::Red` or `Point { x, y }` is a natural key), and unions of them (`1` and `"1"`
   are different keys). Anything else is an error where the
   key's type is known: a function or a task has no `==`, and arrays, objects and maps can
   wait until something needs them.
7. **Two keys are the same when they're `==`**, except that NaN is the same key as NaN.
   Otherwise a map could hold values that nothing could find. `0` and `-0` are one key,
   and so is text that's equal.
8. **All of a map's values have one type, as an array's elements do.** `[:]` fits any map,
   and the first `set` decides its types. After that a value of another type is an error,
   as it is for `push`; annotate the map (`Map<string, number | string>`) to allow more.
9. **An entry is `{ key: K, value: V }`**, an ordinary object. Loops take it apart with the
   pattern they already have, so there's no new loop syntax, and `where`, `|init| |acc, i|`
   and `break` work as they do for an array.
10. **`Map` in `is`, `match` and `impl`**, like `array`: `Map m =>` matches any map, and
    `impl Total for Map` gives every map a method. A map isn't an `object`.
11. **`print(m)` writes it as a literal,** `["ana": 3]` (it was an error at first: see
   [run-and-test.md](run-and-test.md)). `"${m}"` is still an error, as it is for an array.

### `update`, and why it's there

`m.set(k, m.get_or(k, []).push(x))` groups values, but the map still holds the array while
`push` runs, so each push copies the whole group. `m.update(k, [], f(xs) = xs.push(x))`
takes the value out of the map first. Natively nothing else then holds it, and `push`
appends in place. It's written in Duckstruct, in the prelude:

```duckstruct nocheck
f update(self, key, start, change) =
  if self.has(key) {
    let value = self[key]
    self.__emptied(key).set(key, change(value))
  } else { self.set(key, change(start)) }
```

`__emptied` is a hidden method that lets go of the value and keeps the key's place. In
JavaScript it does nothing, so grouping copies a group for each value added. That's fine
for ordinary groups: in JavaScript, putting 100,000 values into 100 groups by copying took
30 ms. It isn't for one huge group (all 100,000 in one took 3.7 s). Such a loop can build
the array as its own accumulator, which appends in place.

## The checker

- `Ty::Map(Box<Ty>, Box<Ty>)`. `[:]` is a map of `never` to `never`, which joins with any
  other map, as `[]` does with arrays.
- **Loops go through `entries()`.** The checker puts the call in, so neither backend has a
  loop over a map, except where only running the program tells what's looped over.
- **Values aren't worked out while compiling.** Constant arrays are followed element by
  element, which costs checking time and a good deal of code. A map is for keys known only
  at run time, so knowing its types is enough. Its methods have
  signatures that say all there is to know, but for `[:]`, whose types come from the first
  entry given to it. A loop over one is checked once.
- `infer_index` takes a key of the map's key type. Its errors need wording of their own:
  "this map's keys are `string`, found `number`".
- A fold from `[:]` learns its types from its body, as one from `[]` does.

## Backends

JavaScript keeps entries in an array in the order they were added, with a table from key to place.
(So did native programs, until [map-layout.md](map-layout.md).)
Removing an entry leaves a gap, and the gaps are closed up once they outnumber the entries.

### LLVM

- `Kind::Map(id)`, with the key's and value's kinds in a registry, as for arrays. The value
  is a pointer to one counted block: laid out as in
  [map-layout.md](map-layout.md). `[:]` is null.
- **A C runtime, `map.c`,** does the hashing and growing, linked only into programs that use
  a map. It doesn't know the kinds: compiled code gives it the sizes of an entry's parts and
  the generated functions for the kind (`ds_eq_`, the new `ds_hash_`, and `dup` and `drop`).
- **A loop from `[:]` may be lowered twice.** What's put in it decides its kind, which the
  checker usually knows. In a function whose parameters' types aren't known it doesn't, so
  the loop is lowered to see what its body builds, then again starting from a map of that
  kind (`Lowerer::starting_again`).
- `set`, `remove` and `__emptied` consume the map. With a count of 1 they change it in
  place, and otherwise they copy it and `dup` what it holds, as `push` does.
- A struct's hash is made of its fields', and a union's of which member it holds, too, as an
  enum's variants may have nothing else. A box's is of what's in it.
- **Text is hashed with SipHash, with a key chosen when the program starts.** A server puts
  what strangers send it into maps, and with a known hash they could choose keys that all
  collide. Since order doesn't depend on the hash, the random key can't be seen.

### JavaScript

`push` in JavaScript appends in place only in the loops `js/owned.rs` can follow, and copies
anywhere else. Copying a map costs far more: building one of 1,000 keys from 10,000 words by
copying took 260 ms, against a few for one changed in place. So maps don't rely on that
analysis. Each version of a map is a small object, and the versions share one store:

- **The newest version owns the store.** `set` changes the store, makes a new version that
  owns it, and leaves on the old one how to undo the change and a link to the new version.
- **An older version that's used again copies itself out**: it copies the newest store and
  undoes the changes on the way back to itself. After that it has a store of its own.
- Usually the old version is never used again, and is collected. Old versions point at
  newer ones and never the other way, so a map doesn't keep its past alive.

So a map built in a loop, in a recursive function or in a struct's field takes the same time
as one changed in place. A program that keeps changing the same old version pays for a copy
each time, as native does.

Keys that JavaScript would tell apart by which object they are (bytes, enums and structs)
are kept by their text: each part says what it is and how long, so that no two keys have
the same. That needs the name of the struct an instance is of, which instances otherwise
carry only where something asks, so `TyCheck::compared_structs` includes those in keys.

A prototype of this (entries, gaps and all) gave the right contents, order and length for
81,000 versions, made by setting and removing at random from versions old and new. A
million counts took 37 ms, against 21 ms for JavaScript's own `Map` changed directly.
(Natively, a million take 59 ms, and 200,000 values added to one group with `update` 9 ms.)

## JSON

`Map<string, T>` reads from an object and is written as one, with the keys in order. This
filled a real gap: an object whose keys aren't known ahead (`{ "ana": 31, "bo": 27 }`) could
only be read through `Json`. A map with any other key type has no form in JSON, which is
an error where `decode` or `encode` is written. A key repeated in the text counts once, with
its last value, as a repeated field does.

`http`'s headers and query stay arrays of pairs: the same name may come more than once.

## Steps

1. **The type and the checker:** `[k: v]` and `[:]` in the parser (with tests in
   `crates/parser/src/lib.rs`), the formatter, and the tree-sitter grammar (in its own
   repository); `Ty::Map`, annotations, the methods' signatures, `m[k]`, `for`, type tests
   and errors.
2. **JavaScript:** the store, `==`, loops. A test that keeps every version of a map while
   changing versions at random, and compares each with an array of pairs.
3. **LLVM:** `Kind::Map`, `map.c`, `dup` and `drop`, loops, `==`. The same random test; the
   memory snapshot at `live=0`; and a count of allocations showing that a loop of `set`s
   updates in place.
4. **The prelude's methods** (`get`, `get_or`, `update`) and the docs: a reference page, and
   a section in core types.
5. **Enums and structs as keys.**
6. **JSON.**

Steps 1 to 4 are one release: until both backends work, a map compiles on neither.

## Found on the way

- **`==` in JavaScript ignored which enum variant it was given.** With
  `enum Color { Red, Green }`, `c == Color::Green` was `true` for a `c` that's `Color::Red`
  when it was compared at run time, as instances carried their type's name only if
  something else in the program needed it, such as a `match`. Fixed before this was built:
  the structs a program's `==` could confuse carry it too (`TyCheck::compared_structs`).

## Later

- A `Set`. Until then, `Map<K, boolean>` and `has` do the job.
- `sort` for arrays, designed separately. `m.keys().sort()` gives a map's keys in order.
- Joining two maps: a loop with `set` does it, and says whose value wins.
