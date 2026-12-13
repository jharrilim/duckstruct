---
title: Core Types and Collections
description: Numbers, strings, booleans, arrays, objects, structs and literal types.
---

You don't have to write types in Duckstruct: the compiler works out what every
value is, and how every parameter is used, as it type-checks your program. (You
can write them when you want to; see [Type Annotations](../type-annotations/).)

## Numbers, strings and booleans

Numbers are 64-bit floating point, written as integers or decimals. Strings are
written in double quotes, with `\n` (newline), `\t` (tab), `\"` (a quote) and `\\` (a
backslash) as escapes. Booleans are `true` and `false`.

```duckstruct
let half = 0.5
let total = half * 7
let name = "Duck" + "struct"
let big = total > 3

print(total)   // 3.5
print(name)    // Duckstruct
print(big)     // true
```

Numbers print the way JavaScript prints them (`3.5`, `120`,
`0.30000000000000004`), with either backend.

### Values in strings

`${...}` in a string puts a value in its place. The value can be any expression that
gives a string, a number or a boolean; numbers and booleans are written as `print`
writes them.

```duckstruct
let name = "Ada"
let count = 3

print("${name} has ${count} messages")     // Ada has 3 messages
print("half of that is ${count / 2}")     // half of that is 1.5
print("more than two: ${count > 2}")      // more than two: true
print("cost: \$${count * 2}")              // cost: $6
```

`\$` writes a `$` that doesn't start a value. An array or an object can't go in a
string directly: put in the parts of it you want, like `${xs.length()}` or `${p.x}`.

## String methods

Strings have methods for taking them apart. Lengths and positions count characters, so
text beyond ASCII works as you'd expect:

```duckstruct
let word = "héllo🦆"

print(word.length())            // 6
print(word.slice(1, 4))         // éll
print(word.slice(5))            // 🦆
print(word.index_of("l"))       // 2
print(word.contains("llo"))     // true
print("a,b,c".split(",").length())   // 3
print("  hi \n".trim())         // hi
print("ab".repeat(3))           // ababab
print(word.to_uppercase())      // HÉLLO🦆
for c in "duck".chars() print(c)
```

| Method | Gives |
|---|---|
| `s.length()` | how many characters |
| `s.slice(start, end)` | the characters from `start` up to `end`; `end` can be left out |
| `s.index_of(t)` | where `t` first starts, or `-1` |
| `s.contains(t)`, `s.starts_with(t)`, `s.ends_with(t)` | whether it does |
| `s.split(sep)` | the pieces between each `sep` (the characters, when `sep` is `""`) |
| `s.chars()` | the characters, as an array |
| `s.trim()` | the string without spaces, tabs or newlines at either end |
| `s.repeat(n)` | `n` copies joined together |
| `s.to_uppercase()`, `s.to_lowercase()` | the string in upper or lower case |

Positions are rounded down and kept within the string, so `slice` never fails:
`"abc".slice(1, 100)` is `"bc"`, and a negative position means the start.

Case conversion follows Unicode's rules for every language, the same everywhere rather
than for a particular locale. A character can become more than one: `"Straße"` in upper
case is `"STRASSE"`. Each character is converted on its own, so a Greek `Σ` at the end
of a word lowercases to `σ`, not the final form `ς`.

## Arrays

Array literals use `[ ... ]`. Arrays are immutable: `push` returns a new array
with the element added, and leaves the original alone.

```duckstruct
let xs = [1, 2, 3]
let more = xs.push(4)

print(xs.length())     // 3
print(more.length())   // 4
```

`xs[i]` is the element at index `i`, counting from 0:

```duckstruct
let xs = [10, 20, 30]
let pair = [1, "one"]

print(xs[0] + xs[2])   // 40
print(pair[1] + "!")   // one!
```

An index written in the program is checked when it compiles: `xs[3]` here is an
error, since the last element is at 2, and so are `xs[-1]` and `xs[0.5]`. With a
written index, the element has its own type, so `pair[1]` is a string. Any other
index is checked when the program runs, which stops with why when the index isn't
an element's:

```text
index 5 is out of range: the array's length is 3
```

For an index that may not be an element's, `xs.get(i)` gives an `Option`
instead of stopping the program: `Option::Some { value }` with the element, or
`Option::None`.

```duckstruct
f describe(o: Option<number>) = match o {
  Option::Some { value } => "got " + value,
  Option::None => "nothing",
}
let xs = [10, 20, 30]

print(describe(xs.get(1)))   // got 20
print(describe(xs.get(5)))   // nothing
```

As in Rust, `xs[i]` is for an index that should be there, where one that isn't is
a bug, and `xs.get(i)` for one that may not be. To look for an element by what it
holds, use `find` or `position` below.

Loop over an array with `for` (see [Syntax Basics](../syntax/#loops)):

```duckstruct
let total = for x in [1, 2, 3] |0| |acc, i| acc + x
print(total)   // 6
```

### Searching an array

Every array has four methods for searching it. Each one takes a function that
tests an element, and stops at the first element that settles the answer:

| Method | Gives |
| --- | --- |
| `xs.find(keep)` | `Option::Some { value }` with the first element `keep` accepts, or `Option::None` |
| `xs.position(keep)` | `Option::Some { value }` with that element's index, or `Option::None` |
| `xs.any(test)` | `true` if `test` accepts some element |
| `xs.all(test)` | `true` if `test` accepts every element |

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

When the array is known as the program is compiled, so are these methods' results: the
checker works out that `xs.any(big)` is `true`, and warns about a `match` case that can't
happen, as for any other value it knows.

They come from the prelude's `Search` trait, written in Duckstruct with
[`break`](../syntax/#leaving-a-loop-early), as `impl Search for array`. A
program can give arrays methods the same way, with its own trait and
`impl ... for array`. A program that defines its own `Search` (or its own
`Option`) keeps its own, and arrays then don't have these methods.

## Objects

An object literal is written `{ key: value, ... }`. Fields are read with `.`,
and fields can hold any value, including other objects and functions.

```duckstruct
let point = { x: 3, y: 4 }
let labeled = { at: point, label: "home" }

print(labeled.at.x)
print(labeled.label)
```

## Structs

A struct is a named set of fields, each with a type:

```duckstruct
struct Point {
  x: number,
  y: number,
}

let p = Point { x: 3, y: 4 }
print(p.x * p.y)
```

`Point { ... }` must give exactly the declared fields, each of its declared
type; a missing, extra or mistyped field is a compile error. Right after `if`,
`match` or `for ... in`, the `{` starts the body, so a struct literal there needs
brackets: `if p == (Point { x: 3, y: 4 }) { ... }`. A struct instance
still works anywhere a function only needs its fields (see
[duck constraints](../functions-and-traits/#duck-constraints)), and traits can be
implemented for structs (see [Traits](../functions-and-traits/#traits)).

## Enums

An enum is a value that's one of several variants, each with its own fields or none:

```duckstruct
enum Shape {
  Circle { radius: number },
  Square { side: number },
  Empty,
}

f area(s: Shape) {
  match s {
    Shape::Circle { radius } => 3 * radius * radius,
    Shape::Square { side } => side * side,
    Shape::Empty => 0,
  }
}

print(area(Shape::Circle { radius: 2 }))
print(area(Shape::Empty))
print(Shape::Empty is Shape)
```

A variant with fields is built like a struct (`Shape::Square { side: 3 }`), and one
without is a value on its own (`Shape::Empty`). Each variant is a struct of its own, and
the enum's name stands for any of them: in annotations, in `match`, and with `is`. A
`match` on an enum must cover every variant (or have `_`). A trait `impl` for an enum
covers all of its variants. Error messages write a value that can be any of an enum's
variants by the enum's name (`Shape`, `Result<number, string>`), and one that can only be
some of them by those variants.

`Result` and `Option` are enums every program has; see [Errors](../errors/).

## Generic types

A struct or enum can take type parameters, written in angle brackets after its name, and
use them as field types:

```duckstruct
struct Pair<A, B> { first: A, second: B }
enum Option<T> { Some { value: T }, None }

f swap(p) = Pair { first: p.second, second: p.first }
f describe(o: Option<number>) {
  match o {
    Option::Some { value } => "got " + value,
    Option::None => "nothing",
  }
}

let p = Pair { first: 1, second: "a" }   // a Pair<number, string>
print(swap(p).first)                     // a
print(describe(Option::Some { value: 3 }))
print(describe(Option::None))
```

The type arguments are only written in types, like `Option<number>` above; a struct
literal works them out from its fields. A variant without fields, like `Option::None`,
fits any of its enum's types.

## Functions

Functions are values: they can be stored in variables and fields, passed to other
functions and returned from them. See
[Functions and Traits](../functions-and-traits/).

## Literal types

The compiler tracks values it can work out ahead of time, not just their kind:
the type of `1 + 2` is `3`, and the type of `"a"` is `"a"`. That lets it check
more precisely, and fold such expressions into their result when compiling
(unless evaluating them has side effects, like printing).

```duckstruct
let answer = 6 * 7   // its type is 42
print(answer)
```
