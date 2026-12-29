---
title: Core Types and Collections
description: Numbers, strings, booleans, bytes, arrays, objects, structs and literal types.
---

You don't have to write types in Duckstruct: the compiler works out what every
value is, and how every parameter is used, as it type-checks your program. (You
can write them when you want to; see [Type Annotations](../type-annotations/).)

## Numbers, strings and booleans

A whole number written without a decimal point (`42`) is an `i32`, and one with a
decimal point (`0.5`) is an `f64`. Strings are written in double quotes, with the
escapes below. Booleans are `true` and `false`.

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

### Escapes

A backslash in a string starts an escape:

| Escape | Character |
| --- | --- |
| `\n`, `\t`, `\r` | A newline, a tab, a carriage return |
| `\0` | NUL, the character 0 |
| `\\`, `\"`, `\$` | A backslash, a quote, a `$` that doesn't start a value |
| `\xNN` | The ASCII character with the hex code `NN`, from `\x00` to `\x7f` |
| `\u{N}` | The Unicode character `N`, one to six hex digits, from `\u{0}` to `\u{10ffff}` |

Any other escape is a compile error, pointing at it: `"C:\data"` is a mistake, not a
backslash and a `d`, so write `"C:\\data"`. A string is UTF-8, so `\x80` to `\xff` are
errors too (alone they aren't characters): write `\u{e9}` for `é`, or use a
[byte literal](#bytes) for raw bytes. A NUL is a character like any other, in both backends.

```duckstruct
print("say \"hi\"")                        // say "hi"
print("\x41\u{e9}\u{1F986}")              // Aé🦆
print("ustar\0".length())                 // 6
print("\0".to_bytes().to_array())          // [0]
```

### Number types

The number types are `i8`, `i16`, `i32` and `i64` (signed integers), `u8`, `u16`, `u32`
and `u64` (unsigned integers), and `f16`, `bf16`, `f32` and `f64` (floating point).
`number` stands for any of them. A suffix names a literal's type, and `_` can separate digits:

```duckstruct
let small = 255u8
let big = 9_000_000_000i64
let ratio = 1.5f32
```

An `e` and a power of ten can follow a number, which makes it a float: `1e30`, `2.5e-3`, `1e3f32`.
One too large for its type, like `1e400`, is an error.

Whole numbers can be written in hex after `0x` and in binary after `0b`, with a suffix
and `_` too: `0xff` is 255, and `0b1010_0000u8` is a `u8` of 160.

A literal without a suffix takes the type it meets: in `small + 1` the `1` is a `u8`, and
in `0.5 * 2` the `2` is an `f64`. Left to itself, a whole number is an `i32` (an `i64`,
then a `u64`, if it doesn't fit) and a decimal, or one with an exponent, is an `f64`.

Two numbers of different types don't mix: `small + big` is an error. Convert one with
`as`, which works as Rust's does: a float to an integer is rounded toward zero and held
to the integer's range, and an integer to a smaller one keeps its low bits.

```duckstruct
let small = 255u8
let big = 9_000_000_000i64
print(small as i64 + big)   // 9000000255
print(2.9 as i32)           // 2
print(300 as u8)            // 44
print(7 / 2)                // 3
```

Nor do they mix in one value, whichever way it's put together: in an array or a map, by adding two
arrays, or from the branches of an `if`. Convert them to one type, or say that it holds any
`number`, which natively is an `f64`:

```duckstruct
f measured(count: i32, size: f64) {
  // [count, size] is an error: `i32` and `f64` don't mix
  let sizes = [count as f64, size]
  let any: [number] = [count, size]
  print(sizes)   // [2, 0.5]
  print(any)     // [2, 0.5]
}
measured(2, 0.5)
```

An `f64` holds whole numbers exactly up to 2^53 (about 9 * 10^15), so convert to an `i64` to keep larger
ones as they are. A literal is never a problem: in `[0, size]` the `0` is an `f64`.

Integer `/` rounds toward zero (`7 / 2` is `3`), and `%` takes the sign of its left side.
An integer result that doesn't fit its type, or an integer divided by zero, stops the
program; when the values are known while compiling, it's a compile error instead.

`f16` and `bf16` are 16-bit floats, for storing many numbers compactly (a model's weights,
say) rather than for working with: `f16` is IEEE 754's half precision (about 3 digits, up
to 65504), and `bf16` keeps an `f32`'s range with fewer digits (about 2, up to about
3.4e38). Arithmetic on them gives the exact result rounded to the type, as for the others:

```duckstruct
let h = 0.1f16
let w = 0.1bf16
print(h)              // 0.0999755859375
print(w)              // 0.10009765625
print(h * 3.0)        // 0.2998046875
print(w as f32)       // 0.10009765625
print(70000 as f16)   // Infinity
```

A float's bits, as IEEE 754 lays them out, are an unsigned integer: `x.to_bits()` gives an
`f64`'s 64 as a `u64`, an `f32`'s 32 as a `u32`, and an `f16`'s or `bf16`'s 16 as a `u16`.
`f64::from_bits(b)`, `f32::from_bits(b)`, `f16::from_bits(b)` and `bf16::from_bits(b)` turn
them back. That's how a binary format writes a float:

```duckstruct
let bits = 0.5.to_bits()
print(bits.to_hex())                                   // 3fe0000000000000
print(f64::from_bits(bits))                            // 0.5
print(1.5f32.to_bits().to_hex())                       // 3fc00000
print(f32::from_bits(0x40490fdbu32))                   // 3.1415927410125732
print(f64::from_bits(0x7ff0000000000000u64))           // Infinity
```

An integer's `to_bits` are those of the `f64` it is. Every NaN's are the one NaN with only
its quiet bit set (`0x7ff8000000000000`, or `0x7fc00000` for an `f32`, `0x7e00` for an
`f16` and `0x7fc0` for a `bf16`), as its other bits
aren't the same on every machine. `to_bits` comes from the prelude.

### Values in strings

`${...}` in a string puts a value in its place. The value can be any expression that
gives a string, a number or a boolean, or a type that implements
[`ToString`](../reference/prelude/#tostring). It's written as `print` writes it.

```duckstruct
let name = "Ada"
let count = 3

print("${name} has ${count} messages")     // Ada has 3 messages
print("half of that is ${count / 2}")     // half of that is 1
print("more than two: ${count > 2}")      // more than two: true
print("cost: \$${count * 2}")              // cost: $6
```

`\$` writes a `$` that doesn't start a value. An array or an object can't go in a
string directly: put in the parts of it you want, like `${xs.length()}` or `${p.x}`.

Strings have methods for taking them apart, such as `s.length()`, `s.split(",")` and
`s.trim()`: see [Strings](../reference/strings/) for all of them.

## Bytes

`bytes` is raw data: numbers from 0 to 255, such as a file holds before anything says
it's text. A byte literal is a string with a `b` right before it:

```duckstruct
let request = b"GET / HTTP/1.0\r\n\r\n"
let magic = b"\x89PNG\r\n"
let accented = b"é"       // its UTF-8 bytes: 195, 169
let empty = b""

print(magic.length())     // 6
print(accented[0])        // 195
print(request + empty == request)   // true
```

A byte literal has a string's [escapes](#escapes), but `\xNN` is any byte, from `\x00`
to `\xff`, and there's no `\u{N}`. Other characters give their UTF-8 bytes. Any other escape is an error, since
a typo in binary data shouldn't quietly become a different byte, and so is `${...}`:
join bytes with `+` instead. (`b "x"`, with a space, is a name `b` and then a string.)

Bytes aren't text: they can't be printed or put in a string until the program says
how, with `b.to_text()`, `b.to_text_lossy()` or `b.to_hex()`. See
[Bytes](../reference/bytes/) for their methods, and [`file`](../reference/file/) for
reading and writing them.

## Regex literals

`re"..."` is a pattern, compiled once and checked as the program is compiled: a mistake in
it is a compile error. Its backslashes are the pattern's own, so `re"\d+\.\d+"` needs no
doubling, and only `\"` is different, a `"` in the pattern. It's a `Regex` from the
[`regex`](../reference/regex/) module, which needs no `use` for this:

```duckstruct
let version = re"(\d+)\.(\d+)"

print(version.is_match("v1.20"))                    // true
print(version.replace_all("v1.20", "$2 of $1"))     // v20 of 1
```

## Arrays

Array literals use `[ ... ]`. Arrays are immutable: `push` returns a new array
with the element added, [`set`](../reference/arrays/#set) one with an element replaced, and both
leave the original alone.

```duckstruct
let xs = [1, 2, 3]
let more = xs.push(4)

print(xs.length())     // 3
print(more.length())   // 4
print(xs.set(0, 9))    // [9, 2, 3]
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

As in Rust, `xs[i]` is for an index that should be there, where one that isn't is
a bug. For an index that may not be an element's, `xs.get(i)` gives an `Option`
instead of stopping the program.

Loop over an array with `for` (see [Syntax Basics](../syntax/#loops)):

```duckstruct
let total = for x in [1, 2, 3] |0| |acc| acc + x
print(total)   // 6
```

Arrays have methods too, such as `xs.length()`, `xs.get(i)` and `xs.find(keep)`: see
[Arrays](../reference/arrays/) for all of them.

## Maps

A map holds values by key. `[key: value]` writes one and `[:]` an empty one; its type is
`Map<K, V>`:

```duckstruct
let ages: Map<string, number> = ["ana": 31, "bo": 27]
let older = ages.set("ana", 32)

print(ages["ana"])             // 31
print(older["ana"])            // 32
print(ages.get_or("cy", 0))    // 0

for { key, value } in ages { print("${key} is ${value}") }
// ana is 31
// bo is 27
```

Maps are immutable: `set` gives a new one. `ages[key]` stops the program when there's no
such key, and `ages.get(key)` gives an `Option` instead. See [Maps](../reference/maps/) for
the other methods, and for what can be a key.

## Tuples

A tuple holds a fixed number of values, each of its own type, without names: `(a, b)`. Its
type is written the same way, `(i32, string)`, and its elements are read by position, from
`.0`:

```duckstruct
let point = (3, "three")
print(point.0 + 1)   // 4
print(point.1)       // three
print(point)         // (3, "three")

f divide(a: i32, b: i32): (i32, i32) = (a / b, a % b)
let (quotient, rest) = divide(7, 2)
print(quotient)      // 3
print(rest)          // 1
```

A tuple of one element is written with a comma, `(a,)`, as `(a)` is `a` in brackets.
Tuples nest, `t.1.0` reading inside one, and are immutable, as arrays are.

A tuple's type is exact: `(i32, string)` is a tuple of an `i32` and then a string, and no
other length. Two are `==` when their elements are, one by one, and a tuple of keys can
be a [map](#maps)'s key: `[(0, 0): "start"]`. As JSON, a tuple is an array of that many
elements.

`match` takes a tuple apart by position, so two values can be matched together. Every
combination has to be covered:

```duckstruct
f both(a: Option<i32>, b: Option<i32>): string = match (a, b) {
  (Option::Some { value: x }, Option::Some { value: y }) => "both: ${x + y}",
  (Option::Some { value }, Option::None) => "first: ${value}",
  (Option::None, Option::Some { value }) => "second: ${value}",
  (Option::None, Option::None) => "neither",
}

print(both(Option::Some { value: 1 }, Option::None))   // first: 1
```

Reach for a [struct](#structs) when the parts deserve names, and a tuple for a pair that's
clear from where it's used: a function's two results, or an element with its index.

## Objects

An object literal is written `{ key: value, ... }`, and `{}` is the empty object.
Fields are read with `.`, and fields can hold any value, including other objects and
functions.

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
type (one with a [default](#default-values) can be left out); a missing, extra or mistyped field is a compile error. Right after `if`,
`match` or `for ... in`, the `{` starts the body, so a struct literal there needs
brackets: `if p == (Point { x: 3, y: 4 }) { ... }`. A struct instance
still works anywhere a function only needs its fields (see
[duck constraints](../functions-and-traits/#duck-constraints)), and traits can be
implemented for structs (see [Traits](../functions-and-traits/#traits)).

A struct can be used above its definition, so a file can start with what matters most:

```duckstruct
f origin(): Point = Point { x: 0, y: 0 }
print(origin().x)

struct Point { x: number, y: number }
```

Its [defaults](#default-values) can't be used there by code that runs before the definition,
since a default can use what's defined ahead of its struct. No two structs, enums or traits at a file's
top level can have the same name.

A struct, enum or trait can be defined in a function, or in any other block, with its `impl`s. Only that
block can name it, though its values can go anywhere, and another function may have one of the same name:

```duckstruct
f average(numbers) {
  struct Sum { total: number, count: number }
  impl Sum {
    f add(self, n): Sum = Sum { total: self.total + n, count: self.count + 1 }
  }
  let sum = for n in numbers |Sum { total: 0.0, count: 0.0 }| |sum| { sum.add(n) }
  sum.total / sum.count
}

print(average([1.0, 2.0, 6.0]))   // 3
```

Only a type of the top level can be [read from JSON](../reference/json/) or a database's rows.

### Fields without names

A struct can have its fields' types alone, in brackets: a tuple struct. It's built by its name, like a call, and its
fields are read by position, as a [tuple](#tuples)'s are:

```duckstruct
struct Meters(f64)
struct Pair<A, B>(A, B)

let height = Meters(2.5)
print(height)       // Meters(2.5)
print(height.0)     // 2.5

let Meters(m) = height
let Pair(name, count) = Pair("ducks", 3)
print("${m} ${name} ${count}")   // 2.5 ducks 3

f total(Meters(a), Meters(b)) = Meters(a + b)
print(total(height, Meters(1)))   // Meters(3.5)
```

It suits one value that shouldn't be mixed up with others of its type: a `Meters` isn't a number, nor a struct of
another name. When the parts deserve names, give them some. A pattern gives each field a name, or `_`, so it has as many
parts as the struct has fields. It can be in a `let`, a `for`, a parameter or a `match`.

- It has at least one field, and none can have a [default](#default-values).
- `Meters` alone isn't a function: to give one, write `f(x) = Meters(x)`.
- As [JSON](../reference/json/#reading-into-your-own-types), one with a single field is that value, and others are an array.

### Changing some fields

A value never changes, so `p` with another `x` is a new `Point`. `...p`, before the fields that differ, gives all the others:

```duckstruct
struct Point { x: number, y: number, name: string = "" }

let p = Point { x: 3, y: 4, name: "p" }
print(Point { ...p, x: 9 })             // Point { x: 9, y: 4, name: "p" }
print(Point { ...p, x: 0, y: p.y * 2 })   // Point { x: 0, y: 8, name: "p" }
```

- It comes first, and there's only one. Any expression can follow the `...`, and is worked out once: `Point { ...points[0], x: 1 }`.
- It has to be the same struct, not another with those fields, nor an object. For an enum it's the same variant, so check which it is first:
  `match shape { Shape::Circle => Shape::Circle { ...shape, r: 1 }, ... }`.
- It gives every field that isn't written, so no [default](#default-values) is used.
- It does what writing `y: p.y, name: p.name` does, and takes as long. What's in the fields isn't copied: see
  [Immutability](../concepts/immutability/).

An [object](../syntax/#objects) takes a `...` too, and can have fields that what it's made from doesn't.

### Default values

A field can have a default, after `=`. A struct literal that leaves the field out gets it:

```duckstruct
struct Options {
  name: string,
  retries: number = 3,
  tags: [string] = [],
}

let o = Options { name: "ducks" }
print(o.retries)         // 3
print(o.tags.length())   // 0
print(Options { name: "geese", retries: 0 }.retries)   // 0
```

When every field has one, the struct can be built with nothing: `Options {}`.

- A default is any expression of the field's type, checked where it's written. It can use
  whatever a function written next to the struct could, but not the struct's other fields,
  and it can't `await`.
- It's worked out each time a literal leaves the field out, after the fields the literal
  gives, and not at all when the literal gives the field.
- Only a struct literal uses it. Reading a struct from JSON
  ([`decode`](../reference/json/#reading-into-your-own-types)) or a database row still
  needs every field.
- An enum variant's fields can't have defaults.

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

A variant's fields can go [without names](#fields-without-names) too, so that each `match` picks its own:

```duckstruct
enum Reading {
  Celsius(number),
  Range(number, number),
  Broken,
}

f show(r: Reading): string = match r {
  Reading::Celsius(degrees) => "${degrees} degrees",
  Reading::Range(low, high) => "${low} to ${high}",
  Reading::Broken => "no reading",
}

print(show(Reading::Range(3, 9)))   // 3 to 9
```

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

let p = Pair { first: 1, second: "a" }   // a Pair<i32, string>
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
[Compile-time evaluation](../concepts/compile-time-evaluation/) covers how far this goes.

```duckstruct
let answer = 6 * 7   // its type is 42
print(answer)
```

A struct's fields keep the values they're given, also in the functions it's passed to:
in `f area(c) = c.r * c.r`, `area(Circle { r: 3 })` is `9`. A field declared with a type
wider than its value's (a `number | string` holding `1`, an array of handlers) is read
as its declared type.
