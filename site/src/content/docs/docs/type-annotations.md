---
title: Type Annotations
description: Optional types for when you want something strict or want to say what you mean.
---

Duckstruct infers types without any help, and functions accept anything that has
what they use. When you want a stricter contract, or want to state what you
expect, you can write types with `name: Type`. Annotations are optional
everywhere except struct fields, and code without them works exactly as before.
[Type inference](../concepts/type-inference/) explains how types are worked out without
them.

## Where annotations go

```duckstruct
struct Point {
  x: number,
  y: number,
}

f dist2(p: { x: number, y: number }): number {
  p.x * p.x + p.y * p.y
}

let origin: Point = Point { x: 0, y: 0 }
let inc: f(number): number = f(x: number): number = x + 1
let { x, y }: Point = Point { x: 3, y: 4 }

print(dist2(Point { x: x, y: y }))   // 25
print(inc(41))                     // 42
```

| Position | Example |
|---|---|
| Struct fields | `struct Point { x: number, y: number = 0 }` |
| Function parameters | `f dist2(p: Point, scale)` |
| Return types | `f area(s): number { ... }`, `f twice(x): number = x * 2` |
| Parameters that are patterns | `f add((a, b): (number, number)) = a + b` (the whole pattern) |
| Lambdas | `f(x: number): number = x + 1` |
| `let` | `let total: number = sum(xs)` |
| Destructuring | `let { x, y }: Point = p` (the whole pattern) |
| Trait signatures | `f area(shape, scale: number): number;` |

## Types

| Type | Meaning |
|---|---|
| `number`, `string`, `boolean` | A value of that kind. |
| `array`, `object`, `Map` | Any array, any object, any map. |
| `Point` | An instance of struct `Point` (from another module: `shapes::Point`). |
| `{ x: number, y: number }` | A *shape*: any value with these fields. |
| `[number]` | An array whose every element is a number. |
| `(number, string)` | A [tuple](../core-types/#tuples) of a number and then a string; `(number,)` of one number. |
| `Map<string, number>` | A [map](../reference/maps/) of string keys to number values. |
| `number \| string` | A value that's either: a number or a string (a *union*). |
| `Area` | Any value whose type implements trait `Area` (see [traits as types](../functions-and-traits/#traits-as-types)). |
| `f(number, string): boolean` | A function with those parameter and return types. |
| `_` | A part left unsaid, worked out as for a parameter without an annotation: `f(_): boolean` is a function of one parameter that gives a boolean. |

## What gets checked

- **A struct type takes that struct.** A `Point` parameter accepts
  `Point { ... }`, not an object that merely has `x` and `y`. Structs are
  nominal.
- **A shape type takes anything with those fields**, struct instances included.
  Shapes are structural, like duck constraints, but written down.
- **An annotated parameter keeps its type.** Using a field or method its type
  doesn't declare is an error, instead of something the compiler learns about the
  parameter.
- **Array types check every element.** A `[number]` parameter accepts `[1, 2]` and
  `[]`, but not `[1, "a"]`. Inside, each element is a `number`, and pushing anything
  else onto it is an error.
- **A union type takes a value of any of its types.** `x: number | string` accepts
  `1` and `"a"`, but not `true`. A value of a union type fits only where every one of
  its types does: a `number | string` can't be passed as a `number`.
- **A function type checks calls of it.** Calling a parameter `h: f(string): number`
  checks the arguments against `string`, and the result is a `number`, so
  `h("a") + 1` is checked, and `?` or `.await` work on a result declared `Result` or
  `Task`. The same goes for a struct field declared with a function type.
- **Return types** check what the body produces.
- **`let` annotations** check the value. The variable keeps the value's own, more
  precise type: in `let n: number = 1 + 2`, the compiler still knows `n` is `3`.
  An array, a map or a set takes anything it's declared to hold: after
  `let all: [number | string] = [1]`, `all.push("a")` is fine.
- **Trait signatures** are inherited by every implementation; an implementation
  that writes its own annotation must agree with the trait.

For example, these are compile errors:

```duckstruct fails
struct Point {
  x: number,
  y: number,
}

let p = Point { x: 1 }                  // missing field `y` in `Point`
let q: Point = { x: 1, y: 2 }           // `q` is declared `Point`
f getx(p: { x: number }) { p.z }            // `p` has no field `z`
f label(n: number): string { n }            // returns `number`, not `string`
f grow(xs: [number]) { xs.push("a") }       // `xs` holds numbers
f half(x: number | string): number { x }    // `x` may be a string
```

## Union types

A value can have one of several types without any annotation: an `if`/`else` whose
branches give different types, or an array mixing kinds of value. Its type is then a
union, like `number | string`:

```duckstruct
f label(n) { if n > 1 { "many" } else { n } }   // number | string

let items = [1, "two", 3]                        // [number | string]
for item in items print(item)
```

Anything that works on every member works on the union: printing it, comparing it with
`==`, passing it where any of its types is accepted. Group a union inside another type
with parentheses: `[(f(): number) | string]`.

[Unions and narrowing](../concepts/unions-and-narrowing/) explains where unions come from,
what the checker does with them and what they are in a running program.

## Type tests and narrowing

`x is T` asks whether a value has type `T`, where `T` is `number`, `string`, `boolean`,
`array`, `object`, `Map`, a struct name or a trait name. In an `if` testing a variable, the
first branch sees the variable as the tested type and the `else` branch sees what's
left:

```duckstruct
struct Point { x: number }
trait Named { f name(v): string }
impl Named for Point { f name(p) { "point" } }

f describe(v: number | string | Point) {
  if v is number { print(v + 1) }
  else { if v is string { print(v + "!") } else { print(v.x) } }
}

f label(v) { if v is Named { v.name() } else { "unnamed" } }

describe(Point { x: 1 })
print(label(Point { x: 2 }))
```

Tests combine with `&&`, `||` and `!`. The right side of `&&` already sees the left
side's narrowing, and an `if` sees what its whole condition says:

```duckstruct
f big(v: number | string) { v is number && v > 10 }
f shout(v: number | string | boolean) {
  if v is number || v is boolean { "not text" } else { v + "!" }
}
print(big(20))
print(shout("hey"))
```

`match` is an expression that picks the first case whose type the value has. Each case
is a type (or several, joined by `|`), optionally followed by a name for the value, then
`=>` and the case's value; `_` matches anything:

```duckstruct
struct Point { x: number }

f describe(v: number | string | Point) {
  match v {
    number => v * 2,
    string s => s + "!",
    Point p => p.x,
  }
}

print(describe(21))
print(describe("hi"))
print(describe(Point { x: 3 }))
```

When the matched value is a variable, each case sees it narrowed, as with `is`. The
cases must cover every type the value can have (add `_` for the rest): a missing one is
an error, and a case that can never match, or comes after cases that match everything,
is a warning. When the value's type isn't known until runtime and no case matches it,
the program stops with an error.

A case can also take the value apart with a pattern after its type, the way `let` does,
or be an array pattern on its own, which only an array matches. An array pattern
matches arrays with at least as many elements as it names, so a shorter array goes on
to the next case; `[]` matches only the empty array. `...rest` binds the elements
between the names before and after it (and a bare `...` skips them), so
`[first, ..., last]` matches any array of at least two. `[]` and `[first, ...rest]`
together cover every array:

```duckstruct
struct Point { x: number, y: number }

f summary(v: Point | [number]) {
  match v {
    Point { x, y: height } => "point " + x + "," + height,
    [first, ...middle, last] => first + " to " + last + " via " + middle.length(),
    [only] => "just " + only,
    [] => "empty",
  }
}

f total(xs: [number]) = match xs {
  [] => 0,
  [first, ...rest] => first + total(rest),
}

print(summary(Point { x: 1, y: 2 }))
print(summary([7]))
print(summary([]))
print(total([1, 2, 3]))
```

A case can also be a literal value, which matches a value equal to it, and any case can
add a guard with `where`: when the guard is false, the value goes on to the next case.

```duckstruct
f reply(command: string) {
  match command {
    "quit" => "bye",
    "help" => "commands: quit, help, say ...",
    string s where s.starts_with("say ") => s.slice(4),
    string s => "unknown: " + s,
  }
}

print(reply("help"))
print(reply("say hello"))
```

With `|` between them, a case matches any of its values, as it does any of its types. In a
pattern, a `|` is never the [bitwise or](../syntax/#bitwise-operators) of two integers:

```duckstruct
f days(month: number) = match month {
  4 | 6 | 9 | 11 => 30,
  2 => 28,
  _ => 31,
}

print(days(9))   // 30
print(days(12))  // 31
```

Values go with values and types with types, so `0 | string` is an error: write a case for
each. For several types with one pattern, write the pattern once, after them all:
`Shape::Circle | Shape::Square { size } => size`.

Literal cases never cover a whole type (there's always another number or string), so a
`match` with them still needs a case for the type, or `_`; `true` and `false` together
do cover `boolean`. A case with a guard doesn't cover anything either.

Literal values can also go inside a pattern, where the part of the value there must
equal them (or one of them: `Shape { kind: "circle" | "disc", size }`). Like a guard, they make the case match only some values of its type:

```duckstruct
struct Shape { kind: string, size: number }

f area(s: Shape) {
  match s {
    Shape { kind: "circle", size } => 3 * size * size,
    Shape { kind: "square", size } => size * size,
    _ => 0,
  }
}

f axis(point: [number]) {
  match point {
    [0, y] => "on the y axis at " + y,
    [x, 0] => "on the x axis at " + x,
    _ => "elsewhere",
  }
}

print(area(Shape { kind: "square", size: 3 }))
print(axis([0, 4]))
```

A part of a pattern can also name a type, followed by a name or a pattern for the part,
as a case does. The case matches only when the part has that type, so this is how to
look inside an enum held in a field:

```duckstruct
enum Shape { Circle { radius: number }, Square { side: number } }
struct Labeled { label: string, shape: Shape }

f describe(l: Labeled) {
  match l {
    Labeled { label, shape: Shape::Circle { radius } } => label + ": circle of " + radius,
    Labeled { label, shape: Shape::Square s } => label + ": square of " + s.side,
  }
}

print(describe(Labeled { label: "a", shape: Shape::Circle { radius: 2 } }))
print(describe(Labeled { label: "b", shape: Shape::Square { side: 3 } }))
```

The same works in an array pattern (`[Shape::Circle { radius }, ...]`). The cases
together must still cover every value, looking inside fields: the two above cover every
`Labeled`, and without the second the error would say it doesn't cover
`Labeled { shape: Shape::Square }`. Literal values in fields count the same way, so
one case with `on: true` and another with `on: false` cover a boolean field `on`. Only cases without a guard, and
without values or types inside an array pattern, count.

A `let` can't check values, since it has no next case to go to: `let [0, y] = point` is
an error, and so is a part with a type. Use `match`.

A test that the type already answers, like `1 is number`, is decided when compiling.
Types that would need a value's contents inspected (`[number]`, shapes, function types)
can't be tested.

## Notes

- Type names (`number`, `string`, ...) aren't reserved words, so
  `Point { x: number }` gives `x` the value of a variable named `number`.
- A trait type checks that a struct or primitive value has an `impl` of the trait;
  objects are duck-typed and fit when they have its methods.
