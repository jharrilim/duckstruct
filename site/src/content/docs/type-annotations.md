---
title: Type Annotations
description: Optional types for when you want something strict or want to say what you mean.
---

Duckstruct infers types without any help, and functions accept anything that has
what they use. When you want a stricter contract, or want to state what you
expect, you can write types with `name: Type`. Annotations are optional
everywhere except struct fields, and code without them works exactly as before.

## Where annotations go

```duckstruct
struct Point {
  x: number,
  y: number,
}

f dist2(p: { x: number, y: number }): number {
  p.x * p.x + p.y * p.y
}

let origin: Point = new Point { x: 0, y: 0 }
let inc: f(number): number = f(x: number): number = x + 1
let { x, y }: Point = new Point { x: 3, y: 4 }

print(dist2(new Point { x: x, y: y }))   // 25
print(inc(41))                     // 42
```

| Position | Example |
|---|---|
| Struct fields | `struct Point { x: number, y: number }` |
| Function parameters | `f dist2(p: Point, scale)` |
| Return types | `f area(s): number { ... }`, `f twice(x): number = x * 2` |
| Lambdas | `f(x: number): number = x + 1` |
| `let` | `let total: number = sum(xs)` |
| Destructuring | `let { x, y }: Point = p` (the whole pattern) |
| Trait signatures | `f area(shape, scale: number): number;` |

## Types

| Type | Meaning |
|---|---|
| `number`, `string`, `boolean` | A value of that kind. |
| `array`, `object` | Any array, any object. |
| `Point` | An instance of struct `Point` (from another module: `shapes::Point`). |
| `{ x: number, y: number }` | A *shape*: any value with these fields. |
| `[number]` | An array whose every element is a number. |
| `f(number, string): boolean` | A function with those parameter and return types. |

## What gets checked

- **A struct type takes that struct.** A `Point` parameter accepts
  `new Point { ... }`, not an object that merely has `x` and `y`. Structs are
  nominal.
- **A shape type takes anything with those fields**, struct instances included.
  Shapes are structural, like duck constraints, but written down.
- **An annotated parameter keeps its type.** Using a field or method its type
  doesn't declare is an error, instead of something the compiler learns about the
  parameter.
- **Array types check every element.** A `[number]` parameter accepts `[1, 2]` and
  `[]`, but not `[1, "a"]`. Inside, each element is a `number`, and pushing anything
  else onto it is an error.
- **Return types** check what the body produces.
- **`let` annotations** check the value. The variable keeps the value's own, more
  precise type: in `let n: number = 1 + 2`, the compiler still knows `n` is `3`.
- **Trait signatures** are inherited by every implementation; an implementation
  that writes its own annotation must agree with the trait.

For example, these are compile errors:

```duckstruct fails
struct Point {
  x: number,
  y: number,
}

let p = new Point { x: 1 }                  // `new Point` is missing field `y`
let q: Point = new { x: 1, y: 2 }           // `q` is declared `Point`
f getx(p: { x: number }) { p.z }            // `p` has no field `z`
f label(n: number): string { n }            // returns `number`, not `string`
f grow(xs: [number]) { xs.push("a") }       // `xs` holds numbers
```

## Notes

- Type names (`number`, `string`, ...) aren't reserved words, so
  `new Point { x: number }` gives `x` the value of a variable named `number`.
- A trait name isn't a type yet: "any value implementing `Area`" is future work.
