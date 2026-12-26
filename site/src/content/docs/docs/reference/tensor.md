---
title: tensor
description: Numbers with a shape, such as matrices, and what's worked out with them, from adding and multiplying to sums along a dimension.
tableOfContents:
  maxHeadingLevel: 4
---

Numbers with a shape: a matrix of 128 rows by 256, or a stack of 4 of those. Neural networks, images and
statistics are worked out with them, mostly by multiplying matrices.

```duckstruct nocheck
use tensor::{ Tensor }
```

**Backends:** both. `tensor` is a builtin module: `use tensor::...` means this one, not a `tensor.ds`
of your own. A native program uses all that its processor has. JavaScript is for small ones, see
[In JavaScript](#in-javascript).

```duckstruct
use tensor::{ Tensor }

let t = Tensor::new([1.0, 2.0, 3.0, 4.0, 5.0, 6.0], [2, 3])      // 2 rows of 3

print(t.shape())                                // [2, 3]
print(t.at(1).numbers())                        // [4, 5, 6]
print(t.add(t).numbers())                       // [2, 4, 6, 8, 10, 12]
print(t.matmul(t.transpose()).numbers())        // [14, 32, 32, 77]
print(t.sum_along(1).numbers())                 // [6, 15]
```

## Index

### Types

| Name | Description |
| --- | --- |
| [`Tensor`](#tensor) | Numbers of one type, with a shape. |

## Types

### `Tensor`

```duckstruct nocheck
pub opaque struct Tensor<T>        // T: a number
```

Numbers of one type, with a shape. The shape is how many there are along each dimension: `[2, 3]` is 2
rows of 3, and `[4, 2, 3]` is 4 of those. `[]` is one number, and a dimension may be 0, which is no numbers.

Any type of number will do, but only an `f32` or an `f64` can be multiplied with
[`matmul`](#tensormatmul). Which one a tensor has is in what it's made from: see
[Numbers written in a program](#numbers-written-in-a-program).

Like every value a tensor never changes: each method returns another one.

#### `Tensor.add`

```duckstruct nocheck
f add(self, other: Tensor<T>): Tensor<T>
f add(self, other: T): Tensor<T>
```

Returns each number plus the one of `other` in the same place, or plus `other` where that's a number.

The shapes may differ where one of them can be repeated: see [Shapes that differ](#shapes-that-differ).

**Stops the program** when they don't fit, or a sum of integers overflows.

```duckstruct
use tensor::{ Tensor }

let t = Tensor::new([1.0, 2.0, 3.0, 4.0], [2, 2])

print(t.add(10.0).numbers())                    // [11, 12, 13, 14]
print(t.add(Tensor::new([10.0, 20.0], [2])).numbers())      // [11, 22, 13, 24]
print(t.add(Tensor::new([10.0, 20.0], [2, 1])).numbers())   // [11, 12, 23, 24]
```

#### `Tensor.argmax`

```duckstruct nocheck
f argmax(self, d: i32): Tensor<i32>
```

Returns which is the largest along dimension `d`, counted from 0. If several are, it's the first. That
dimension is then 1.

**Stops the program** when there's no dimension `d`, or there are no numbers along it.

```duckstruct
use tensor::{ Tensor }

let scores = Tensor::new([0.1, 0.7, 0.2, 0.5, 0.3, 0.2], [2, 3])

print(scores.argmax(1).numbers())               // [1, 0]
```

#### `Tensor.at`

```duckstruct nocheck
f at(self, i: i32): Tensor<T>
```

Returns part `i` along the first dimension, without that dimension: a row of a matrix, or a matrix of a stack.

It's not a copy: see [What's shared](#whats-shared).

**Stops the program** when there's no part `i`.

#### `Tensor.div`

```duckstruct nocheck
f div(self, other: Tensor<T>): Tensor<T>
f div(self, other: T): Tensor<T>
```

Returns each number divided by the one of `other` in the same place, or by `other` where that's a number.

The shapes may differ as for [`add`](#tensoradd).

**Stops the program** when they don't fit, or an integer is divided by 0.

#### `Tensor::filled`

```duckstruct nocheck
f filled(shape: [i32], x: T): Tensor<T>
```

Returns a tensor of `shape` with `x` everywhere.

**Stops the program** when a dimension is below 0, or that's more than 2,147,483,647 numbers.

#### `Tensor::from`

```duckstruct nocheck
f from(shape: [i32], work: f([i32]): T): Tensor<T>
```

Returns a tensor of `shape`, each number being what `work` returns for its place. A place has an index for
each dimension, such as `[1, 0]`.

**Stops the program** when a dimension is below 0, or that's more than 2,147,483,647 numbers.

```duckstruct
use tensor::{ Tensor }

let ones = Tensor::from([3, 3], f(at) = if at[0] == at[1] { 1.0 } else { 0.0 })

print(ones.numbers())                           // [1, 0, 0, 0, 1, 0, 0, 0, 1]
```

#### `Tensor.get`

```duckstruct nocheck
f get(self, place: [i32]): T
```

Returns the number at `place`, which has an index for each dimension: `t.get([1, 2])`.

To go through many, take them from [`numbers`](#tensornumbers), which is quicker.

**Stops the program** when there's no such place.

#### `Tensor.length`

```duckstruct nocheck
f length(self): i32
```

Returns how many numbers there are in all.

#### `Tensor.map`

```duckstruct nocheck
f map<U>(self, work: f(T): U): Tensor<U>
```

Returns what `work` returns for each number, in the same shape. They can be of another type: that's how to convert a tensor.

```duckstruct
use math::{ Math }
use tensor::{ Tensor }

let t = Tensor::new([-1.0, 0.0, 4.0], [3])

print(t.map(f(x) = x.max(0.0)).numbers())       // [0, 0, 4]
print(t.map(f(x) = x as f32).sum())             // 3
```

#### `Tensor.matmul`

```duckstruct nocheck
f matmul(self, other: Tensor<T>): Tensor<T>        // T: f32 or f64
```

Returns the product of two matrices: `[n, k]` by `[k, m]` is `[n, m]`. Each number is a row of `self` with a
column of `other`, multiplied one by one and added up.

With more dimensions, the last two are the matrices, and those before are stacks of them. `other` has the
same stacks, for each to be multiplied by its own, or none, for all to be multiplied by that one.

The last digits may differ from one processor to another: see [The last digits](#the-last-digits).

**Stops the program** when `self` doesn't have as many columns as `other` has rows, when the stacks differ, or when
either has fewer than two dimensions. Two arrays are multiplied with [`dot`](../arrays/#dot).

```duckstruct
use tensor::{ Tensor }

let points = Tensor::new([1f32, 0f32, 0f32, 1f32, 2f32, 2f32], [3, 2])
let turn = Tensor::new([0f32, 1f32, -1f32, 0f32], [2, 2])

print(points.matmul(turn).numbers())            // [0, 1, -1, 0, -2, 2]
```

#### `Tensor.max`

```duckstruct nocheck
f max(self): T
```

Returns the largest number of all.

**Stops the program** when there are none.

#### `Tensor.max_along`

```duckstruct nocheck
f max_along(self, d: i32): Tensor<T>
```

Returns the largest numbers along dimension `d`, which is then 1.

**Stops the program** when there's no dimension `d`, or there are no numbers along it.

#### `Tensor.mul`

```duckstruct nocheck
f mul(self, other: Tensor<T>): Tensor<T>
f mul(self, other: T): Tensor<T>
```

Returns each number times the one of `other` in the same place, or times `other` where that's a number. The
product of matrices is [`matmul`](#tensormatmul).

The shapes may differ as for [`add`](#tensoradd).

**Stops the program** when they don't fit, or a product of integers overflows.

#### `Tensor::new`

```duckstruct nocheck
f new(numbers: [T], shape: [i32]): Tensor<T>
```

Returns `numbers` in `shape`, one row after another.

**Stops the program** when the shape isn't of as many numbers, or a dimension is below 0.

#### `Tensor.numbers`

```duckstruct nocheck
f numbers(self): [T]
```

Returns the numbers as an array, one row after another.

#### `Tensor.repeat`

```duckstruct nocheck
f repeat(self, shape: [i32]): Tensor<T>
```

Returns the numbers repeated to make `shape`. Each dimension that's 1 is repeated, and so is the whole
where `shape` has more dimensions in front. The others have to be the same.

**Stops the program** when `shape` can't be made so.

```duckstruct
use tensor::{ Tensor }

let row = Tensor::new([1, 2], [2])

print(row.repeat([3, 2]).numbers())                    // [1, 2, 1, 2, 1, 2]
print(row.reshape([2, 1]).repeat([2, 3]).numbers())    // [1, 1, 1, 2, 2, 2]
```

#### `Tensor.reshape`

```duckstruct nocheck
f reshape(self, shape: [i32]): Tensor<T>
```

Returns the same numbers, in the same order, in another shape. It's not a copy.

**Stops the program** when the shape isn't of as many numbers.

#### `Tensor.shape`

```duckstruct nocheck
f shape(self): [i32]
```

Returns how many numbers there are along each dimension.

#### `Tensor.slice`

```duckstruct nocheck
f slice(self, start: i32, end: i32): Tensor<T>
```

Returns the parts from `start` up to, not including, `end` along the first dimension: some rows of a matrix.

It's not a copy: see [What's shared](#whats-shared). For a part along another dimension, [`swap`](#tensorswap)
it with the first.

**Stops the program** when they aren't all there, or `end` is below `start`.

#### `Tensor.sub`

```duckstruct nocheck
f sub(self, other: Tensor<T>): Tensor<T>
f sub(self, other: T): Tensor<T>
```

Returns each number less the one of `other` in the same place, or less `other` where that's a number.

The shapes may differ as for [`add`](#tensoradd).

**Stops the program** when they don't fit, or a difference of integers overflows.

#### `Tensor.sum`

```duckstruct nocheck
f sum(self): T
```

Returns all the numbers added up, 0 when there are none.

**Stops the program** when a sum of integers overflows.

#### `Tensor.sum_along`

```duckstruct nocheck
f sum_along(self, d: i32): Tensor<T>
```

Returns the sums along dimension `d`, which is then 1. So they fit what they're the sums of, to divide it by them.

**Stops the program** when there's no dimension `d`, or a sum of integers overflows.

```duckstruct
use tensor::{ Tensor }

let t = Tensor::new([1.0, 3.0, 2.0, 2.0], [2, 2])

print(t.sum_along(0).numbers())                 // [3, 5]
print(t.sum_along(1).shape())                   // [2, 1]
print(t.div(t.sum_along(1)).numbers())          // [0.25, 0.75, 0.5, 0.5]
```

#### `Tensor.swap`

```duckstruct nocheck
f swap(self, a: i32, b: i32): Tensor<T>
```

Returns the numbers with dimensions `a` and `b` swapped: what was at `[i, j, k]` is at `[k, j, i]` after `swap(0, 2)`.

**Stops the program** when there's no such dimension.

#### `Tensor.transpose`

```duckstruct nocheck
f transpose(self): Tensor<T>
```

Returns the numbers with the last two dimensions swapped: each matrix's rows are its columns.

**Stops the program** when there are fewer than two dimensions.

## Notes

### Shapes that differ

`add`, `sub`, `mul` and `div` take two tensors of one shape. One of them may also be smaller, where
[`repeat`](#tensorrepeat) would make it the shape of the other. Dimensions are matched from the last:

| `self` | `other` | Result |
| --- | --- | --- |
| `[2, 3]` | `[2, 3]` | `[2, 3]` |
| `[2, 3]` | `[3]` | `[2, 3]`: the same row to each |
| `[2, 3]` | `[2, 1]` | `[2, 3]`: a number for each row |
| `[3]` | `[2, 3]` | `[2, 3]` |
| `[2, 3]` | `[2]` | stops the program: 2 isn't 3 |
| `[3]` | `[3, 1]` | stops the program |

The last is where this isn't as in NumPy, which repeats both and returns `[3, 3]`. That's mostly a
mistake, so one of the two has to have the result's shape. `repeat` one of them if you mean it.

### Numbers written in a program

`Tensor::new([1.0, 2.0], [2])` is of `f64`s, and `Tensor::new([1, 2], [2])` of `i32`s, as those arrays are. For
`f32`s, say so in the numbers (`1f32`), or convert with [`map`](#tensormap). A declared type doesn't reach
them: `let t: Tensor<f32> = Tensor::new([1.0], [1])` is an error.

A number that's put with a tensor is what the tensor has: `t.add(1)` adds an `f32` to `f32`s.

### What's shared

`at`, `slice` and `reshape` share the numbers of the tensor they're of, and take no time however large it
is. So a small part keeps all of them in memory while it's in use. A copy of the part's own is
`Tensor::new(part.numbers(), part.shape())`.

The others make a new tensor.

`==` isn't for tensors: a part may differ from a tensor made of the same numbers. Compare their `numbers()` and
their `shape()`.

### The last digits

Floats are rounded at each step, so what order they're added in changes the last digits. `matmul`, `sum` and `sum_along`
add in the order that's quickest on the processor the program runs on. So two machines may differ in the last digits, as with
other libraries for this. On one machine a program returns the same each time.

`max`, `max_along` and `argmax` go from the first to the last, and `NaN` is never larger than another number:
one that comes first is returned, and one that comes later is passed over.

### In JavaScript

It's for a page's small examples: matrices are multiplied with plain loops, many times slower than in a native program.

A function that's given to `map` or `from` doesn't know which type of number it has there. Its `/` of integers has a
fraction, its integers don't stop at an overflow, and `f32`s aren't rounded to one, as in `div` too.

## See also

- [`dot`](../arrays/#dot) of two arrays.
- [`rows`](../rows/), for a collection that rows are added to, and compared with another.
- [`stats`](../stats/), for means, medians and spreads of arrays.
- [The language model example](https://github.com/jharrilim/duckstruct/tree/main/examples/language-model), which learns with it.
