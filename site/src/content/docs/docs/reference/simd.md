---
title: simd
description: Vectors of 2 to 16 floats that a processor works with at once, for the loops that the compiler can't make quick by itself.
tableOfContents:
  maxHeadingLevel: 4
---

Vectors: a few floats that a processor works with at once, for the loops that the compiler can't make
quick by itself.

```duckstruct nocheck
use simd::{ f32x4, f32x8, f32x16, f64x2, f64x4, f64x8 }
```

**Backends:** native only. See [Targets](../../cli/#targets). `simd` is a builtin module: `use simd::...`
means this one, not a `simd.ds` of your own.

```duckstruct
use simd::{ f32x8 }

let v = f32x8::load([1, 2, 3, 4, 5, 6, 7, 8, 9], 1)
print(v)                          // f32x8 { 2, 3, 4, 5, 6, 7, 8, 9 }
print(v * f32x8::splat(10))       // f32x8 { 20, 30, 40, 50, 60, 70, 80, 90 }
print((v * v).sum())              // 284
```

A program with them runs on any processor of its kind: see [Which processors](#which-processors).

## Index

### Methods

| Name | Description |
| --- | --- |
| [`at`](#at) | Returns the number at index `i`, from 0. |
| [`load`](#load) | Returns the vector of the numbers of `xs` from index `at` on. |
| [`mul_add`](#mul_add) | Returns the vector times `by`, plus `plus`, in each place. |
| [`splat`](#splat) | Returns a vector that has `x` in every place. |
| [`store`](#store) | Returns `xs` with the vector's numbers in place of its own from index `at` on. |
| [`sum`](#sum) | Returns the vector's numbers added up. |

### Types

| Name | Description |
| --- | --- |
| [`f32x16`](#f32x16) | 16 `f32`s. |
| [`f32x4`](#f32x4) | 4 `f32`s. |
| [`f32x8`](#f32x8) | 8 `f32`s. |
| [`f64x2`](#f64x2) | 2 `f64`s. |
| [`f64x4`](#f64x4) | 4 `f64`s. |
| [`f64x8`](#f64x8) | 8 `f64`s. |

## Methods

Every type has these. `V` is the vector's type, `T` is the type of its numbers, and `N` is how many it
has: for `f32x8` they're `f32x8`, `f32` and 8. `load` and `splat` are called on the type, as
`f32x8::load(xs, 0)`. What operators do is in [Operators](#operators).

### `at`

```duckstruct nocheck
f at(self, i: i32): T
```

Returns the number at index `i`, from 0.

It's for looking at a few of them. Taking all of a vector's numbers out one by one is slower than not
having one.

**Stops the program** when `i` is below 0, or `N` or more.

### `load`

```duckstruct nocheck
f load(xs: [T], at: i32): V
```

Returns the vector of the numbers of `xs` from index `at` on.

Any `at` is as good as another: it needn't be a multiple of `N`.

**Stops the program** when `xs` doesn't have `N` numbers there. A loop does what's left at an array's end one by
one: see [An array's last numbers](#an-arrays-last-numbers).

### `mul_add`

```duckstruct nocheck
f mul_add(self, by: V, plus: V): V
```

Returns the vector times `by`, plus `plus`, in each place.

It does in one instruction what `v * by + plus` does in two, where the processor has one for it. That rounds each result
once, where `*` and `+` round it twice. Elsewhere it does those: on an older processor, and in a function that's made for
[any processor](#which-processors). So its last digits can differ from one to another, as those of [`dot`](../arrays/#dot) can.
`v * by + plus` is the same everywhere.

```duckstruct
use simd::{ f32x4 }

let v = f32x4::load([1, 2, 3, 4], 0)
print(v.mul_add(f32x4::splat(10), f32x4::splat(0.5)))   // f32x4 { 10.5, 20.5, 30.5, 40.5 }
```

### `splat`

```duckstruct nocheck
f splat(x: T): V
```

Returns a vector that has `x` in every place.

An operator takes two vectors, so this is how to use one with a number: `v * f32x8::splat(2)`.

### `store`

```duckstruct nocheck
f store(self, xs: [T], at: i32): [T]
```

Returns `xs` with the vector's numbers in place of its own from index `at` on.

Like [`set`](../arrays/#set), it changes the array in place where nothing else uses it, so a loop can go through an
array with it. What it returns is as long as `xs`.

**Stops the program** when `xs` doesn't have `N` numbers there.

```duckstruct
use simd::{ f32x4 }

f doubled(xs: [f32]): [f32] {
  let whole = xs.length() / 4 * 4
  let most = for i in 0..whole / 4 |xs| |out| {
    let v = f32x4::load(out, i * 4)
    (v + v).store(out, i * 4)
  }
  for i in whole..xs.length() |most| |out| out.set(i, out[i] * 2)
}

print(doubled([1, 2, 3, 4, 5, 6]))   // [2, 4, 6, 8, 10, 12]
```

### `sum`

```duckstruct nocheck
f sum(self): T
```

Returns the vector's numbers added up.

They're added in an order that suits a processor: each of the first half to the one as far into the second, then
the same with those sums, until there's one. So it can differ in the last digits from adding them from first to last, and
is the same on every processor.

## Types

They're values like any other: they can be in arrays, structs, `Option`s and maps, be given to functions and
[threads](../thread/), and have [traits](../../functions-and-traits/) of your own.

### `f32x16`

```duckstruct nocheck
pub opaque struct f32x16
```

16 `f32`s.

### `f32x4`

```duckstruct nocheck
pub opaque struct f32x4
```

4 `f32`s.

### `f32x8`

```duckstruct nocheck
pub opaque struct f32x8
```

8 `f32`s.

### `f64x2`

```duckstruct nocheck
pub opaque struct f64x2
```

2 `f64`s.

### `f64x4`

```duckstruct nocheck
pub opaque struct f64x4
```

4 `f64`s.

### `f64x8`

```duckstruct nocheck
pub opaque struct f64x8
```

8 `f64`s.

## Notes

### Operators

`+`, `-`, `*` and `/` take two vectors of one type, and do what they do to numbers in each place. So does `-` before one.
Each result is exactly the one that the two numbers would have.

`==` is `true` when the numbers are equal in every place, and `!=` when they aren't in some. As with numbers, `NaN` isn't equal to
anything.

```duckstruct
use simd::{ f64x2 }

let v = f64x2::load([1.5, 3], 0)
print(-v / f64x2::splat(2))       // f64x2 { -0.75, -1.5 }
print(v == f64x2::splat(1.5))     // false
```

### When to use them

Most loops need none of this. The compiler makes vectors of a loop that does the same simple thing to every number of an
array. An array's [`dot`](../arrays/#dot), [`tensor`](../tensor/) and [`rows`](../rows/) work that way already, and use what newer
processors have too, so prefer them where they do what you need.

They're for what it leaves as it is. The main one is adding up floats, as adding them in another order can change the last digits, which
the compiler never does by itself. The sum below goes 16 at a time. Measure before and after.

```duckstruct
use simd::{ f32x16 }

// How far apart `a` and `b` are, squared.
f distance(a: [f32], b: [f32]): f32 {
  let whole = a.length() / 16
  let sums = for i in 0..whole |f32x16::splat(0)| |sums| {
    let apart = f32x16::load(a, i * 16) - f32x16::load(b, i * 16)
    apart.mul_add(apart, sums)
  }
  for i in whole * 16..a.length() |sums.sum()| |sum| {
    let apart = a[i] - b[i]
    sum + apart * apart
  }
}

let a = for i in 0..100 { i as f32 }
let b = for i in 0..100 { (i + 2) as f32 }
print(distance(a, b))             // 400
```

### An array's last numbers

An array's length is seldom a multiple of a vector's. As in `distance` above, go through as many whole vectors as it has, and then through
what's left one by one.

### Which processors

A program with any of these types runs on every processor of its kind, old ones too. One that can't work with 16 `f32`s at once does it as two
eights or four fours. So choose the longest that suits the loop, and not one for each processor.

On x86-64, a function with a vector in a loop is made three times: for any processor, for those with AVX2, which work with 8 `f32`s or 4
`f64`s at once, and for those with AVX-512, with twice as many. Calling it goes to the one for the processor that the program is on. There's
nothing to write for that, but where the loop is matters:

- **A function that's given or gives a vector, or that has none in a loop, doesn't choose by itself.** Called by one that has chosen, it's of
  the same kind. Called from elsewhere, it's the one for any processor. So have the whole loop in a function that's given arrays and gives a number
  or an array, as `distance` does.
- **At the top level,** everything is made three times if there's a loop with vectors in it.
- **An `async` function,** or a top level that awaits, is only made for any processor. Have it call a function that has the loop.
- **A [dev build](../../cli/#profiles),** as `ds run` makes, is only for any processor, so `mul_add` rounds twice there.

### As text and JSON

A vector is printed with its type's name, as `f32x4 { 1, 2, 3, 4 }`. [`json`](../json/) writes it as an array of its numbers, and
can't read one: read an array, and [`load`](#load) from it.

## See also

- [`dot`](../arrays/#dot), for dot products.
- [`tensor`](../tensor/), for matrices and other numbers with a shape.
- [`rows`](../rows/), for many rows of floats, such as embeddings.
- [`thread`](../thread/), for work on several processors.
