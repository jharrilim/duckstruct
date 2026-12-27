---
title: simd
description: Vectors of 2 to 64 numbers that a processor works with at once, for the loops that the compiler can't make quick by itself.
tableOfContents:
  maxHeadingLevel: 4
---

Vectors: a few numbers that a processor works with at once, for the loops that the compiler can't make
quick by itself.

```duckstruct nocheck
use simd::{ f32x8, i32x4, u8x16, mask8 }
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

### Methods of vectors

| Name | Description |
| --- | --- |
| [`abs`](#abs) | Returns each number without its sign. |
| [`at`](#at) | Returns the number at index `i`, from 0. |
| [`at_most`](#at_most) | Returns a mask of whether each number is less than the one in its place in `other`, or the same. |
| [`dot2`](#dot2) | Returns the products of each two numbers with the two in their place in `other`, added up. |
| [`dot4`](#dot4) | Returns the products of each four numbers with the four in their place in `other`, added up. |
| [`high`](#high) | Returns the second half of the numbers, as a vector. |
| [`interleave`](#interleave) | Returns the first of these numbers, the first of `other`, the second of these, and so on. |
| [`join`](#join) | Returns a vector of these numbers, and then those of `high`. |
| [`less`](#less) | Returns a mask of whether each number is less than the one in its place in `other`. |
| [`load`](#load) | Returns the vector of the numbers of `xs` from index `at` on. |
| [`lookup`](#lookup) | Returns the number at each of `places`: this vector is a table of 16. |
| [`low`](#low) | Returns the first half of the numbers, as a vector. |
| [`max`](#max) | Returns the larger of each two numbers, or `NaN` where either is. |
| [`max_lane`](#max_lane) | Returns the largest of the vector's numbers, or `NaN` if one is. |
| [`min`](#min) | Returns the smaller of each two numbers, or `NaN` where either is. |
| [`min_lane`](#min_lane) | Returns the smallest of the vector's numbers, or `NaN` if one is. |
| [`mul_add`](#mul_add) | Returns the vector times `by`, plus `plus`, in each place. |
| [`of`](#of) | Returns a vector of the numbers of `xs`. |
| [`same`](#same) | Returns a mask of whether each number is equal to the one in its place in `other`. |
| [`saturating_add`](#saturating_add) | Returns what `+` gives, or the end of the type where that doesn't fit. |
| [`saturating_sub`](#saturating_sub) | Returns what `-` gives, or the end of the type where that doesn't fit. |
| [`splat`](#splat) | Returns a vector that has `x` in every place. |
| [`sqrt`](#sqrt) | Returns the square root of each number. |
| [`store`](#store) | Returns `xs` with the vector's numbers in place of its own from index `at` on. |
| [`sum`](#sum) | Returns the vector's numbers added up. |
| [`swizzle`](#swizzle) | Returns a vector of the numbers at `places`, in that order. |
| [`to_array`](#to_array) | Returns an array of the numbers. |
| [`wrapping_add`](#wrapping_add) | Returns what `+` gives, going round to the type's other end where that doesn't fit. |
| [`wrapping_mul`](#wrapping_mul) | Returns what `*` gives, going round to the type's other end where that doesn't fit. |
| [`wrapping_sub`](#wrapping_sub) | Returns what `-` gives, going round to the type's other end where that doesn't fit. |

### Methods of masks

| Name | Description |
| --- | --- |
| [`all`](#all) | Returns whether every answer is `true`. |
| [`any`](#any) | Returns whether any answer is `true`. |
| [`choose`](#choose) | Returns a vector with the number of `a` where the answer is `true`, and that of `b` where it isn't. |
| [`count`](#count) | Returns how many answers are `true`. |

### Types

| Name | Description |
| --- | --- |
| [`f32x16`](#f32x16) | 16 `f32`s. |
| [`f32x4`](#f32x4) | 4 `f32`s. |
| [`f32x8`](#f32x8) | 8 `f32`s. |
| [`f64x2`](#f64x2) | 2 `f64`s. |
| [`f64x4`](#f64x4) | 4 `f64`s. |
| [`f64x8`](#f64x8) | 8 `f64`s. |
| [`i16x16`](#i16x16) | 16 `i16`s. |
| [`i16x32`](#i16x32) | 32 `i16`s. |
| [`i16x8`](#i16x8) | 8 `i16`s. |
| [`i32x16`](#i32x16) | 16 `i32`s. |
| [`i32x4`](#i32x4) | 4 `i32`s. |
| [`i32x8`](#i32x8) | 8 `i32`s. |
| [`i64x2`](#i64x2) | 2 `i64`s. |
| [`i64x4`](#i64x4) | 4 `i64`s. |
| [`i64x8`](#i64x8) | 8 `i64`s. |
| [`i8x16`](#i8x16) | 16 `i8`s. |
| [`i8x32`](#i8x32) | 32 `i8`s. |
| [`i8x64`](#i8x64) | 64 `i8`s. |
| [`mask16`](#mask16) | 16 answers, `true` or `false`. |
| [`mask2`](#mask2) | 2 answers, `true` or `false`. |
| [`mask32`](#mask32) | 32 answers, `true` or `false`. |
| [`mask4`](#mask4) | 4 answers, `true` or `false`. |
| [`mask64`](#mask64) | 64 answers, `true` or `false`. |
| [`mask8`](#mask8) | 8 answers, `true` or `false`. |
| [`u16x16`](#u16x16) | 16 `u16`s. |
| [`u16x32`](#u16x32) | 32 `u16`s. |
| [`u16x8`](#u16x8) | 8 `u16`s. |
| [`u32x16`](#u32x16) | 16 `u32`s. |
| [`u32x4`](#u32x4) | 4 `u32`s. |
| [`u32x8`](#u32x8) | 8 `u32`s. |
| [`u64x2`](#u64x2) | 2 `u64`s. |
| [`u64x4`](#u64x4) | 4 `u64`s. |
| [`u64x8`](#u64x8) | 8 `u64`s. |
| [`u8x16`](#u8x16) | 16 `u8`s. |
| [`u8x32`](#u8x32) | 32 `u8`s. |
| [`u8x64`](#u8x64) | 64 `u8`s. |

## Methods of vectors

`V` is the vector's type, `T` is the type of its numbers, `N` is how many it has, and `M` is its mask's type: for `f32x8` they're
`f32x8`, `f32`, 8 and `mask8`. Every type has these, but where it says otherwise. `load`, `of` and `splat` are called on the type, as
`f32x8::load(xs, 0)`. What operators do is in [Operators](#operators).

### `abs`

```duckstruct nocheck
f abs(self): V
```

Returns each number without its sign.

Vectors of `u8`s to `u64`s have none.

**Stops the program** when a number is the lowest of its type of integer, whose opposite doesn't fit: -128 for `i8`.

### `at`

```duckstruct nocheck
f at(self, i: i32): T
```

Returns the number at index `i`, from 0.

A [mask](#masks) has it too, and it gives the answer there, a `boolean`.

It's for looking at a few of them. For all of them there's [`to_array`](#to_array), which is quicker than taking them out one by one.

**Stops the program** when `i` is below 0, or `N` or more.

### `at_most`

```duckstruct nocheck
f at_most(self, other: V): M
```

Returns a mask of whether each number is less than the one in its place in `other`, or the same.

As with `<=`, it's `false` where either is `NaN`. For "at least", turn them round: `other.at_most(self)`.

### `dot2`

```duckstruct nocheck
f dot2(self, other: V): S
```

Returns the products of each two numbers with the two in their place in `other`, added up.

Only vectors of `i16`s have it. `S` is a vector of `i32`s, half as many: `i16x16` gives an `i32x8`.

**Stops the program** when a sum doesn't fit an `i32`, which is only where all four numbers are -32768.

```duckstruct
use simd::{ i16x8 }

let v = i16x8::of([1, 2, 3, 4, 5, 6, 7, 8])
print(v.dot2(i16x8::splat(10)))   // i32x4 { 30, 70, 110, 150 }
```

### `dot4`

```duckstruct nocheck
f dot4(self, other: O): S
```

Returns the products of each four numbers with the four in their place in `other`, added up.

Only vectors of `u8`s have it. `O` is a vector of as many `i8`s, and `S` one of `i32`s, a quarter as many: `u8x64` takes an `i8x64` and
gives an `i32x16`. The sums are exact, and always fit.

Dot products of bytes are what most of a language model's work is, once its weights are made small. Processors with AVX-512 do 64 products at once, with one
instruction, and those with AVX-VNNI 32. ARM's with `i8mm` do 16, such as Apple's since the M2.

```duckstruct
use simd::{ i32x16, i8x64, u8x64 }

// `xs` and `ys` have as many numbers, a multiple of 64.
f dot(xs: [u8], ys: [i8]): i32 {
  let sums = for i in 0..xs.length() / 64 |i32x16::splat(0)| |sums| {
    sums + u8x64::load(xs, i * 64).dot4(i8x64::load(ys, i * 64))
  }
  sums.sum()
}

let xs = for i in 0..128 { i as u8 }
let ys = for i in 0..128 { (i % 3 - 1) as i8 }
print(dot(xs, ys))                // -42
```

### `high`

```duckstruct nocheck
f high(self): H
```

Returns the second half of the numbers, as a vector.

`H` is the type with half as many of the same numbers: `f32x4` for `f32x8`. The shortest vectors, of 128 bits, have none.

### `interleave`

```duckstruct nocheck
f interleave(self, other: V): D
```

Returns the first of these numbers, the first of `other`, the second of these, and so on.

`D` is the type with twice as many of the same numbers: `u8x32` for `u8x16`. The longest vectors, of 512 bits, have none.

```duckstruct
use simd::{ i32x4 }

print(i32x4::of([1, 2, 3, 4]).interleave(i32x4::splat(0)))   // i32x8 { 1, 0, 2, 0, 3, 0, 4, 0 }
```

Two numbers of 4 bits in each byte become a byte each with `(pairs & u8x32::splat(15)).interleave(pairs >> 4)`.

### `join`

```duckstruct nocheck
f join(self, high: V): D
```

Returns a vector of these numbers, and then those of `high`.

`D` is the type with twice as many of the same numbers: `f32x16` for `f32x8`. The longest vectors, of 512 bits, have none.

```duckstruct
use simd::{ i32x4 }

let v = i32x4::of([1, 2, 3, 4]).join(i32x4::splat(0))
print(v)                          // i32x8 { 1, 2, 3, 4, 0, 0, 0, 0 }
print(v.high().join(v.low()))     // i32x8 { 0, 0, 0, 0, 1, 2, 3, 4 }
```

### `less`

```duckstruct nocheck
f less(self, other: V): M
```

Returns a mask of whether each number is less than the one in its place in `other`.

As with `<`, it's `false` where either is `NaN`. For "greater", turn them round: `other.less(self)`. What a mask is for is in [Masks](#masks).

```duckstruct
use simd::{ i32x4 }

let v = i32x4::of([5, -2, 7, 0])
print(v.less(i32x4::splat(1)))    // mask4 { false, true, false, true }
```

### `load`

```duckstruct nocheck
f load(xs: [T], at: i32): V
```

Returns the vector of the numbers of `xs` from index `at` on.

Any `at` is as good as another: it needn't be a multiple of `N`.

A vector of `u8`s can be loaded from [`bytes`](../bytes/) too: `u8x16::load(data, 0)`.

**Stops the program** when `xs` doesn't have `N` numbers there. A loop does what's left at an array's end one by
one: see [An array's last numbers](#an-arrays-last-numbers).

### `lookup`

```duckstruct nocheck
f lookup(self, places: P): R
```

Returns the number at each of `places`: this vector is a table of 16.

Only `i8x16` and `u8x16` have it. `P` is `u8x16`, `u8x32` or `u8x64`, and `R` has as many numbers as that, of the table's type.

It takes the place of `table[place]` for many places at once. For places that are known when the program's compiled, use [`swizzle`](#swizzle).

**Stops the program** when a place is over 15, and says which is the largest. Nothing's checked where that's seen from how the places
are made: by `& u8x32::splat(15)` or `>> 4`, say.

On a processor without AVX2, it looks each up by itself.

```duckstruct
use simd::{ u8x16 }

// The digits, in hex, of the lower 4 bits of each byte.
let digits = u8x16::load("0123456789abcdef".to_bytes(), 0)
let bytes = u8x16::load("The quick brown fox".to_bytes(), 0)
let low = digits.lookup(bytes & u8x16::splat(15))
print(low.store(b"................", 0).to_text())   // Result::Ok { value: "48501593b022f7e0" }
```

### `low`

```duckstruct nocheck
f low(self): H
```

Returns the first half of the numbers, as a vector.

`H` is the type with half as many of the same numbers: `f32x4` for `f32x8`. The shortest vectors, of 128 bits, have none.

### `max`

```duckstruct nocheck
f max(self, other: V): V
```

Returns the larger of each two numbers, or `NaN` where either is.

It does in each place what [`max`](../math/#max) does with two numbers.

```duckstruct
use simd::{ f32x4 }

// Each no lower than 0, and no higher than 1.
let v = f32x4::of([-0.5, 0.25, 1, 7])
print(v.max(f32x4::splat(0)).min(f32x4::splat(1)))   // f32x4 { 0, 0.25, 1, 1 }
```

### `max_lane`

```duckstruct nocheck
f max_lane(self): T
```

Returns the largest of the vector's numbers, or `NaN` if one is.

### `min`

```duckstruct nocheck
f min(self, other: V): V
```

Returns the smaller of each two numbers, or `NaN` where either is.

It does in each place what [`min`](../math/#min) does with two numbers.

### `min_lane`

```duckstruct nocheck
f min_lane(self): T
```

Returns the smallest of the vector's numbers, or `NaN` if one is.

### `mul_add`

```duckstruct nocheck
f mul_add(self, by: V, plus: V): V
```

Returns the vector times `by`, plus `plus`, in each place. Only vectors of floats have it.

It does in one instruction what `v * by + plus` does in two, where the processor has one for it. That rounds each result
once, where `*` and `+` round it twice. Elsewhere it does those: on an older processor, and in a function that's made for
[any processor](#which-processors). So its last digits can differ from one to another, as those of [`dot`](../arrays/#dot) can.
`v * by + plus` is the same everywhere.

```duckstruct
use simd::{ f32x4 }

let v = f32x4::load([1, 2, 3, 4], 0)
print(v.mul_add(f32x4::splat(10), f32x4::splat(0.5)))   // f32x4 { 10.5, 20.5, 30.5, 40.5 }
```

### `of`

```duckstruct nocheck
f of(xs: [T]): V
```

Returns a vector of the numbers of `xs`.

Numbers that are written out there go straight into the vector, without an array: `f32x4::of([x, y, z, 1])`.

**Stops the program** when `xs` doesn't have exactly `N` numbers. For an array that's written out, it's an error when the program is compiled.

### `same`

```duckstruct nocheck
f same(self, other: V): M
```

Returns a mask of whether each number is equal to the one in its place in `other`.

As with `==`, `NaN` isn't equal to anything. `v == other` is whether all of them are.

### `saturating_add`

```duckstruct nocheck
f saturating_add(self, other: V): V
```

Returns what `+` gives, or the end of the type where that doesn't fit.

Only vectors of `i8`s, `i16`s, `u8`s and `u16`s have it, as those are what processors can do it with.

```duckstruct
use simd::{ u8x16 }

let light = u8x16::splat(200)
print(light.saturating_add(u8x16::splat(100)).at(0))   // 255
```

### `saturating_sub`

```duckstruct nocheck
f saturating_sub(self, other: V): V
```

Returns what `-` gives, or the end of the type where that doesn't fit.

Only vectors of `i8`s, `i16`s, `u8`s and `u16`s have it, as those are what processors can do it with. For `u8`s and `u16`s, that's 0 where `other` is larger.

### `splat`

```duckstruct nocheck
f splat(x: T): V
```

Returns a vector that has `x` in every place.

An operator takes two vectors, so this is how to use one with a number: `v * f32x8::splat(2)`.

### `sqrt`

```duckstruct nocheck
f sqrt(self): V
```

Returns the square root of each number.

Only vectors of floats have it. It's `NaN` where a number is below 0.

### `store`

```duckstruct nocheck
f store(self, xs: [T], at: i32): [T]
```

Returns `xs` with the vector's numbers in place of its own from index `at` on.

Like [`set`](../arrays/#set), it changes the array in place where nothing else uses it, so a loop can go through an
array with it. What it returns is as long as `xs`.

A vector of `u8`s can be stored in [`bytes`](../bytes/) too, and gives `bytes` then.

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

Floats are added in an order that suits a processor: each of the first half to the one as far into the second, then
the same with those sums, until there's one. So it can differ in the last digits from adding them from first to last, and
is the same on every processor.

**Stops the program** when the sum of integers doesn't fit their type. It's only the whole sum that has to: `i8`s of 100, 100 and
-100 are 100. To add up small integers, convert them first, as in [Integers](#integers).

### `swizzle`

```duckstruct nocheck
f swizzle(self, places: [i32]): V
```

Returns a vector of the numbers at `places`, in that order.

There are as many places as the vector has numbers, from 0 to `N - 1`. One can be there more than once, or not at all.

They have to be known when the program's compiled, as the processor's instruction is chosen by them. So they're written out, there or in a `let`. For
places that are only known when it runs, there's [`lookup`](#lookup).

```duckstruct
use simd::{ f32x4 }

let v = f32x4::of([1, 2, 3, 4])
print(v.swizzle([3, 2, 1, 0]))    // f32x4 { 4, 3, 2, 1 }
print(v.swizzle([0, 0, 2, 2]))    // f32x4 { 1, 1, 3, 3 }
```

### `to_array`

```duckstruct nocheck
f to_array(self): [T]
```

Returns an array of the numbers.

### `wrapping_add`

```duckstruct nocheck
f wrapping_add(self, other: V): V
```

Returns what `+` gives, going round to the type's other end where that doesn't fit.

Only vectors of integers have it. It keeps the lowest bits of the result, as hashes and checksums want. It's quicker than `+` too, which looks at whether each fits.

```duckstruct
use simd::{ u8x16 }

print(u8x16::splat(200).wrapping_add(u8x16::splat(100)).at(0))   // 44
```

### `wrapping_mul`

```duckstruct nocheck
f wrapping_mul(self, other: V): V
```

Returns what `*` gives, going round to the type's other end where that doesn't fit.

Only vectors of integers have it. It keeps the lowest bits of the result.

### `wrapping_sub`

```duckstruct nocheck
f wrapping_sub(self, other: V): V
```

Returns what `-` gives, going round to the type's other end where that doesn't fit.

Only vectors of integers have it. It keeps the lowest bits of the result.

## Methods of masks

They have [`at`](#at) too. What they're for is in [Masks](#masks).

### `all`

```duckstruct nocheck
f all(self): boolean
```

Returns whether every answer is `true`.

### `any`

```duckstruct nocheck
f any(self): boolean
```

Returns whether any answer is `true`.

### `choose`

```duckstruct nocheck
f choose(self, a: V, b: V): V
```

Returns a vector with the number of `a` where the answer is `true`, and that of `b` where it isn't.

`a` and `b` are vectors of one type, any that has as many numbers as the mask has answers. Both are worked out in full first, so
it's for choosing between results, and not for leaving out work.

```duckstruct
use simd::{ f32x4 }

let v = f32x4::of([4, -1, 9, -16])
let zero = f32x4::splat(0)
print(v.less(zero).choose(zero, v.sqrt()))   // f32x4 { 2, 0, 3, 0 }
```

### `count`

```duckstruct nocheck
f count(self): i32
```

Returns how many answers are `true`.

## Types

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

### `i16x16`

```duckstruct nocheck
pub opaque struct i16x16
```

16 `i16`s.

### `i16x32`

```duckstruct nocheck
pub opaque struct i16x32
```

32 `i16`s.

### `i16x8`

```duckstruct nocheck
pub opaque struct i16x8
```

8 `i16`s.

### `i32x16`

```duckstruct nocheck
pub opaque struct i32x16
```

16 `i32`s.

### `i32x4`

```duckstruct nocheck
pub opaque struct i32x4
```

4 `i32`s.

### `i32x8`

```duckstruct nocheck
pub opaque struct i32x8
```

8 `i32`s.

### `i64x2`

```duckstruct nocheck
pub opaque struct i64x2
```

2 `i64`s.

### `i64x4`

```duckstruct nocheck
pub opaque struct i64x4
```

4 `i64`s.

### `i64x8`

```duckstruct nocheck
pub opaque struct i64x8
```

8 `i64`s.

### `i8x16`

```duckstruct nocheck
pub opaque struct i8x16
```

16 `i8`s.

### `i8x32`

```duckstruct nocheck
pub opaque struct i8x32
```

32 `i8`s.

### `i8x64`

```duckstruct nocheck
pub opaque struct i8x64
```

64 `i8`s.

### `mask16`

```duckstruct nocheck
pub opaque struct mask16
```

16 answers, `true` or `false`.

### `mask2`

```duckstruct nocheck
pub opaque struct mask2
```

2 answers, `true` or `false`.

### `mask32`

```duckstruct nocheck
pub opaque struct mask32
```

32 answers, `true` or `false`.

### `mask4`

```duckstruct nocheck
pub opaque struct mask4
```

4 answers, `true` or `false`.

### `mask64`

```duckstruct nocheck
pub opaque struct mask64
```

64 answers, `true` or `false`.

### `mask8`

```duckstruct nocheck
pub opaque struct mask8
```

8 answers, `true` or `false`.

### `u16x16`

```duckstruct nocheck
pub opaque struct u16x16
```

16 `u16`s.

### `u16x32`

```duckstruct nocheck
pub opaque struct u16x32
```

32 `u16`s.

### `u16x8`

```duckstruct nocheck
pub opaque struct u16x8
```

8 `u16`s.

### `u32x16`

```duckstruct nocheck
pub opaque struct u32x16
```

16 `u32`s.

### `u32x4`

```duckstruct nocheck
pub opaque struct u32x4
```

4 `u32`s.

### `u32x8`

```duckstruct nocheck
pub opaque struct u32x8
```

8 `u32`s.

### `u64x2`

```duckstruct nocheck
pub opaque struct u64x2
```

2 `u64`s.

### `u64x4`

```duckstruct nocheck
pub opaque struct u64x4
```

4 `u64`s.

### `u64x8`

```duckstruct nocheck
pub opaque struct u64x8
```

8 `u64`s.

### `u8x16`

```duckstruct nocheck
pub opaque struct u8x16
```

16 `u8`s.

### `u8x32`

```duckstruct nocheck
pub opaque struct u8x32
```

32 `u8`s.

### `u8x64`

```duckstruct nocheck
pub opaque struct u8x64
```

64 `u8`s.

## Notes

### Integers

`+`, `-`, `*`, `-` before a vector, [`abs`](#abs) and [`sum`](#sum) stop the program when a result doesn't fit the type, as they do with single
numbers, and with the same message. [`wrapping_add`](#wrapping_add) and [`saturating_add`](#saturating_add), and those like them, are for when
something else is meant.

There's no `/` or `%` of integers, as no processor divides several at once. Convert them to floats, or shift them by a number of bits.

Small integers soon don't fit, so convert them to larger ones before adding them up. `as` takes as many numbers as it gives, so halve a vector
first where there's none that long:

```duckstruct
use simd::{ i32x16, u8x16 }

f total(data: bytes): i32 {
  let whole = data.length() / 16
  let sums = for i in 0..whole |i32x16::splat(0)| |sums| {
    sums + u8x16::load(data, i * 16) as i32x16
  }
  for i in whole * 16..data.length() |sums.sum()| |sum| sum + data[i] as i32
}

print(total("the quick brown fox".to_bytes()))   // 1843
```

### Masks

Comparing two vectors gives an answer for each place. A mask is those: `mask8` is what comparing two vectors of 8 numbers gives, whatever type the
numbers are. [`choose`](#choose) takes the place of an `if`, which has one answer for all of them, and [`count`](#count), [`any`](#any) and [`all`](#all) make
one of a mask.

`&`, `|` and `^` take two masks of one type, and `~` gives the opposite of each answer. `==` is whether every answer is the same.

```duckstruct
use simd::{ u8x16 }

// How often `byte` is in `data`.
f times(data: bytes, byte: u8): i32 {
  let whole = data.length() / 16
  let most = for i in 0..whole |0| |n| n + u8x16::load(data, i * 16).same(u8x16::splat(byte)).count()
  for i in whole * 16..data.length() |most| |n| if data[i] == byte { n + 1 } else { n }
}

print(times("how often is there an o in this?".to_bytes(), 111))   // 3 (111 is `o`)
```

### Operators

| | Takes | Gives |
| --- | --- | --- |
| `+` `-` `*` | Two vectors of one type | What they do to numbers, in each place |
| `/` | Two vectors of floats, of one type | The same |
| `-` before a vector | Any but of `u8`s to `u64`s | The same |
| `&` `\|` `^` `~` | Vectors of integers, or [masks](#masks) | The same |
| `<<` `>>` | A vector of integers, and one integer | Each number shifted by that much |
| `==` `!=` | Two vectors or masks of one type | One `boolean`: whether all are equal, or any isn't |
| `as` | A vector, and a type with as many numbers | Each number converted, as [`as`](../../core-types/#number-types) does it |

Each result is exactly the one that the numbers would have by themselves. As with those, `NaN` isn't equal to anything.

`<` and those like it have one answer, so they don't take vectors. [`less`](#less), [`at_most`](#at_most) and [`same`](#same) have one for each number.

```duckstruct
use simd::{ f64x2, i64x2 }

let v = f64x2::of([1.5, 3])
print(-v / f64x2::splat(2))       // f64x2 { -0.75, -1.5 }
print(v == f64x2::splat(1.5))     // false
print(v as i64x2 << 4)            // i64x2 { 16, 48 }
```

### When to use them

Most loops need none of this. The compiler makes vectors of a loop that does the same simple thing to every number of an
array. An array's [`dot`](../arrays/#dot), [`tensor`](../tensor/) and [`rows`](../rows/) work that way already, and use what newer
processors have too, so prefer them where they do what you need.

They're for what it leaves as it is. The main one is adding up floats, as adding them in another order can change the last digits, which
the compiler never does by itself. The sum below goes 16 at a time. Others are the largest or
smallest of many floats, and counting or looking for something in `bytes`. A sum of integers seldom gains. Measure before and after.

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

### Checks in a loop

[`load`](#load) and [`store`](#store) look at whether the array has room, and `+` at whether a sum fits. In most loops that's asked once, before the
first round, and the rounds have no checks. For that:

- **The place only goes up, or only down,** with the loop's index: `i * 8`, `from + i * 32` or `n - i * 8`, but not `i * 8 % n`.
- **It's read or written in every round,** and not only where an `if` says so.
- **What's added to a running sum of integers is known to be small,** as what [`dot4`](#dot4) gives is, or a vector of `u8`s made one of `i32`s with `as`. Other sums of integers are looked at in each round.
- **There are at least 4 rounds.**

A loop that can't do without its checks does the same, and takes longer. It can have a few running sums, in a struct, which helps where each round
waits for the last one's `f32`s.

### Which processors

A program with any of these types runs on every processor of its kind, old ones too. One that can't work with 16 `f32`s at once does it as two
eights or four fours. So choose the longest that suits the loop, and not one for each processor.

On x86-64, a function with a vector in a loop is made three times: for any processor, for those with AVX2, which work with 8 `f32`s or 4
`f64`s at once, and for those with AVX-512, with twice as many. One with a [`dot4`](#dot4) is made a fourth time, for those with AVX-VNNI but not
AVX-512. Calling it goes to the one for the processor that the program is on. There's nothing to write for that, but where the loop is matters:

- **A function that's given or gives a vector, or that has none in a loop, doesn't choose by itself.** Called by one that has chosen, it's of
  the same kind. Called from elsewhere, it's the one for any processor. So have the whole loop in a function that's given arrays and gives a number
  or an array, as `distance` does.
- **At the top level,** everything is made as many times if there's a loop with vectors in it.
- **An `async` function,** or a top level that awaits, is only made for any processor. Have it call a function that has the loop.
- **A [dev build](../../cli/#profiles),** as `ds run` makes, is only for any processor, so `mul_add` rounds twice there on x86-64.

On ARM, every processor has the same registers, of 128 bits. There, only a function that uses `dot4` is made three times: for any processor, for those
with `dotprod`, and for those with `i8mm`.

### As text and JSON

A vector is printed with its type's name, as `f32x4 { 1, 2, 3, 4 }`, and a mask as `mask4 { true, false, true, true }`. [`json`](../json/) writes
either as an array, and can't read one: read an array, and [`load`](#load) from it.

## See also

- [`dot`](../arrays/#dot), for dot products.
- [`tensor`](../tensor/), for matrices and other numbers with a shape.
- [`rows`](../rows/), for many rows of floats, such as embeddings.
- [`thread`](../thread/), for work on several processors.
