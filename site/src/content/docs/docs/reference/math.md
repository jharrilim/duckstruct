---
title: math
description: Mathematical constants, and the methods the Math trait gives numbers.
tableOfContents:
  maxHeadingLevel: 4
---

Mathematical constants, and the methods the `Math` trait gives numbers: rounding, roots,
powers, logarithms, trigonometry and the error function.

```duckstruct nocheck
use math::{ Math, pi, tau, e, infinity, nan }
```

**Backends:** both. `math` is a builtin module: `use math::...` means this one, not a
`math.ds` of your own. Importing the `Math` trait gives numbers its methods (see
[Traits and their methods](../../modules-and-imports/#traits-and-their-methods)).

```duckstruct
use math::{ Math, pi }

f area(r: number) = pi * r * r
print(area(2))          // 12.566370614359172

f percent(done: number, total: number) = (done / total * 100).round().clamp(0, 100)
print(percent(1, 3))    // 33
print(percent(5, 4))    // 100

f distance(x: number, y: number) = (x * x + y * y).sqrt()
print(distance(3, 4))   // 5
```

## Index

### Methods

| Name | Description |
| --- | --- |
| [`abs`](#abs) | Returns `x` without its sign. |
| [`acos`](#acos) | Returns the angle, in radians, whose cosine is `x`. |
| [`asin`](#asin) | Returns the angle, in radians, whose sine is `x`. |
| [`atan`](#atan) | Returns the angle, in radians, whose tangent is `x`. |
| [`atan2`](#atan2) | Returns the angle, in radians, from the positive x axis to the point (x, y), between -π and π. |
| [`ceil`](#ceil) | Returns the nearest whole number at or above `x`. |
| [`clamp`](#clamp) | Returns `x` kept between `low` and `high`. |
| [`cos`](#cos) | Returns the cosine of the angle `x`, in radians. |
| [`erf`](#erf) | Returns the error function of `x`, from -1 to 1. |
| [`erfc`](#erfc) | Returns `1 - x.erf()`, without the cancellation for large `x`. |
| [`exp`](#exp) | Returns `e` to the power `x`. |
| [`floor`](#floor) | Returns the nearest whole number at or below `x`. |
| [`is_finite`](#is_finite) | Returns whether `x` is neither `nan` nor an infinity. |
| [`is_nan`](#is_nan) | Returns whether `x` is `nan`. |
| [`ln`](#ln) | Returns the natural logarithm of `x`. |
| [`log10`](#log10) | Returns the base-10 logarithm of `x`. |
| [`log2`](#log2) | Returns the base-2 logarithm of `x`. |
| [`max`](#max) | Returns the larger of `x` and `other`. |
| [`min`](#min) | Returns the smaller of `x` and `other`. |
| [`pow`](#pow) | Returns `x` to the power `exponent`. |
| [`round`](#round) | Returns the nearest whole number, with halves away from zero. |
| [`sign`](#sign) | Returns `1` for a positive `x`, `-1` for a negative one, and `0` for zero. |
| [`sin`](#sin) | Returns the sine of the angle `x`, in radians. |
| [`sqrt`](#sqrt) | Returns the square root of `x`. |
| [`tan`](#tan) | Returns the tangent of the angle `x`, in radians. |
| [`trunc`](#trunc) | Returns `x` without its fraction, toward zero. |

### Constants

| Name | Description |
| --- | --- |
| [`e`](#e) | The base of natural logarithms. |
| [`infinity`](#infinity) | A number larger than every other. |
| [`nan`](#nan) | "Not a number": what an undefined calculation like `0 / 0` returns. |
| [`pi`](#pi) | π, a circle's circumference divided by its diameter. |
| [`tau`](#tau) | τ, two π: a whole turn. |

## Methods

Each is a method of a number `x`, from the `Math` trait. A method given a `nan` returns `nan`,
and an infinity stays one: see [NaN and infinities](#nan-and-infinities). A float gives a float of its
own type, and an integer mostly an `f64`: see [Number types](#number-types).

### `abs`

```duckstruct nocheck
f abs(self): number
```

Returns `x` without its sign: `(-3).abs()` is `3`.

### `acos`

```duckstruct nocheck
f acos(self): number
```

Returns the angle, in radians, whose cosine is `x`: `(1).acos()` is `0`, and it's `nan` for
an `x` outside -1 to 1. See [Speed and precision](#speed-and-precision).

### `asin`

```duckstruct nocheck
f asin(self): number
```

Returns the angle, in radians, whose sine is `x`: `(1).asin()` is `1.5707963267948966`
(π / 2), and `(2).asin()` is `nan`. See [Speed and precision](#speed-and-precision).

### `atan`

```duckstruct nocheck
f atan(self): number
```

Returns the angle, in radians, whose tangent is `x`: `(1).atan()` is `0.7853981633974483`
(π / 4). See [Speed and precision](#speed-and-precision).

### `atan2`

```duckstruct nocheck
f atan2(self, x: f64): number
```

Returns the angle, in radians, from the positive x axis to the point (x, y), between -π and
π. The number it's called on is y: `y.atan2(x)`, as Rust has it, and JavaScript's
`Math.atan2(y, x)`. See [Angles](#angles).

```duckstruct
use math::{ Math, pi }

print((1).atan2(-1))                 // 2.356194490192345 (3π / 4)
print((1).atan2(1) * 180 / pi)       // 45
```

### `ceil`

```duckstruct nocheck
f ceil(self): number
```

Returns the nearest whole number at or above `x`: `(-2.5).ceil()` is `-2`.

### `clamp`

```duckstruct nocheck
f clamp(self, low: number, high: number): number
```

Returns `x` kept between `low` and `high`: `(7).clamp(0, 5)` is `5`.

With `low` above `high` it's `nan` for floats; for integers, it stops the program, as
dividing by zero does.

```duckstruct
use math::{ Math }

print((7).clamp(0, 5))       // 5
print((-1).clamp(0, 5))      // 0
print((2.5).clamp(0, 5))     // 2.5
```

### `cos`

```duckstruct nocheck
f cos(self): number
```

Returns the cosine of the angle `x`, in radians: `(0).cos()` is `1`. See [Angles](#angles)
and [Speed and precision](#speed-and-precision).

### `erf`

```duckstruct nocheck
f erf(self): number
```

Returns the error function of `x`, from -1 to 1: `(1).erf()` is `0.8427007929497149`.

The chance that a normal value lies within `x` standard deviations of its mean is
`(x / (2).sqrt()).erf()`; [`stats::normal_cdf`](../stats/#distributions) is built on it. See
[Speed and precision](#speed-and-precision) for how it's worked out.

### `erfc`

```duckstruct nocheck
f erfc(self): number
```

Returns `1 - x.erf()`, without the cancellation for large `x`.

```duckstruct
use math::{ Math }

print((10).erfc())       // 2.088487583762545e-45
print(1 - (10).erf())    // 0
```

### `exp`

```duckstruct nocheck
f exp(self): number
```

Returns `e` to the power `x`: `(0).exp()` is `1`. See
[Speed and precision](#speed-and-precision).

### `floor`

```duckstruct nocheck
f floor(self): number
```

Returns the nearest whole number at or below `x`: `(-2.5).floor()` is `-3`.

### `is_finite`

```duckstruct nocheck
f is_finite(self): boolean
```

Returns whether `x` is neither `nan` nor an infinity.

### `is_nan`

```duckstruct nocheck
f is_nan(self): boolean
```

Returns whether `x` is `nan`. It's the way to ask, as `nan == nan` is `false`.

```duckstruct
use math::{ Math, nan }

print(nan.is_nan())     // true
print(nan == nan)       // false
```

### `ln`

```duckstruct nocheck
f ln(self): number
```

Returns the natural logarithm of `x`. It's the power `e` is raised to, to make `x`: `(1).ln()`
is `0`, `(0).ln()` is `-infinity`, and `(-1).ln()` is `nan`. See
[Speed and precision](#speed-and-precision).

### `log10`

```duckstruct nocheck
f log10(self): number
```

Returns the base-10 logarithm of `x`: `(1000).log10()` is `3`. Like [`ln`](#ln), it's `nan`
for a negative number and `-infinity` for zero. Of a power of ten it's a whole number
exactly; see [Speed and precision](#speed-and-precision).

### `log2`

```duckstruct nocheck
f log2(self): number
```

Returns the base-2 logarithm of `x`: `(8).log2()` is `3`, and `(10).log2()` is
`3.321928094887362`. Like [`ln`](#ln), it's `nan` for a negative number and `-infinity` for
zero. Of a power of two it's a whole number exactly; see
[Speed and precision](#speed-and-precision).

### `max`

```duckstruct nocheck
f max(self, other: number): number
```

Returns the larger of `x` and `other`. If either is `nan`, it's `nan`: `(3).max(nan)` is
`nan`.

### `min`

```duckstruct nocheck
f min(self, other: number): number
```

Returns the smaller of `x` and `other`. If either is `nan`, it's `nan`.

### `pow`

```duckstruct nocheck
f pow(self, exponent: f64): number
```

Returns `x` to the power `exponent`: `(2).pow(10)` is `1024`, and `(2).pow(0.5)` is
`1.4142135623730951`. A negative number's powers are whole-number powers only:
`(-8).pow(1.0 / 3.0)` is `nan`.

Its special cases are JavaScript's (`**`), on both backends: `x.pow(0)` is `1` for every `x`,
`nan` included; `(1).pow(nan)` and `(1).pow(infinity)` are `nan`; and zero to a negative
power is an infinity, negative for `-0` and an odd power. Of whole numbers, when the result
fits, it's exact: see [Speed and precision](#speed-and-precision).

```duckstruct
use math::{ Math, nan, infinity }

print((2).pow(10))             // 1024
print((-8).pow(1.0 / 3.0).is_nan())     // true
print(nan.pow(0))                       // 1
print((1).pow(infinity).is_nan())       // true
print((-0.0).pow(-3) == -infinity)      // true
```

### `round`

```duckstruct nocheck
f round(self): number
```

Returns the nearest whole number, with halves away from zero: `(2.5).round()` is `3` and
`(-2.5).round()` is `-3`.

### `sign`

```duckstruct nocheck
f sign(self): number
```

Returns `1` for a positive `x`, `-1` for a negative one, and `0` for zero.

### `sin`

```duckstruct nocheck
f sin(self): number
```

Returns the sine of the angle `x`, in radians: `(pi / 2).sin()` is `1`. See [Angles](#angles)
and [Speed and precision](#speed-and-precision).

### `sqrt`

```duckstruct nocheck
f sqrt(self): number
```

Returns the square root of `x`: `(16).sqrt()` is `4`, and `(-1).sqrt()` is `nan`.

### `tan`

```duckstruct nocheck
f tan(self): number
```

Returns the tangent of the angle `x`, in radians. See [Angles](#angles) and
[Speed and precision](#speed-and-precision).

### `trunc`

```duckstruct nocheck
f trunc(self): number
```

Returns `x` without its fraction, toward zero: `(-2.5).trunc()` is `-2`.

## Constants

The constants are numbers known as the program is compiled, so `area(2)` in the example at
the top is worked out then, as `2 * 3` would be.

### `e`

```duckstruct nocheck
pub let e = 2.718281828459045
```

The base of natural logarithms.

### `infinity`

```duckstruct nocheck
pub let infinity = 1.0 / 0.0
```

A number larger than every other. `-infinity` is smaller than every other.

### `nan`

```duckstruct nocheck
pub let nan = 0.0 / 0.0
```

"Not a number": what an undefined calculation like `0 / 0` returns.

`nan` equals nothing, not even itself: `nan == nan` is `false` and `nan != nan` is `true`.
Use [`x.is_nan()`](#is_nan) to ask whether a number is `nan`.

### `pi`

```duckstruct nocheck
pub let pi = 3.141592653589793
```

π, a circle's circumference divided by its diameter.

```duckstruct
use math::{ pi }

f area(r: number) = pi * r * r
print(area(2))   // 12.566370614359172
```

### `tau`

```duckstruct nocheck
pub let tau = 6.283185307179586
```

τ, two π: a whole turn.

## Notes

### Angles

Angles are in radians: a whole turn is [`tau`](#tau), and degrees convert with `pi / 180`.

```duckstruct
use math::{ Math, pi }

f degrees(radians: number) = radians * 180 / pi
print(degrees((1).atan2(1)))   // 45
print((pi / 2).sin())          // 1
```

### NaN and infinities

Apart from [`is_nan`](#is_nan) and [`is_finite`](#is_finite), a method given a `nan` returns
`nan`: `(3).max(nan)` is `nan`. So does [`clamp`](#clamp) with `low` above `high`, and
[`sqrt`](#sqrt) or [`ln`](#ln) of a negative number. [`log2`](#log2) and [`log10`](#log10)
are like `ln`: `nan` for a negative number, and `-infinity` for zero. An infinity stays one:
`infinity.floor()` is `infinity`.

### Worked out when compiling

Like the constants, the exact methods (all but `exp`, `ln`, `log2`, `log10`, `pow`, `erf`,
`erfc` and the trigonometric ones) called on numbers known when compiling are worked out
then: `(2).sqrt()` compiles to `1.4142135623730951`.

### Number types

- **`abs`, `sign`, `min`, `max` and `clamp`** return a number of the type they're called on. An `i32`'s is an `i32`.
- **The others** return a float of the type they're called on: an `f32`'s square root is an `f32`. They're worked out as an
  `f64` and then rounded, except for an `f32`'s `exp`. For an integer they return an `f64`.

```duckstruct
use math::{ Math }

let side = 2f32
print(side.sqrt() * 3f32)   // 4.242640495300293
print((2).sqrt() * 3)       // 4.242640687119286
```

### Speed and precision

The methods are the platform's own functions: JavaScript's `Math.floor`, `Math.exp` and
the rest, and on LLVM its intrinsics, which become the C math library's functions or
single instructions. They run as fast as they would in a program written for that
platform.

`floor`, `ceil`, `trunc`, `round`, `abs`, `sign`, `min`, `max`, `clamp`, `is_nan`,
`is_finite` and `sqrt` are exact: the same number on every platform. `exp`, `ln`, `log2`,
`log10`, `pow` and the trigonometric methods are within a unit or so in the last place of the
true value, but each platform rounds them its own way, so the last digit can differ between
backends, or between browsers. They're left until the program runs, so a program never mixes
a value worked out while compiling with one from its platform. Compare their results with a
tolerance rather than `==`:

```duckstruct
use math::{ Math }

f near(a: number, b: number) = (a - b).abs() <= 0.000000000001 * b.abs()

print(near((10).ln().exp(), 10))   // true
```

`exp` of an `f32` is written for the LLVM backend, so that a loop can work out up to 16 at a time. It's within 1.03
units in the last place, for every `f32`.

`log2` of a power of two and `log10` of a power of ten are whole numbers exactly, and so is
`pow` of whole numbers when the result fits: `(2).pow(10)` is `1024` everywhere.

`erf` and `erfc` are written in Duckstruct, as fdlibm's (and Go's) rational approximations,
since JavaScript has no `erf`. They're within an ulp for `erf` and three for `erfc`. Below
1.25 they're only arithmetic, so the same on every platform; above, they use `exp`, and
take its last digit from the platform as it does.

## See also

- [`stats`](../stats/): sums, means, spreads and distributions.
- [`random`](../random/): random numbers.
