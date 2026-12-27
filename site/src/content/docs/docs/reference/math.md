---
title: math
description: Mathematical constants, and the methods the Math trait gives numbers.
tableOfContents:
  maxHeadingLevel: 4
---

Mathematical constants, and the methods the `Math` trait gives numbers: rounding, roots,
powers, logarithms, trigonometry, and the error and gamma functions.

```duckstruct nocheck
use math::{ Math, pi, tau, e, ln2, ln10, sqrt2, epsilon, max_finite, infinity, nan }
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

f distance(x: number, y: number) = x.hypot(y)
print(distance(3, 4))   // 5
```

## Index

### Methods

| Name | Description |
| --- | --- |
| [`abs`](#abs) | Returns `x` without its sign. |
| [`acos`](#acos) | Returns the angle, in radians, whose cosine is `x`. |
| [`acosh`](#acosh) | Returns the number whose hyperbolic cosine is `x`. |
| [`asin`](#asin) | Returns the angle, in radians, whose sine is `x`. |
| [`asinh`](#asinh) | Returns the number whose hyperbolic sine is `x`. |
| [`atan`](#atan) | Returns the angle, in radians, whose tangent is `x`. |
| [`atan2`](#atan2) | Returns the angle, in radians, from the positive x axis to the point (x, y), between -π and π. |
| [`atanh`](#atanh) | Returns the number whose hyperbolic tangent is `x`. |
| [`cbrt`](#cbrt) | Returns the cube root of `x`. |
| [`ceil`](#ceil) | Returns the nearest whole number at or above `x`. |
| [`clamp`](#clamp) | Returns `x` kept between `low` and `high`. |
| [`cos`](#cos) | Returns the cosine of the angle `x`, in radians. |
| [`cosh`](#cosh) | Returns the hyperbolic cosine of `x`. |
| [`erf`](#erf) | Returns the error function of `x`, from -1 to 1. |
| [`erfc`](#erfc) | Returns `1 - x.erf()`, without the cancellation for large `x`. |
| [`exp`](#exp) | Returns `e` to the power `x`. |
| [`expm1`](#expm1) | Returns `x.exp() - 1`, without the cancellation near zero. |
| [`floor`](#floor) | Returns the nearest whole number at or below `x`. |
| [`fma`](#fma) | Returns `x * by + plus`, rounded once. |
| [`frexp`](#frexp) | Returns `x` as a fraction and the power of two it's times. |
| [`gamma`](#gamma) | Returns the gamma function of `x`: `(n + 1).gamma()` is the factorial of `n`. |
| [`hypot`](#hypot) | Returns the square root of `x * x + other * other`. |
| [`is_finite`](#is_finite) | Returns whether `x` is neither `nan` nor an infinity. |
| [`is_nan`](#is_nan) | Returns whether `x` is `nan`. |
| [`ldexp`](#ldexp) | Returns `x` times two to the power `exponent`. |
| [`ln`](#ln) | Returns the natural logarithm of `x`. |
| [`ln_gamma`](#ln_gamma) | Returns the natural logarithm of the size of `x.gamma()`. |
| [`log10`](#log10) | Returns the base-10 logarithm of `x`. |
| [`log1p`](#log1p) | Returns `(1 + x).ln()`, without the cancellation near zero. |
| [`log2`](#log2) | Returns the base-2 logarithm of `x`. |
| [`max`](#max) | Returns the larger of `x` and `other`. |
| [`min`](#min) | Returns the smaller of `x` and `other`. |
| [`pow`](#pow) | Returns `x` to the power `exponent`. |
| [`remainder`](#remainder) | Returns what's left of `x` after the whole number of `by`s nearest to it. |
| [`round`](#round) | Returns the nearest whole number, with halves away from zero. |
| [`round_even`](#round_even) | Returns the nearest whole number, with halves to the even one. |
| [`sign`](#sign) | Returns `1` for a positive `x`, `-1` for a negative one, and `0` for zero. |
| [`sin`](#sin) | Returns the sine of the angle `x`, in radians. |
| [`sinh`](#sinh) | Returns the hyperbolic sine of `x`. |
| [`sqrt`](#sqrt) | Returns the square root of `x`. |
| [`tan`](#tan) | Returns the tangent of the angle `x`, in radians. |
| [`tanh`](#tanh) | Returns the hyperbolic tangent of `x`, from -1 to 1. |
| [`to_degrees`](#to_degrees) | Returns the angle `x`, in radians, in degrees. |
| [`to_radians`](#to_radians) | Returns the angle `x`, in degrees, in radians. |
| [`trunc`](#trunc) | Returns `x` without its fraction, toward zero. |

### Constants

| Name | Description |
| --- | --- |
| [`e`](#e) | The base of natural logarithms. |
| [`epsilon`](#epsilon) | The gap between 1 and the next larger number. |
| [`infinity`](#infinity) | A number larger than every other. |
| [`ln10`](#ln10) | The natural logarithm of 10. |
| [`ln2`](#ln2) | The natural logarithm of 2. |
| [`max_finite`](#max_finite) | The largest number that isn't an infinity. |
| [`nan`](#nan) | "Not a number": what an undefined calculation like `0 / 0` returns. |
| [`pi`](#pi) | π, a circle's circumference divided by its diameter. |
| [`sqrt2`](#sqrt2) | The square root of 2. |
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

### `acosh`

```duckstruct nocheck
f acosh(self): number
```

Returns the number, 0 or more, whose hyperbolic cosine is `x`: `(1).acosh()` is `0`, and it's `nan` for
an `x` below 1. See
[Speed and precision](#speed-and-precision).

### `asin`

```duckstruct nocheck
f asin(self): number
```

Returns the angle, in radians, whose sine is `x`: `(1).asin()` is `1.5707963267948966`
(π / 2), and `(2).asin()` is `nan`. See [Speed and precision](#speed-and-precision).

### `asinh`

```duckstruct nocheck
f asinh(self): number
```

Returns the number whose hyperbolic sine is `x`: `(1).asinh()` is `0.881373587019543`. See
[Speed and precision](#speed-and-precision).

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

### `atanh`

```duckstruct nocheck
f atanh(self): number
```

Returns the number whose hyperbolic tangent is `x`: `(0.5).atanh()` is `0.5493061443340548`. It's
`infinity` for 1, `-infinity` for -1, and `nan` beyond them. See
[Speed and precision](#speed-and-precision).

### `cbrt`

```duckstruct nocheck
f cbrt(self): number
```

Returns the cube root of `x`. Unlike [`pow`](#pow) of a third, a negative number has one: `(-8).cbrt()` is
`-2`. Of a whole number's cube it's that number exactly; see [Speed and precision](#speed-and-precision).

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

### `cosh`

```duckstruct nocheck
f cosh(self): number
```

Returns the hyperbolic cosine of `x`, `(x.exp() + (-x).exp()) / 2`: `(0).cosh()` is `1`. See
[Speed and precision](#speed-and-precision).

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

### `expm1`

```duckstruct nocheck
f expm1(self): number
```

Returns `x.exp() - 1`, without the cancellation near zero, where `x.exp()` is so close to 1 that
little of `x` is left in it. See
[Speed and precision](#speed-and-precision).

```duckstruct
use math::{ Math }

print((1e-12).expm1())      // 1.0000000000005e-12
print((1e-12).exp() - 1)    // 1.000088900582341e-12
```

### `floor`

```duckstruct nocheck
f floor(self): number
```

Returns the nearest whole number at or below `x`: `(-2.5).floor()` is `-3`.

### `fma`

```duckstruct nocheck
f fma(self, by: f64, plus: f64): number
```

Returns `x * by + plus`, rounded once, at the end, and not after the multiplication too. It's exact to the last
digit, on both backends.

With `-(x * by)` to add, it gives what the multiplication rounded off:

```duckstruct
use math::{ Math }

print(0.1 * 10 - 1)          // 0
print((0.1).fma(10, -1))     // 5.551115123125783e-17
```

Natively it's one instruction in a build for processors that all have it, as 64-bit ARM ones do, and a call of the C
library's `fma` in others. In JavaScript it's worked out with `BigInt`s, which is much slower than `x * by + plus`:
use it for its digits, not for speed.

### `frexp`

```duckstruct nocheck
f frexp(self): (number, i32)
```

Returns `x` as a fraction and an exponent, `x == fraction * 2^exponent`, with the fraction from 0.5 up to 1 (or
-1 to -0.5). It's exact, and [`ldexp`](#ldexp) puts them together again. For zero, `nan` and the infinities it's `x`
and `0`.

```duckstruct
use math::{ Math }

let (fraction, exponent) = (10).frexp()
print(fraction)                    // 0.625
print(exponent)                    // 4
print(fraction.ldexp(exponent))    // 10
```

### `gamma`

```duckstruct nocheck
f gamma(self): number
```

Returns the gamma function of `x`, the factorial's extension to all numbers: `(n + 1).gamma()` is the
product of the whole numbers from 1 to `n`.

It's `infinity` for zero (`-infinity` for `-0.0`) and above 171.62, where it no longer fits, and `nan` for negative
whole numbers and `-infinity`, where there's none. Use [`ln_gamma`](#ln_gamma) for large numbers. See
[Speed and precision](#speed-and-precision) for how it's worked out.

```duckstruct
use math::{ Math }

f factorial(n: number) = (n + 1).gamma()
print(factorial(5))       // 120
print((0.5).gamma())      // 1.7724538509055159 (√π)
```

### `hypot`

```duckstruct nocheck
f hypot(self, other: f64): number
```

Returns the square root of `x * x + other * other`, the length of the longest side of a right triangle, with
no square too large or too small to fit on the way: `(3).hypot(4)` is `5`. If either is an infinity it's
`infinity`, even if the other is `nan`. See
[Speed and precision](#speed-and-precision).

```duckstruct
use math::{ Math }

print((3e200).hypot(4e200).is_finite())            // true
print((3e200 * 3e200 + 4e200 * 4e200).sqrt())      // Infinity
```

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

### `ldexp`

```duckstruct nocheck
f ldexp(self, exponent: i32): number
```

Returns `x` times two to the power `exponent`: `(3).ldexp(4)` is `48`. It's exact if the result fits, and
rounded once if it's too small to have all of `x`'s digits. [`frexp`](#frexp) is the other way.

### `ln`

```duckstruct nocheck
f ln(self): number
```

Returns the natural logarithm of `x`. It's the power `e` is raised to, to make `x`: `(1).ln()`
is `0`, `(0).ln()` is `-infinity`, and `(-1).ln()` is `nan`. See
[Speed and precision](#speed-and-precision).

### `ln_gamma`

```duckstruct nocheck
f ln_gamma(self): number
```

Returns the natural logarithm of `x.gamma().abs()`, for numbers whose [`gamma`](#gamma) doesn't fit:
`(1000).ln_gamma()` is `5905.220423209181`. It's `infinity` for zero, negative whole numbers and the
infinities. See [Speed and precision](#speed-and-precision).

```duckstruct
use math::{ Math }

// How many ways there are to choose `k` of `n`, by their logarithms.
f ln_choose(n: number, k: number) = (n + 1).ln_gamma() - (k + 1).ln_gamma() - (n - k + 1).ln_gamma()
print(ln_choose(52, 5).exp().round())    // 2598960
```

### `log10`

```duckstruct nocheck
f log10(self): number
```

Returns the base-10 logarithm of `x`: `(1000).log10()` is `3`. Like [`ln`](#ln), it's `nan`
for a negative number and `-infinity` for zero. Of a power of ten it's a whole number
exactly; see [Speed and precision](#speed-and-precision).

### `log1p`

```duckstruct nocheck
f log1p(self): number
```

Returns `(1 + x).ln()`, without the cancellation near zero, where `1 + x` has little of `x` left in it. It's
`-infinity` for -1, and `nan` below. See
[Speed and precision](#speed-and-precision).

```duckstruct
use math::{ Math }

print((1e-12).log1p())      // 9.999999999995e-13
print((1 + 1e-12).ln())     // 1.000088900581841e-12
```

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

### `remainder`

```duckstruct nocheck
f remainder(self, by: f64): number
```

Returns what's left of `x` after the whole number of `by`s nearest to it, so it's at most half of `by`, on either
side of zero. Of two as near, it's the even number of them. That's IEEE 754's remainder, and it's exact. `%`
leaves what's after the whole number toward zero, with the sign of `x`.

It's `nan` for an infinity, or a `by` of zero, and `x` itself for an infinite `by`.

```duckstruct
use math::{ Math }

print((7).remainder(4))         // -1
print(7 % 4)                    // 3
// How far an angle is from another, the short way round.
print((350.0 - 10.0).remainder(360))    // -20
```

### `round`

```duckstruct nocheck
f round(self): number
```

Returns the nearest whole number, with halves away from zero: `(2.5).round()` is `3` and
`(-2.5).round()` is `-3`.

### `round_even`

```duckstruct nocheck
f round_even(self): number
```

Returns the nearest whole number, with halves going to the even one: `(2.5).round_even()` is `2` and
`(3.5).round_even()` is `4`. Known as banker's rounding, it doesn't push the sum of many rounded numbers up, as
[`round`](#round) does.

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

### `sinh`

```duckstruct nocheck
f sinh(self): number
```

Returns the hyperbolic sine of `x`, `(x.exp() - (-x).exp()) / 2`: `(1).sinh()` is `1.1752011936438014`. See
[Speed and precision](#speed-and-precision).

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

### `tanh`

```duckstruct nocheck
f tanh(self): number
```

Returns the hyperbolic tangent of `x`, `x.sinh() / x.cosh()`, from -1 to 1: `(1).tanh()` is
`0.7615941559557649`. See
[Speed and precision](#speed-and-precision).

### `to_degrees`

```duckstruct nocheck
f to_degrees(self): number
```

Returns the angle `x`, in radians, in degrees: `pi.to_degrees()` is `180`. See [Angles](#angles).

### `to_radians`

```duckstruct nocheck
f to_radians(self): number
```

Returns the angle `x`, in degrees, in radians: `(180).to_radians()` is [`pi`](#pi). See [Angles](#angles).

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

### `epsilon`

```duckstruct nocheck
pub let epsilon = 0.0000000000000002220446049250313
```

The gap between 1 and the next larger number, 2 to the power -52. It's what an `f64`'s last digit is worth, relative
to its first.

### `infinity`

```duckstruct nocheck
pub let infinity = 1.0 / 0.0
```

A number larger than every other. `-infinity` is smaller than every other.

### `ln10`

```duckstruct nocheck
pub let ln10 = 2.302585092994046
```

The natural logarithm of 10.

### `ln2`

```duckstruct nocheck
pub let ln2 = 0.6931471805599453
```

The natural logarithm of 2: how many times a rate goes into the time it takes to double.

### `max_finite`

```duckstruct nocheck
pub let max_finite = 1797693134862315700...
```

The largest number that isn't an infinity, `1.7976931348623157e+308` (it's written out in full in the module).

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

### `sqrt2`

```duckstruct nocheck
pub let sqrt2 = 1.4142135623730951
```

The square root of 2.

### `tau`

```duckstruct nocheck
pub let tau = 6.283185307179586
```

τ, two π: a whole turn.

## Notes

### Angles

Angles are in radians: a whole turn is [`tau`](#tau). [`to_degrees`](#to_degrees) and [`to_radians`](#to_radians)
convert them.

```duckstruct
use math::{ Math, pi }

print((1).atan2(1).to_degrees())   // 45
print((90).to_radians().sin())     // 1
print((pi / 2).sin())              // 1
```

### NaN and infinities

Apart from [`is_nan`](#is_nan) and [`is_finite`](#is_finite), a method given a `nan` returns
`nan`: `(3).max(nan)` is `nan`. (The other exception is [`hypot`](#hypot) with an infinity.) So does [`clamp`](#clamp) with `low` above `high`, and
[`sqrt`](#sqrt) or [`ln`](#ln) of a negative number. [`log2`](#log2) and [`log10`](#log10)
are like `ln`: `nan` for a negative number, and `-infinity` for zero. An infinity stays one:
`infinity.floor()` is `infinity`.

### Worked out when compiling

Like the constants, the [exact methods](#speed-and-precision) called on numbers known when compiling are worked out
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
`is_finite`, `sqrt`, `round_even`, `fma`, `remainder`, `ldexp`, `frexp`, `to_degrees` and `to_radians` are the same
number on every platform. `exp`, `expm1`, `cbrt`, `hypot`, `pow`, the logarithms, and the trigonometric and hyperbolic
methods are within a unit or so in the last place of the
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

`log2` of a power of two, `log10` of a power of ten and `cbrt` of a cube are whole numbers exactly, and so is
`pow` of whole numbers when the result fits: `(2).pow(10)` is `1024` everywhere.

`erf` and `erfc` are written in Duckstruct, as fdlibm's (and Go's) rational approximations,
since JavaScript has no `erf`. They're within an ulp for `erf` and three for `erfc`. Below
1.25 they're only arithmetic, so the same on every platform; above, they use `exp`, and
take its last digit from the platform as it does.

`gamma` and `ln_gamma` are written in Duckstruct too, as Cephes' and fdlibm's approximations. `gamma` is within six
units in the last place, and exact for whole numbers up to 23. Up to 33, it's only arithmetic. `ln_gamma` is within
three, except near -2.457, -2.748 and the other negative numbers where it crosses zero: there it's within `1e-15` or so.

## See also

- [`bigfloat`](../bigfloat/): the same functions with as many digits as you ask for.
- [`stats`](../stats/): sums, means, spreads and distributions.
- [`random`](../random/): random numbers.
- [`complex`](../complex/): the same for complex numbers, such as the square root of a negative one.
