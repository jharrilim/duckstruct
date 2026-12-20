---
title: math
description: Mathematical constants, and the methods the Math trait gives numbers.
---

```duckstruct nocheck
use math::{ Math, pi, tau, e, infinity, nan }
```

`math` is a builtin module: `use math::...` means this one, not a `math.ds` of your own.

## Constants

| Name | Is |
|---|---|
| `pi` | π, `3.141592653589793`: a circle's circumference divided by its diameter |
| `tau` | τ, `6.283185307179586`: two π, a whole turn |
| `e` | `2.718281828459045`, the base of natural logarithms |
| `infinity` | A number larger than every other; `-infinity` is smaller than every other |
| `nan` | "Not a number": what an undefined calculation like `0 / 0` gives |

```duckstruct
use math::{ pi }

f area(r: number) = pi * r * r
print(area(2))   // 12.566370614359172
```

The constants are numbers known as the program is compiled, so `area(2)` above is worked
out then, as `2 * 3` would be.

`nan` equals nothing, not even itself: `nan == nan` is `false` and `nan != nan` is `true`.
Use `x.is_nan()` to ask whether a number is `nan`.

## Methods

Importing the `Math` trait gives numbers these methods (see
[Traits and their methods](../../modules-and-imports/#traits-and-their-methods)):

| Method | Gives |
|---|---|
| `x.floor()` | The nearest whole number at or below `x`: `(-2.5).floor()` is `-3` |
| `x.ceil()` | The nearest whole number at or above `x`: `(-2.5).ceil()` is `-2` |
| `x.trunc()` | `x` without its fraction, toward zero: `(-2.5).trunc()` is `-2` |
| `x.round()` | The nearest whole number, with halves away from zero: `(2.5).round()` is `3` and `(-2.5).round()` is `-3` |
| `x.abs()` | `x` without its sign: `(-3).abs()` is `3` |
| `x.sign()` | `1` for a positive `x`, `-1` for a negative one, `0` for zero |
| `x.min(y)` | The smaller of `x` and `y` |
| `x.max(y)` | The larger of `x` and `y` |
| `x.clamp(low, high)` | `x` kept between `low` and `high`: `(7).clamp(0, 5)` is `5` |
| `x.is_nan()` | Whether `x` is `nan` |
| `x.is_finite()` | Whether `x` is neither `nan` nor an infinity |
| `x.sqrt()` | The square root of `x`: `(16).sqrt()` is `4`, and `(-1).sqrt()` is `nan` |
| `x.exp()` | `e` to the power `x`: `(0).exp()` is `1` |
| `x.log2()` | The base-2 logarithm of `x`: `(8).log2()` is `3`, and `(10).log2()` is `3.321928094887362` |
| `x.log10()` | The base-10 logarithm of `x`: `(1000).log10()` is `3` |
| `x.pow(y)` | `x` to the power `y`: `(2).pow(10)` is `1024`, `(2).pow(0.5)` is `1.4142135623730951`, and `(-8).pow(1 / 3)` is `nan` (a negative number's powers are whole-number powers only) |
| `x.sin()`, `x.cos()`, `x.tan()` | The sine, cosine and tangent of the angle `x`, in radians: `(pi / 2).sin()` is `1` |
| `x.asin()`, `x.acos()`, `x.atan()` | The angle, in radians, whose sine, cosine or tangent is `x`: `(1).atan()` is `0.7853981633974483` (π / 4), and `(2).asin()` is `nan` |
| `y.atan2(x)` | The angle, in radians, from the positive x axis to the point (x, y), between -π and π: `(1).atan2(-1)` is `2.356194490192345` (3π / 4) |
| `x.ln()` | The natural logarithm of `x` (the power `e` is raised to, to give `x`): `(1).ln()` is `0`, `(0).ln()` is `-infinity`, and `(-1).ln()` is `nan` |
| `x.erf()` | The error function, from -1 to 1: `(1).erf()` is `0.8427007929497149`. The chance that a normal value lies within `x` standard deviations of its mean is `(x / (2).sqrt()).erf()`; [`stats::normal_cdf`](../stats/#distributions) is built on it |
| `x.erfc()` | `1 - x.erf()`, without the cancellation for large `x`: `(10).erfc()` is about `2.09e-45`, where `1 - (10).erf()` is `0` |

```duckstruct
use math::{ Math }

f percent(done: number, total: number) = (done / total * 100).round().clamp(0, 100)

print(percent(1, 3))    // 33
print(percent(5, 4))    // 100

f distance(x: number, y: number) = (x * x + y * y).sqrt()
print(distance(3, 4))   // 5
```

Angles are in radians: a whole turn is `tau`, and degrees convert with `pi / 180`.

```duckstruct
use math::{ Math, pi }

f degrees(radians: number) = radians * 180 / pi
print(degrees((1).atan2(1)))   // 45
print((pi / 2).sin())          // 1
```

Apart from `is_nan` and `is_finite`, a method given a `nan` gives `nan` back:
`(3).max(nan)` is `nan`. So does `clamp` with `low` above `high`, and `sqrt` or `ln` of a
negative number. `log2` and `log10` are like `ln`: `nan` for a negative number, and
`-infinity` for zero.

`pow`'s special cases are JavaScript's (`**`), on both backends: `x.pow(0)` is `1` for
every `x`, `nan` included; `(1).pow(nan)` and `(1).pow(infinity)` are `nan`; and zero to a
negative power is an infinity, negative for `-0` and an odd power (`(-0).pow(-3)` is
`-infinity`). An infinity stays one: `infinity.floor()` is `infinity`.

Like the constants, the exact methods (all but `exp`, `ln`, `log2`, `log10`, `pow`, `erf`,
`erfc` and the trigonometric ones)
called on numbers known when compiling are worked out then: `(2).sqrt()` compiles to
`1.4142135623730951`.

## Speed and precision

The methods are the platform's own functions: JavaScript's `Math.floor`, `Math.exp` and
the rest, and on LLVM its intrinsics, which become the C math library's functions or
single instructions. They run as fast as they would in a program written for that
platform.

`floor`, `ceil`, `trunc`, `round`, `abs`, `sqrt` and the rest of the methods above `exp` in
the table are exact: the same number on every platform. `exp`, `ln`, `log2`, `log10`,
`pow` and the trigonometric methods are within a unit or so in the last place of the true value, but each platform
rounds them its own way, so the last digit can differ between backends, or between
browsers. They're left until the program runs, so a program never mixes a value worked out
while compiling with one from its platform. Compare their results with a tolerance rather
than `==`:

```duckstruct
use math::{ Math }

f near(a: number, b: number) = (a - b).abs() <= 0.000000000001 * b.abs()

print(near((10).ln().exp(), 10))   // true
```

`log2` of a power of two and `log10` of a power of ten are whole numbers exactly, and so is
`pow` of whole numbers when the result fits: `(2).pow(10)` is `1024` everywhere.

`erf` and `erfc` are written in Duckstruct, as fdlibm's (and Go's) rational approximations,
since JavaScript has no `erf`. They're within an ulp for `erf` and three for `erfc`. Below
1.25 they're only arithmetic, so the same on every platform; above, they use `exp`, and
take its last digit from the platform as it does.
