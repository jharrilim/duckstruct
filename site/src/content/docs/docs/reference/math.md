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
| `x.ln()` | The natural logarithm of `x` (the power `e` is raised to, to give `x`): `(1).ln()` is `0`, `(0).ln()` is `-infinity`, and `(-1).ln()` is `nan` |

```duckstruct
use math::{ Math }

f percent(done: number, total: number) = (done / total * 100).round().clamp(0, 100)

print(percent(1, 3))    // 33
print(percent(5, 4))    // 100

f distance(x: number, y: number) = (x * x + y * y).sqrt()
print(distance(3, 4))   // 5
```

Apart from `is_nan` and `is_finite`, a method given a `nan` gives `nan` back:
`(3).max(nan)` is `nan`. So does `clamp` with `low` above `high`, and `sqrt` or `ln` of a
negative number. `log2` and `log10` are like `ln`: `nan` for a negative number, and
`-infinity` for zero.

`pow`'s special cases are C's: `x.pow(0)` is `1` and `(1).pow(y)` is `1` for every `x` and
`y`, `nan` included; `(-1).pow(infinity)` is `1`; and zero to a negative power is an
infinity, negative for `-0` and an odd power (`(-0).pow(-3)` is `-infinity`). JavaScript's
`**` gives `nan` for some of these; duckstruct gives C's answer on both backends.
An infinity stays one: `infinity.floor()` is `infinity`.

Like the constants, a method called on numbers known when compiling is worked out then,
`sqrt` included: `(2).sqrt()` compiles to `1.4142135623730951`.

## Exact results

Every method gives the same number on either backend, and when it's worked out while
compiling, to the last digit. A program prints the same thing however it's compiled.

`sqrt` is correctly rounded: the nearest number to the true square root. `exp`, `ln`,
`log2`, `log10` and `pow` are within one unit in the last place of the true value, and are the nearest number
for most inputs. They're written in duckstruct, from the algorithms of fdlibm (the library
Java's `StrictMath` uses; `log2` and `log10` from FreeBSD's, which build on it), so `(1).exp()` is `2.7182818284590455`, as it is in Java,
where `e` itself is `2.718281828459045`. `log2` of a power of two and `log10` of a power of ten are whole numbers exactly. `pow` gives fdlibm's results except for a base
within a millionth of 1 raised to a power above 2^31, where fdlibm can be hundreds of
units off and duckstruct stays within one.
