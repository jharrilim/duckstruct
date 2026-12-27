---
title: complex
description: Complex numbers, with the arithmetic operators and the functions of math for them.
tableOfContents:
  maxHeadingLevel: 4
---

Complex numbers, with the arithmetic operators and `sqrt`, `exp`, `ln`, `pow`, the trigonometric and the hyperbolic functions.

```duckstruct nocheck
use complex::{ Complex, i, polar }
```

**Backends:** both. `complex` is a builtin module: `use complex::...` means this one, not a
`complex.ds` of your own.

```duckstruct
use complex::{ Complex, i }

let z = Complex { re: 3, im: -4 }
print(z)                  // 3-4i
print(z * 2 + i)          // 6-7i
print(z * z)              // -7-24i
print(z / i)              // -4-3i
print(z.abs())            // 5
print(z.sqrt())           // 2-1i
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`polar`](#polar) | Returns the number `r` from zero, at `angle` radians from the positive real axis. |

### Types

| Name | Description |
| --- | --- |
| [`Complex`](#complex) | Is a complex number, of two `f64`s. |

### Constants

| Name | Description |
| --- | --- |
| [`i`](#i) | Is the square root of -1. |

## Functions

### `polar`

```duckstruct nocheck
f polar(r: f64, angle: f64): Complex
```

Returns the number `r` from zero, at `angle` radians from the positive real axis.

[`to_polar`](#complexto_polar) goes the other way.

```duckstruct
use complex::{ polar }
use math::{ pi }

let z = polar(2, pi / 2)
print(z.im)           // 2
print(z.abs())        // 2
```

## Types

### `Complex`

```duckstruct nocheck
pub struct Complex { re: f64, im: f64 = 0.0 }
```

Is a complex number, of two `f64`s. `re` is the real part, and `im` the imaginary one, which is 0 when it's left out.

It has these operators:

| | Right side | |
| --- | --- | --- |
| `+`, `-`, `*`, `/` | A `Complex` or any number | Returns a `Complex` |
| `-z` | | Returns a `Complex` |
| `==`, `!=` | A `Complex` | Compares both parts |

The number goes on the right: `z * 2`, as `2 * z` is an error. A `Complex` is never equal to a number, so `z == 3` is always false
(with a warning), and `z == Complex { re: 3 }` is what asks. Complex numbers have no order, so there's no `<`.

It's written as `3-4i`, by `print` and in a string, with each part as a number is. See [`ToString`](../prelude/#tostring).
JSON has its two fields: `{"re":3,"im":-4}`.

```duckstruct
use complex::{ Complex }

let zs = [Complex { re: 1, im: 2 }, Complex { re: 3 }]
let sum = for z in zs |Complex { re: 0 }| |sum| { sum + z }
print(sum)                       // 4+2i
print("half is ${sum / 2}")      // half is 2+1i
print(zs[1])                     // 3+0i
```

#### `Complex.abs`

```duckstruct nocheck
f abs(self): f64
```

Returns how far the number is from zero.

It doesn't overflow when the squares of its parts would.

```duckstruct
use complex::{ Complex }

print(Complex { re: 3, im: 4 }.abs())     // 5
```

#### `Complex.arg`

```duckstruct nocheck
f arg(self): f64
```

Returns the angle from the positive real axis, in radians, from `-pi` to `pi`.

`0` for zero.

```duckstruct
use complex::{ i }

print(i.arg())     // 1.5707963267948966
```

#### `Complex.conj`

```duckstruct nocheck
f conj(self): Complex
```

Returns the conjugate: the same number with the imaginary part's sign changed.

```duckstruct
use complex::{ Complex }

print(Complex { re: 3, im: 4 }.conj())     // 3-4i
```

#### `Complex.cos`

```duckstruct nocheck
f cos(self): Complex
```

Returns the cosine.

```duckstruct
use complex::{ i }

print(i.cos().re)     // 1.5430806348152437
```

#### `Complex.cosh`

```duckstruct nocheck
f cosh(self): Complex
```

Returns the hyperbolic cosine.

```duckstruct
use complex::{ i }
use math::{ Math }

print((i * 2).cosh().re == (2).cos())     // true
```

#### `Complex.exp`

```duckstruct nocheck
f exp(self): Complex
```

Returns `e` to the power of the number.

```duckstruct
use complex::{ i }
use math::{ pi }

print((i * pi).exp())     // -1+1.2246467991473532e-16i
```

#### `Complex.is_finite`

```duckstruct nocheck
f is_finite(self): boolean
```

Returns whether both parts are finite: neither infinite nor `nan`.

```duckstruct
use complex::{ i }

print((i / 0).is_finite())     // false
```

#### `Complex.is_nan`

```duckstruct nocheck
f is_nan(self): boolean
```

Returns whether either part is `nan`.

```duckstruct
use complex::{ i }

print((i / 0).is_nan())     // true
```

#### `Complex.ln`

```duckstruct nocheck
f ln(self): Complex
```

Returns the natural logarithm.

The one whose imaginary part is from `-pi` to `pi`. Of zero, it's `-Infinity+0i`. It loses no digits close to 1, where the logarithm is close to 0.

```duckstruct
use complex::{ Complex }

print(Complex { re: -1 }.ln())     // 0+3.141592653589793i
```

#### `Complex.pow`

```duckstruct nocheck
f pow(self, exponent: Complex | number): Complex
```

Returns the number to the power `exponent`.

A whole exponent from -64 to 64 is worked out by multiplying, so it's exact where the parts are small whole numbers. For another, it's `exp(exponent * ln(self))`, whose error grows with the size of the resulting angle.

To the power 0, every number is 1. Zero to a power whose real part is above 0 is 0, to a negative number is infinite, and to any other is `nan`.

```duckstruct
use complex::{ Complex, i }

let z = Complex { re: 1, im: 2 }
print(z.pow(3))        // -11-2i
print(z.pow(-1))       // 0.2-0.4i
print(i.pow(i).re)     // 0.20787957635076193
```

#### `Complex.sin`

```duckstruct nocheck
f sin(self): Complex
```

Returns the sine.

```duckstruct
use complex::{ i }

print(i.sin().im)     // 1.1752011936438014
```

#### `Complex.sinh`

```duckstruct nocheck
f sinh(self): Complex
```

Returns the hyperbolic sine.

```duckstruct
use complex::{ i }
use math::{ Math }

print((i * 2).sinh().im == (2).sin())     // true
```

#### `Complex.sqrt`

```duckstruct nocheck
f sqrt(self): Complex
```

Returns the square root whose real part is 0 or above.

Of a negative number, the imaginary part has the sign of the number's own: see [where values jump](#where-values-jump). The other root is its negative.

```duckstruct
use complex::{ Complex }

print(Complex { re: -4 }.sqrt())             // 0+2i
print(Complex { re: 3, im: -4 }.sqrt())      // 2-1i
```

#### `Complex.tan`

```duckstruct nocheck
f tan(self): Complex
```

Returns the tangent.

```duckstruct
use complex::{ i }

print(i.tan().im)     // 0.7615941559557649
```

#### `Complex.tanh`

```duckstruct nocheck
f tanh(self): Complex
```

Returns the hyperbolic tangent.

```duckstruct
use complex::{ i }
use math::{ Math }

print((i * 2).tanh().im == (2).tan())     // true
```

#### `Complex.to_polar`

```duckstruct nocheck
f to_polar(self): (f64, f64)
```

Returns how far the number is from zero, and its angle: [`abs`](#complexabs) and [`arg`](#complexarg).

[`polar`](#polar) goes the other way.

```duckstruct
use complex::{ i }

print((i * 2).to_polar())     // (2, 1.5707963267948966)
```

## Constants

### `i`

```duckstruct nocheck
let i: Complex
```

Is the square root of -1. With it, a number is written about as it is on paper: `i * 2 + 3`.

A name of the program's own hides it, as in `for i in 0..10`. Where that's in the way, `use complex` and `complex::i` keep them apart.

```duckstruct
use complex::{ i }

print(i * i)           // -1+0i
print(i * 2 + 3)       // 3+2i
```

## Notes

### Where values jump

A square root, a logarithm and an angle jump as a number crosses the negative real axis. Which side a number on the axis is on goes by
the sign of its imaginary part, and `-0.0` counts as below. That's what C, Python and NumPy do.

```duckstruct
use complex::{ Complex }

print(Complex { re: -4, im: 0.0 }.sqrt())      // 0+2i
print(Complex { re: -4, im: -0.0 }.sqrt())     // 0-2i
```

### Infinities and `nan`

Nothing here stops the program. Dividing by zero returns infinities and `nan`s, as it does for numbers. When a result is too large for an `f64`, its parts
are infinite or `nan`, as multiplying can take one infinity from another. Python's `cmath` raises an error for both.

Dividing works out a result that fits even when the squares of the parts wouldn't.

### How exact it is

`+` and `-` round each part once. For the rest, the distance between the result and the right one is within 4 units in the last place of the
result's size. A part that's much smaller than the other can have fewer right digits, as in `(i * pi).exp()`, whose imaginary part should be 0. A
[`pow`](#complexpow) that isn't worked out by multiplying is within 8 for a small real exponent, and further off for large ones.

The last digits can differ between platforms, as those of [`math`'s functions](../math/) do.

## See also

- [`math`](../math/): the same functions of numbers, and `pi`.
- [`Add` and the other operators](../prelude/) for a type of your own.
