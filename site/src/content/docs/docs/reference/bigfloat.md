---
title: bigfloat
description: Floats with as many digits as you ask for, with the arithmetic operators, square roots, powers, logarithms and trigonometry.
tableOfContents:
  maxHeadingLevel: 4
---

Floats with as many digits as you ask for, with the arithmetic operators, square roots, powers, logarithms and trigonometry.

```duckstruct nocheck
use bigfloat::{ BigFloat }
```

**Backends:** both. `bigfloat` is a builtin module: `use bigfloat::...` means this one, not a `bigfloat.ds` of
your own.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(2, 100).sqrt())     // 1.414213562373095048801688724209
print(BigFloat::pi(200))               // 3.141592653589793238462643383279502884197169399375105820974944
let x = BigFloat::of(1, 100) / 3
print(x.sin().pow(2) + x.cos().pow(2)) // 1
```

## Index

### Types

| Name | Description |
| --- | --- |
| [`BigFloat`](#bigfloat) | Is a float with a precision of its own. |
| [`BigFloatError`](#bigfloaterror) | Says why text isn't a number. |

## Types

### `BigFloat`

```duckstruct nocheck
pub opaque struct BigFloat
```

Is a float with a precision of its own, in bits. Three digits take about ten bits: an `f64` has 53, which are 16 digits, and the 256 that a `BigFloat` has unless you say otherwise are 77. It has these operators:

| | Right side | |
| --- | --- | --- |
| `+`, `-`, `*`, `/` | A `BigFloat` or an integer of any type | Returns a `BigFloat` |
| `-x` | | Returns a `BigFloat` |
| `<`, `<=`, `>`, `>=` | A `BigFloat` or an integer of any type | Compares the numbers |
| `==`, `!=` | A `BigFloat` | Compares the numbers and their precisions |

What an operator returns has the larger of the two sides' precisions. An integer has none, so `x + 1` is as precise as `x`. The result is rounded to the nearest, and from halfway to the even one, as an `f64`'s is.

`==` is false for two of different precisions, even if they're the same number: `x.compare(y) == 0` asks only about the number.

There are no infinities, no `nan` and no `-0`. Where an `f64` would be one, it **stops the program**: dividing by zero, or the square root of a number below 0.

The integer goes on the right: `x * 2`, as `2 * x` is an error. A `BigFloat` is never equal to an integer, so `x == 5` is always false (with a warning). A float is an error, as it only has 53 good
bits: convert one with [`from_f64`](#bigfloatfrom_f64), or write the number as text for [`parse`](#bigfloatparse).

It's written with the fewest digits that read back as the same number, by `print` and in a string, and with an exponent where an `f64` has one. See [`ToString`](../prelude/#tostring).

It can be a map's key. JSON has no form for it: write `x.to_string()`, and read it with [`BigFloat::parse`](#bigfloatparse).

In the signatures below, `integer` is any of `i64`, `u64`, `i32`, `u32`, `i16`, `u16`, `i8` and `u8`.

```duckstruct
use bigfloat::{ BigFloat }

// Newton's way to a square root: the good digits double with each step.
let two = BigFloat::of(2, 400)
let guess = for _ in 0..9 |BigFloat::of(1, 400)| |x| { (x + two / x) / 2 }
print((guess - two.sqrt()).abs() < BigFloat::parse("1e-119")?)     // true
```

#### `BigFloat.abs`

```duckstruct nocheck
f abs(self): BigFloat
```

Returns the number without its minus.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(-5).abs())     // 5
```

#### `BigFloat.acos`

```duckstruct nocheck
f acos(self): BigFloat
```

Returns the angle whose cosine is the number, in radians, from 0 to pi.

**Stops the program** when the number isn't from -1 to 1.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(-1, 60).acos())     // 3.141592653589793237
```

#### `BigFloat.asin`

```duckstruct nocheck
f asin(self): BigFloat
```

Returns the angle whose sine is the number, in radians, from -pi/2 to pi/2.

**Stops the program** when the number isn't from -1 to 1.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(1, 60).asin())     // 1.570796326794896619
```

#### `BigFloat.atan`

```duckstruct nocheck
f atan(self): BigFloat
```

Returns the angle whose tangent is the number, in radians, from -pi/2 to pi/2.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(1, 60).atan())     // 0.785398163397448309
```

#### `BigFloat.cos`

```duckstruct nocheck
f cos(self): BigFloat
```

Returns the cosine of an angle in radians.

**Stops the program** when the angle isn't less than 2 to the power 100,000.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(1, 60).cos())     // 0.540302305868139717
```

#### `BigFloat.exp`

```duckstruct nocheck
f exp(self): BigFloat
```

Returns e to the power of the number.

**Stops the program** when the result is too large or too small to hold.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(1, 100).exp())     // 2.71828182845904523536028747135
```

#### `BigFloat::from_f64`

```duckstruct nocheck
f from_f64(x: f64, precision: i32 = 256): Option<BigFloat>
```

Returns the number that a float holds.

It's exact when `precision` is 53 or more, so 0.1 shows what a float makes of it. `Option::None` for an infinity or `nan`.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::from_f64(0.5))     // Option::Some { value: 0.5 }
print(BigFloat::from_f64(0.1))     // Option::Some { value: 0.1000000000000000055511151231257827021181583404541015625 }
```

#### `BigFloat::from_rational`

```duckstruct nocheck
f from_rational(n: Rational, precision: i32 = 256): BigFloat
```

Returns the nearest to a [`Rational`](../rational/#rational).

```duckstruct
use bigfloat::{ BigFloat }
use rational::{ Rational }

print(BigFloat::from_rational(Rational::of(2, 3), 60))     // 0.666666666666666667
```

#### `BigFloat.ln`

```duckstruct nocheck
f ln(self): BigFloat
```

Returns the natural logarithm: what e has to be raised to for the number.

For another base, divide by that base's: `x.ln() / BigFloat::of(10).ln()`.

**Stops the program** when the number isn't above 0.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(2, 100).ln())     // 0.693147180559945309417232121458
```

#### `BigFloat::of`

```duckstruct nocheck
f of(n: BigInt | integer, precision: i32 = 256): BigFloat
```

Returns the whole number `n`, rounded to `precision` bits.

**Stops the program** when `precision` is below 1.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(1) / 3)         // 0.333333333333333333333333333333333333333333333333333333333333333333333333333335
print(BigFloat::of(1, 60) / 3)     // 0.3333333333333333335
```

#### `BigFloat::parse`

```duckstruct nocheck
f parse(text: string, precision: i32 = 256): Result<BigFloat, BigFloatError>
```

Reads a number from text, rounded to `precision` bits.

It reads what a string's [`to_number`](../strings/#to_number) does. An exponent is from -300,000,000 to 300,000,000.

**Errors:** a [`BigFloatError`](#bigfloaterror) when it isn't that.

**Stops the program** when `precision` is below 1.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::parse("0.1")? + BigFloat::parse("0.2")?)     // 0.3
print(BigFloat::parse("6.02214076e23", 100)?)                // 6.02214076e+23
```

#### `BigFloat::pi`

```duckstruct nocheck
f pi(precision: i32 = 256): BigFloat
```

Returns pi.

It's quick up to about 1,100 bits, which are known. After that it's worked out each time: 10,000 digits take 30 ms.

**Stops the program** when `precision` is below 1.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::pi(100))     // 3.14159265358979323846264338328
```

#### `BigFloat.pow`

```duckstruct nocheck
f pow(self, exponent: BigFloat | integer): BigFloat
```

Returns the number to the power `exponent`, whole or not.

To the power 0, it's 1.

**Stops the program** when the number is below 0 and `exponent` isn't whole, or the number is 0 and `exponent` is below 0.

```duckstruct
use bigfloat::{ BigFloat }

let two = BigFloat::of(2, 100)
print(two.pow(-3))                            // 0.125
print(two.pow(BigFloat::of(1, 100) / 12))     // 1.059463094359295264561825294946
```

#### `BigFloat.precision`

```duckstruct nocheck
f precision(self): i32
```

Returns how many bits the number has.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(1).precision())     // 256
```

#### `BigFloat.round`

```duckstruct nocheck
f round(self, rounding: Rounding = Rounding::HalfEven): BigInt
```

Returns the nearest whole number, as a [`BigInt`](../big/#bigint).

[`Rounding`](../decimal/#rounding) is `decimal`'s, and says which way, if it isn't to the nearest or there are two.

```duckstruct
use bigfloat::{ BigFloat }
use decimal::{ Rounding }

let x = BigFloat::of(7) / 3
print(x.round())                       // 2
print(x.round(Rounding::Ceiling))      // 3
```

#### `BigFloat.sign`

```duckstruct nocheck
f sign(self): i32
```

Returns -1, 0 or 1, for a number below, at or above 0.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(-5).sign())     // -1
```

#### `BigFloat.sin`

```duckstruct nocheck
f sin(self): BigFloat
```

Returns the sine of an angle in radians.

**Stops the program** when the angle isn't less than 2 to the power 100,000.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(1, 60).sin())     // 0.841470984807896507
```

#### `BigFloat.sqrt`

```duckstruct nocheck
f sqrt(self): BigFloat
```

Returns the square root, rounded to the nearest.

**Stops the program** when the number is below 0.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(2, 100).sqrt())     // 1.414213562373095048801688724209
```

#### `BigFloat.tan`

```duckstruct nocheck
f tan(self): BigFloat
```

Returns the tangent of an angle in radians.

**Stops the program** when the angle isn't less than 2 to the power 100,000.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::of(1, 60).tan())     // 1.55740772465490223
```

#### `BigFloat.to_decimal`

```duckstruct nocheck
f to_decimal(self, places: i32, rounding: Rounding = Rounding::HalfEven): Decimal
```

Returns the number as a [`Decimal`](../decimal/#decimal), rounded to `places` places after the point.

It's rounded as [`Decimal.round`](../decimal/#decimalround) does.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::pi().to_decimal(20))     // 3.14159265358979323846
```

#### `BigFloat.to_f64`

```duckstruct nocheck
f to_f64(self): f64
```

Returns the nearest `f64`.

It's an infinity when the number is too large for one.

```duckstruct
use bigfloat::{ BigFloat }

print(BigFloat::pi().to_f64())     // 3.141592653589793
```

#### `BigFloat.to_rational`

```duckstruct nocheck
f to_rational(self): Rational
```

Returns the number as a [`Rational`](../rational/#rational), exactly.

```duckstruct
use bigfloat::{ BigFloat }

print((BigFloat::of(3) / 8).to_rational())     // 3/8
```

#### `BigFloat.with_precision`

```duckstruct nocheck
f with_precision(self, precision: i32): BigFloat
```

Returns the number rounded to `precision` bits.

With more than it had, it's the same number: the digits it lost don't come back.

**Stops the program** when `precision` is below 1.

```duckstruct
use bigfloat::{ BigFloat }

let x = BigFloat::of(1) / 3
print(x.with_precision(30))                        // 0.3333333335
print(x.with_precision(30).with_precision(60))     // 0.3333333334885537624
```

### `BigFloatError`

```duckstruct nocheck
pub struct BigFloatError { reason: string, at: i32 }
```

Says why text isn't a number. `reason` is what's wrong, and `at` is at which character, counted from 0. It implements
[`Error`](../prelude/#error).

```duckstruct
use bigfloat::{ BigFloat }

match BigFloat::parse("1.2.3") {
  Result::Ok { value } => print(value),
  Result::Err { error } => print(error.message()),     // `.` isn't a digit at character 3
}
```

## Notes

### Which precision to choose

Take the digits you need, times 3.33, and some more for what's lost on the way. A long calculation loses a little with each step, and taking two numbers that are almost the same from each other loses all the digits they
share. To see whether there are enough, run it again with twice as many bits, and compare:

```duckstruct
use bigfloat::{ BigFloat }

f steps(bits: i32) = {
  let from = BigFloat::parse("0.1", bits)?
  (for _ in 0..100 |from| |x| { x * 4 * (-x + 1) }).to_f64()
}
print(steps(53)?)      // 0.37244749676375793
print(steps(256)?)     // 0.9301089741865547
print(steps(512)?)     // 0.9301089741865547
```

### How exact the functions are

`+`, `-`, `*`, `/`, [`sqrt`](#bigfloatsqrt), [`parse`](#bigfloatparse) with an exponent within 20,000 and the conversions return the nearest number there is. The other functions work with 40 bits more than they return. So theirs is the nearest too, but
where the answer is so close to halfway between two that those can't tell, when it can be the other. The two backends agree.

### Speed

For 256 bits, natively: 60 to 90 ns for `+`, `-` and `*`, 0.2 µs for `/`, 0.8 µs for `sqrt`, and 3 to 5 µs for the other functions. In JavaScript, `+`, `-` and `*` take 0.6 to 1.6 µs, and the functions about 20 µs. An `f64` is
hundreds of times faster, so use one where 16 digits will do.

### How large and small a number can be

From about 1e-600,000,000 to 1e600,000,000. One past that **stops the program**.

## See also

- [`math`](../math/): the same functions for an `f64`.
- [`decimal`](../decimal/): exact numbers in base 10, such as money.
- [`rational`](../rational/): exact fractions.
- [`big`](../big/): whole numbers of any size.
