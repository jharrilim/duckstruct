---
title: rational
description: Exact fractions, such as 1/3, with the arithmetic operators, and how to round one or find a simpler one close by.
tableOfContents:
  maxHeadingLevel: 4
---

Exact fractions, such as 1/3, with the arithmetic operators, and how to round one or find a simpler one close by.

```duckstruct nocheck
use rational::{ Rational }
```

**Backends:** both. `rational` is a builtin module: `use rational::...` means this one, not a `rational.ds` of
your own.

```duckstruct
use rational::{ Rational }

let third = Rational::of(1, 3)
print(third + Rational::of(1, 6))        // 1/2
print(third * 3 == Rational::of(1))      // true
print(third.to_f64())                    // 0.3333333333333333
```

## Index

### Types

| Name | Description |
| --- | --- |
| [`Rational`](#rational) | Is an exact fraction. |
| [`RationalError`](#rationalerror) | Says why text isn't a fraction. |

## Types

### `Rational`

```duckstruct nocheck
pub opaque struct Rational
```

Is an exact fraction: a whole number of any size divided by another. It has these operators:

| | Right side | |
| --- | --- | --- |
| `+`, `-`, `*`, `/` | A `Rational` or an integer of any type | Returns a `Rational`, exactly |
| `%` | The same | Returns what's left, with the sign of the left side, exactly |
| `-x` | | Returns a `Rational` |
| `<`, `<=`, `>`, `>=` | A `Rational` or an integer of any type | Compares the numbers |
| `==`, `!=` | A `Rational` | Compares the numbers |

Dividing by zero **stops the program**.

It's always in lowest terms: 2/6 is 1/3, and the two are equal. It's written as `1/3`, by `print` and in a string, and a whole one as `3`. See
[`ToString`](../prelude/#tostring).

The integer goes on the right: `x * 2`, as `2 * x` is an error. A `Rational` is never equal to an integer, so `x == 5` is always false (with a warning):
`x == Rational::of(5)` is what asks. A float is an error: convert one with [`from_f64`](#rationalfrom_f64).

It can be a map's key. JSON has no form for it: write `x.to_string()`, and read it with [`Rational::parse`](#rationalparse).

In the signatures below, `integer` is any of `i64`, `u64`, `i32`, `u32`, `i16`, `u16`, `i8` and `u8`.

```duckstruct
use rational::{ Rational }

let sum = for n in 1..=10 |Rational::of(0)| |sum| { sum + Rational::of(1, n) }
print(sum)                       // 7381/2520
print(sum.to_decimal(6))         // 2.928968
```

#### `Rational.abs`

```duckstruct nocheck
f abs(self): Rational
```

Returns the number without its minus.

```duckstruct
use rational::{ Rational }

print(Rational::of(-1, 2).abs())     // 1/2
```

#### `Rational.denominator`

```duckstruct nocheck
f denominator(self): BigInt
```

Returns the number below the line, in lowest terms, as a [`BigInt`](../big/#bigint).

It's above 0, and 1 for a whole number.

```duckstruct
use rational::{ Rational }

print(Rational::of(6, -4).denominator())     // 2
```

#### `Rational::from_decimal`

```duckstruct nocheck
f from_decimal(n: Decimal): Rational
```

Returns a [`Decimal`](../decimal/#decimal) as a fraction, exactly.

```duckstruct
use rational::{ Rational }
use decimal::{ Decimal }

print(Rational::from_decimal(Decimal::of(125, 2)))     // 5/4
```

#### `Rational::from_f64`

```duckstruct nocheck
f from_f64(x: f64): Option<Rational>
```

Returns the number that a float is written as.

That's the shortest one that reads back as the same float, as [`Decimal::from_f64`](../decimal/#decimalfrom_f64) has it. `Option::None` for an infinity or `nan`.

For a float that was worked out, such as 1.0 / 3.0, [`limit_denominator`](#rationallimit_denominator) finds the fraction it came from.

```duckstruct
use rational::{ Rational }

print(Rational::from_f64(0.1))                                    // Option::Some { value: 1/10 }
print(Rational::parse("0.3333333333")?.limit_denominator(100))     // 1/3
```

#### `Rational.inverse`

```duckstruct nocheck
f inverse(self): Rational
```

Returns 1 divided by the number.

**Stops the program** when it's 0.

```duckstruct
use rational::{ Rational }

print(Rational::of(-2, 3).inverse())     // -3/2
```

#### `Rational.limit_denominator`

```duckstruct nocheck
f limit_denominator(self, most: BigInt | integer): Rational
```

Returns the closest fraction whose denominator is at most `most`.

Of two that are as close, it's the one with the smaller denominator, or if they're equal the one closer to 0.

**Stops the program** when `most` isn't above 0.

```duckstruct
use rational::{ Rational }

let pi = Rational::parse("3.14159265358979")?
print(pi.limit_denominator(10))       // 22/7
print(pi.limit_denominator(1000))     // 355/113
```

#### `Rational.numerator`

```duckstruct nocheck
f numerator(self): BigInt
```

Returns the number above the line, in lowest terms, as a [`BigInt`](../big/#bigint).

The fraction's sign is its sign.

```duckstruct
use rational::{ Rational }

print(Rational::of(6, -4).numerator())     // -3
```

#### `Rational::of`

```duckstruct nocheck
f of(numerator: BigInt | integer, denominator: BigInt | integer = 1): Rational
```

Returns `numerator` divided by `denominator`.

**Stops the program** when `denominator` is 0.

```duckstruct
use rational::{ Rational }

print(Rational::of(2, 6))     // 1/3
print(Rational::of(5))        // 5
```

#### `Rational::parse`

```duckstruct nocheck
f parse(text: string): Result<Rational, RationalError>
```

Reads a fraction from text.

It's two whole numbers with a `/` between them and a sign or none before them, such as `-1/3`, or a number that [`Decimal::parse`](../decimal/#decimalparse) reads, such as `0.125`. There are no spaces.

**Errors:** a [`RationalError`](#rationalerror) when it isn't that, or the denominator is 0.

```duckstruct
use rational::{ Rational }

print(Rational::parse("-2/6")?)      // -1/3
print(Rational::parse("0.125")?)     // 1/8
```

#### `Rational.pow`

```duckstruct nocheck
f pow(self, exponent: i32): Rational
```

Returns the number to the power `exponent`, exactly.

Below 0, it's the [`inverse`](#rationalinverse) to the power `-exponent`.

**Stops the program** when the number is 0 and `exponent` is below 0.

```duckstruct
use rational::{ Rational }

print(Rational::of(2, 3).pow(3))      // 8/27
print(Rational::of(2, 3).pow(-2))     // 9/4
```

#### `Rational.round`

```duckstruct nocheck
f round(self, rounding: Rounding = Rounding::HalfEven): BigInt
```

Returns the nearest whole number, as a [`BigInt`](../big/#bigint).

[`Rounding`](../decimal/#rounding) is `decimal`'s, and says which way, if it isn't to the nearest or there are two.

```duckstruct
use rational::{ Rational }
use decimal::{ Rounding }

let x = Rational::of(7, 3)
print(x.round())                       // 2
print(x.round(Rounding::Ceiling))      // 3
```

#### `Rational.sign`

```duckstruct nocheck
f sign(self): i32
```

Returns -1, 0 or 1, for a number below, at or above 0.

```duckstruct
use rational::{ Rational }

print(Rational::of(-1, 2).sign())     // -1
```

#### `Rational.to_big`

```duckstruct nocheck
f to_big(self): Option<BigInt>
```

Returns the number as a [`BigInt`](../big/#bigint), or `Option::None` when it isn't whole.

[`round`](#rationalround) makes it whole.

```duckstruct
use rational::{ Rational }

print(Rational::of(6, 3).to_big())     // Option::Some { value: 2 }
print(Rational::of(1, 3).to_big())     // Option::None
```

#### `Rational.to_decimal`

```duckstruct nocheck
f to_decimal(self, places: i32, rounding: Rounding = Rounding::HalfEven): Decimal
```

Returns the number as a [`Decimal`](../decimal/#decimal), rounded to `places` places after the point.

Most fractions have no exact one. It's rounded as [`Decimal.round`](../decimal/#decimalround) does.

```duckstruct
use rational::{ Rational }
use decimal::{ Rounding }

print(Rational::of(2, 3).to_decimal(4))                       // 0.6667
print(Rational::of(2, 3).to_decimal(4, Rounding::Down))       // 0.6666
```

#### `Rational.to_f64`

```duckstruct nocheck
f to_f64(self): f64
```

Returns the nearest `f64`.

It's an infinity when the number is too large for one.

```duckstruct
use rational::{ Rational }

print(Rational::of(1, 8).to_f64())     // 0.125
```

#### `Rational.to_i64`

```duckstruct nocheck
f to_i64(self): Option<i64>
```

Returns the number as an `i64`, or `Option::None` when it isn't whole or doesn't fit in one.

```duckstruct
use rational::{ Rational }

print(Rational::of(6, 3).to_i64())     // Option::Some { value: 2 }
print(Rational::of(1, 3).to_i64())     // Option::None
```

### `RationalError`

```duckstruct nocheck
pub struct RationalError { reason: string, at: i32 }
```

Says why text isn't a fraction. `reason` is what's wrong, and `at` is at which character, counted from 0. It implements
[`Error`](../prelude/#error).

```duckstruct
use rational::{ Rational }

match Rational::parse("1/0") {
  Result::Ok { value } => print(value),
  Result::Err { error } => print(error.message()),     // the denominator is 0 at character 2
}
```

## Notes

### How long the numbers get

Adding fractions with different denominators multiplies those, so the numbers grow with each step. The sum of 1/1 to 1/2000 has more than 800 digits on each side of the line. For a long calculation whose last
digits don't matter, floats are hundreds of times faster. [`limit_denominator`](#rationallimit_denominator) keeps the numbers short, at the cost of being exact.

A few digits take 120 to 160 ns natively for `+`, `*` and `/`, and about 0.6 µs in JavaScript. The numbers are [`BigInt`](../big/)s, and have
[as many digits as one can](../big/#how-large-a-number-can-be).

### Units

Ratios between units are exact, and stay so when they're multiplied:

```duckstruct
use rational::{ Rational }

let inch = Rational::of(254, 10000)     // in metres
let foot = inch * 12
let mile = foot * 5280
print(mile)                             // 201168/125
print(mile / foot)                      // 5280
```

## See also

- [`bigfloat`](../bigfloat/): floats with as many digits as you ask for.
- [`decimal`](../decimal/): exact numbers in base 10, which money is better as.
- [`big`](../big/): whole numbers of any size.
- [`math`](../math/): functions of floats.
