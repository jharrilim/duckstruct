---
title: decimal
description: Exact numbers in base 10, for money and anything else where 0.1 + 0.2 has to be 0.3, with a choice of how to round.
tableOfContents:
  maxHeadingLevel: 4
---

Exact numbers in base 10, for money and anything else where `0.1 + 0.2` has to be `0.3`, with a choice of how to round.

```duckstruct nocheck
use decimal::{ Decimal, Rounding }
```

**Backends:** both. `decimal` is a builtin module: `use decimal::...` means this one, not a `decimal.ds` of
your own.

```duckstruct
use decimal::{ Decimal, Rounding }

let price = Decimal::parse("19.99")?
let tax = (price * Decimal::of(825, 4)).round(2, Rounding::HalfUp)
print(tax)                       // 1.65
print(price + tax)               // 21.64
print((price * 5).to_fixed(2))   // 99.95
print(0.1 + 0.2)                 // 0.30000000000000004
```

## Index

### Types

| Name | Description |
| --- | --- |
| [`Decimal`](#decimal) | Is an exact number in base 10. |
| [`DecimalError`](#decimalerror) | Says why text isn't a number. |
| [`Rounding`](#rounding) | Says which way to round. |

## Types

### `Decimal`

```duckstruct nocheck
pub opaque struct Decimal
```

Is an exact number in base 10, of any size, with any number of places after the point. It has these operators:

| | Right side | |
| --- | --- | --- |
| `+`, `-`, `*` | A `Decimal` or an integer of any type | Returns a `Decimal`, exactly |
| `/` | The same | Returns a `Decimal`, rounded to 34 digits when it needs more |
| `%` | The same | Returns what's left, with the sign of the left side, exactly |
| `-x` | | Returns a `Decimal` |
| `<`, `<=`, `>`, `>=` | A `Decimal` or an integer of any type | Compares the numbers |
| `==`, `!=` | A `Decimal` | Compares the numbers |

`/` rounds as [`Rounding::HalfEven`](#rounding) does. It never cuts off places that the left side has, so `x / 1` is `x` however long it is. [`divide`](#decimaldivide) has as many places as
you ask for. Dividing by zero **stops the program**.

The integer goes on the right: `x * 2`, as `2 * x` is an error. A `Decimal` is never equal to an integer, so `x == 5` is always false (with a warning):
`x == Decimal::of(5)` is what asks. A float is an error, as `1.2` isn't quite 1.2: write `x * Decimal::of(12, 1)`, or convert one with
[`from_f64`](#decimalfrom_f64).

`1.5` and `1.50` are the same number, and are equal. It's written without zeros at the end, by `print` and in a string, and never with an exponent.
[`to_fixed`](#decimalto_fixed) writes an amount of money. See [`ToString`](../prelude/#tostring).

It can be a map's key. JSON has no form for it: write `x.to_string()`, and read it with [`Decimal::parse`](#decimalparse).

In the signatures below, `integer` is any of `i64`, `u64`, `i32`, `u32`, `i16`, `u16`, `i8` and `u8`.

```duckstruct
use decimal::{ Decimal }

struct Item { name: string, price: Decimal, count: i32 }
let items = [
  Item { name: "Tea", price: Decimal::of(450, 2), count: 3 },
  Item { name: "Cake", price: Decimal::of(625, 2), count: 2 },
]
let total = for item in items |Decimal::of(0)| |sum| { sum + item.price * item.count }
print(total)                  // 26
print(total.to_fixed(2))      // 26.00
```

#### `Decimal.abs`

```duckstruct nocheck
f abs(self): Decimal
```

Returns the number without its minus.

```duckstruct
use decimal::{ Decimal }

print(Decimal::of(-5, 1).abs())     // 0.5
```

#### `Decimal.divide`

```duckstruct nocheck
f divide(self, by: Decimal | integer, places: i32, rounding: Rounding = Rounding::HalfEven): Decimal
```

Returns the number divided by `by`, rounded to `places` places after the point.

It's rounded once, where `(a / b).round(2)` rounds twice. Places below 0 are as in [`round`](#decimalround).

**Stops the program** when `by` is 0.

```duckstruct
use decimal::{ Decimal, Rounding }

print(Decimal::of(10).divide(3, 2))                    // 3.33
print(Decimal::of(10).divide(3, 2, Rounding::Up))      // 3.34
```

#### `Decimal::from_f64`

```duckstruct nocheck
f from_f64(x: f64): Option<Decimal>
```

Returns the number that a float is written as.

That's the shortest one that reads back as the same float, so 0.1 for `0.1`, which holds 0.1000000000000000055511151231257827. `Option::None` for an infinity or `nan`.

```duckstruct
use decimal::{ Decimal }

print(Decimal::from_f64(0.1))           // Option::Some { value: 0.1 }
print(Decimal::from_f64(1.0 / 0.0))     // Option::None
```

#### `Decimal::of`

```duckstruct nocheck
f of(units: BigInt | integer, places: i32 = 0): Decimal
```

Returns `units` with its last `places` digits after the point.

So it's for whole numbers, for amounts held as cents, and for numbers written in a program. Below 0, `places` is how many zeros to add.

```duckstruct
use decimal::{ Decimal }

print(Decimal::of(1999, 2))     // 19.99
print(Decimal::of(5))           // 5
print(Decimal::of(5, -3))       // 5000
```

#### `Decimal::parse`

```duckstruct nocheck
f parse(text: string): Result<Decimal, DecimalError>
```

Reads a number from text.

It reads what a string's [`to_number`](../strings/#to_number) does: digits with a `.` or none, a sign or none before them, and an exponent or none, such as `1.5e-3`. An exponent is from -9999 to 9999, so
that a few characters can't ask for a number of a billion digits. There are no spaces, no `_` and no `,`.

**Errors:** a [`DecimalError`](#decimalerror) when it isn't that.

```duckstruct
use decimal::{ Decimal }

print(Decimal::parse("0.1")? + Decimal::parse("0.2")?)     // 0.3
print(Decimal::parse("-1.50")?)                            // -1.5
print(Decimal::parse("25e-4")?)                            // 0.0025
```

#### `Decimal.places`

```duckstruct nocheck
f places(self): i32
```

Returns how many digits are after the point, without zeros at the end.

```duckstruct
use decimal::{ Decimal }

print(Decimal::of(1999, 2).places())     // 2
print(Decimal::of(1500, 2).places())     // 0
```

#### `Decimal.pow`

```duckstruct nocheck
f pow(self, exponent: i32): Decimal
```

Returns the number to the power `exponent`, exactly.

It has `exponent` times as many places, which for a large one is slow: round between steps instead.

**Stops the program** when `exponent` is below 0.

```duckstruct
use decimal::{ Decimal }

print(Decimal::of(105, 2).pow(3))     // 1.157625
```

#### `Decimal.round`

```duckstruct nocheck
f round(self, places: i32 = 0, rounding: Rounding = Rounding::HalfEven): Decimal
```

Returns the nearest number with at most `places` digits after the point.

`rounding` says which way, if it isn't to the nearest or there are two. Below 0, `places` rounds to tens (`-1`), hundreds (`-2`) and so on.

```duckstruct
use decimal::{ Decimal, Rounding }

let x = Decimal::of(2345, 3)
print(x.round(2))                        // 2.34
print(x.round(2, Rounding::HalfUp))      // 2.35
print(x.round())                         // 2
print(Decimal::of(1250).round(-2))       // 1200
```

#### `Decimal.sign`

```duckstruct nocheck
f sign(self): i32
```

Returns -1, 0 or 1, for a number below, at or above 0.

```duckstruct
use decimal::{ Decimal }

print(Decimal::of(-5, 1).sign())     // -1
```

#### `Decimal.to_big`

```duckstruct nocheck
f to_big(self): Option<BigInt>
```

Returns the number as a [`BigInt`](../big/#bigint), or `Option::None` when it isn't whole.

Round it first to have a whole one.

```duckstruct
use decimal::{ Decimal }

print(Decimal::of(5).to_big())                // Option::Some { value: 5 }
print(Decimal::of(5, 1).to_big())             // Option::None
print(Decimal::of(5, 1).round().to_big())     // Option::Some { value: 0 }
```

#### `Decimal.to_f64`

```duckstruct nocheck
f to_f64(self): f64
```

Returns the nearest `f64`.

It's an infinity when the number is too large for one.

```duckstruct
use decimal::{ Decimal }

print(Decimal::of(125, 2).to_f64())     // 1.25
```

#### `Decimal.to_fixed`

```duckstruct nocheck
f to_fixed(self, places: i32, rounding: Rounding = Rounding::HalfEven): string
```

Returns the number written with exactly `places` digits after the point.

It's rounded as [`round`](#decimalround) does. One that rounds to 0 has no minus.

**Stops the program** when `places` is below 0.

```duckstruct
use decimal::{ Decimal, Rounding }

print(Decimal::of(5).to_fixed(2))                           // 5.00
print(Decimal::of(1005, 3).to_fixed(2))                     // 1.00
print(Decimal::of(1005, 3).to_fixed(2, Rounding::HalfUp))   // 1.01
```

#### `Decimal.to_i64`

```duckstruct nocheck
f to_i64(self): Option<i64>
```

Returns the number as an `i64`, or `Option::None` when it isn't whole or doesn't fit in one.

So an amount in cents, for a database:

```duckstruct
use decimal::{ Decimal }

let price = Decimal::of(1999, 2)
print((price * 100).to_i64())     // Option::Some { value: 1999 }
print(price.to_i64())             // Option::None
```

### `DecimalError`

```duckstruct nocheck
pub struct DecimalError { reason: string, at: i32 }
```

Says why text isn't a number. `reason` is what's wrong, and `at` is at which character, counted from 0. It implements
[`Error`](../prelude/#error).

```duckstruct
use decimal::{ Decimal }

match Decimal::parse("1,000") {
  Result::Ok { value } => print(value),
  Result::Err { error } => print(error.message()),     // `,` isn't a digit at character 1
}
```

### `Rounding`

```duckstruct nocheck
pub enum Rounding { HalfEven, HalfUp, HalfDown, Up, Down, Ceiling, Floor }
```

Says which way to round. The names are those of Java's `RoundingMode` and Python's `decimal`: `Up` and `Down` are away from 0 and towards it.

| | Goes to | 2.5 | 2.1 | -2.5 | -2.1 |
| --- | --- | --- | --- | --- | --- |
| `HalfEven` | The nearest, or from halfway the one whose last digit is even | 2 | 2 | -2 | -2 |
| `HalfUp` | The nearest, or from halfway the one further from 0 | 3 | 2 | -3 | -2 |
| `HalfDown` | The nearest, or from halfway the one closer to 0 | 2 | 2 | -2 | -2 |
| `Up` | The one further from 0 | 3 | 3 | -3 | -3 |
| `Down` | The one closer to 0 | 2 | 2 | -2 | -2 |
| `Ceiling` | The one above | 3 | 3 | -2 | -2 |
| `Floor` | The one below | 2 | 2 | -3 | -3 |

`HalfEven` is what's used when none is given. It's also called banker's rounding: over many amounts, what's added and what's taken off even out. Bills and taxes are often rounded by `HalfUp`, so check what
applies to yours.

```duckstruct
use decimal::{ Decimal, Rounding }

let x = Decimal::of(-25, 1)
print([x.round(0, Rounding::HalfEven), x.round(0, Rounding::HalfUp), x.round(0, Rounding::Ceiling)])     // [-2, -3, -2]
```

## Notes

### Money

- Take amounts from text or whole cents, not from floats.
- `+`, `-` and `*` are exact, so round where an amount becomes one that's paid.
- Splitting an amount leaves some over. Round each share down, and give what's left to one of them:

```duckstruct
use decimal::{ Decimal, Rounding }

let bill = Decimal::of(100)
let share = bill.divide(3, 2, Rounding::Down)
print(share)                   // 33.33
print(bill - share * 2)        // 33.34
```

### Speed

It's slower than a float, which a processor adds by itself. Natively, `+`, `-` and `*` of amounts such as 19.99 take about 40 ns, and `/` takes 160 to 290 ns. In JavaScript they take about five times as long.

A number's digits are a [`BigInt`](../big/), so it has [as many as one can](../big/#how-large-a-number-can-be).

## See also

- [`bigfloat`](../bigfloat/): floats with as many digits as you ask for.
- [`rational`](../rational/): exact fractions.
- [`big`](../big/): whole numbers of any size.
- [`number.to_fixed`](../strings/#numberto_fixed): writes a float with a number of places.
- [Number types](../../core-types/): floats and integers of a fixed size.
