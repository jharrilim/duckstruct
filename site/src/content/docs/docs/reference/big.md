---
title: big
description: Whole numbers of any size, with the arithmetic operators, powers modulo a number, and their text and bytes.
tableOfContents:
  maxHeadingLevel: 4
---

Whole numbers of any size, with the arithmetic operators, powers modulo a number, and their text and bytes.

```duckstruct nocheck
use big::{ BigInt }
```

**Backends:** both. `big` is a builtin module: `use big::...` means this one, not a `big.ds` of
your own.

```duckstruct
use big::{ BigInt }

let x = BigInt::parse("123456789012345678901234567890")?
print(x + 1)                          // 123456789012345678901234567891
print(x * x % 1000007)                // 440226
print(x > 5)                          // true
print(BigInt::of(2).pow(100))         // 1267650600228229401496703205376
```

## Index

### Types

| Name | Description |
| --- | --- |
| [`BigInt`](#bigint) | Is a whole number of any size. |
| [`BigIntError`](#biginterror) | Says why text isn't a number. |

## Types

### `BigInt`

```duckstruct nocheck
pub opaque struct BigInt
```

Is a whole number of any size. It has these operators:

| | Right side | |
| --- | --- | --- |
| `+`, `-`, `*` | A `BigInt` or an integer of any type | Returns a `BigInt` |
| `/` | The same | Returns a `BigInt`, rounded towards 0 |
| `%` | The same | Returns what's left, with the sign of the left side |
| `-x` | | Returns a `BigInt` |
| `<`, `<=`, `>`, `>=` | A `BigInt` or an integer of any type | Compares the numbers |
| `==`, `!=` | A `BigInt` | Compares the numbers |

So nothing overflows. Dividing by zero **stops the program**, as it does for any integer.

The integer goes on the right: `x * 2`, as `2 * x` is an error. A `BigInt` is never equal to an integer, so `x == 5` is always false
(with a warning): `x == BigInt::of(5)` is what asks. A float is converted first: `x + n as i64`.

It's written in base 10, by `print` and in a string. See [`ToString`](../prelude/#tostring). It can be a map's key. JSON has no form for it: write
`x.to_string()`, and read it with [`BigInt::parse`](#bigintparse).

In the signatures below, `integer` is any of `i64`, `u64`, `i32`, `u32`, `i16`, `u16`, `i8` and `u8`.

```duckstruct
use big::{ BigInt }

let factorial = for n in 1..=25 |BigInt::of(1)| |product| { product * n }
print(factorial)                           // 15511210043330985984000000
print("25! has ${factorial.to_string().length()} digits")     // 25! has 26 digits
```

#### `BigInt.abs`

```duckstruct nocheck
f abs(self): BigInt
```

Returns the number without its minus.

```duckstruct
use big::{ BigInt }

print(BigInt::of(-5).abs())     // 5
```

#### `BigInt.bit_length`

```duckstruct nocheck
f bit_length(self): i32
```

Returns how many bits the number takes, without its minus.

`0` for zero.

```duckstruct
use big::{ BigInt }

print(BigInt::of(255).bit_length())     // 8
print(BigInt::of(256).bit_length())     // 9
```

#### `BigInt::from_be_bytes`

```duckstruct nocheck
f from_be_bytes(data: bytes): BigInt
```

Returns the number that bytes hold, the most significant first.

It's 0 or above: the first bit isn't a sign. No bytes are 0.

```duckstruct
use big::{ BigInt }

print(BigInt::from_be_bytes(b"\x01\x00"))     // 256
```

#### `BigInt::from_le_bytes`

```duckstruct nocheck
f from_le_bytes(data: bytes): BigInt
```

Returns the number that bytes hold, the least significant first.

Otherwise as [`from_be_bytes`](#bigintfrom_be_bytes).

```duckstruct
use big::{ BigInt }

print(BigInt::from_le_bytes(b"\x01\x00"))     // 1
```

#### `BigInt.gcd`

```duckstruct nocheck
f gcd(self, other: BigInt | integer): BigInt
```

Returns the largest number that divides both.

It's 0 or above, and the other number's size when one is 0.

```duckstruct
use big::{ BigInt }

print(BigInt::of(12).gcd(-18))     // 6
```

#### `BigInt.inverse_mod`

```duckstruct nocheck
f inverse_mod(self, by: BigInt | integer): Option<BigInt>
```

Returns the number that times this one is 1 modulo `by`.

It's from 0 up to `by`. `Option::None` when there's none: when the two have a common divisor.

**Stops the program** when `by` isn't above 0.

```duckstruct
use big::{ BigInt }

print(BigInt::of(3).inverse_mod(11))     // Option::Some { value: 4 }
print(BigInt::of(3).inverse_mod(12))     // Option::None
```

#### `BigInt.modulo`

```duckstruct nocheck
f modulo(self, by: BigInt | integer): BigInt
```

Returns what's left after dividing by `by`, from 0 up to it.

`%` returns a number with this one's sign instead.

**Stops the program** when `by` isn't above 0.

```duckstruct
use big::{ BigInt }

print(BigInt::of(-7) % 5)             // -2
print(BigInt::of(-7).modulo(5))       // 3
```

#### `BigInt::of`

```duckstruct nocheck
f of(n: integer): BigInt
```

Returns the number `n`, of any integer type.

A literal is an `i64`. One that's larger is written as text: [`BigInt::parse`](#bigintparse).

```duckstruct
use big::{ BigInt }

print(BigInt::of(9223372036854775807) + 1)     // 9223372036854775808
```

#### `BigInt::parse`

```duckstruct nocheck
f parse(text: string, base: i32 = 10): Result<BigInt, BigIntError>
```

Reads a number written in `base`, from 2 to 36.

The text is digits, with a `-` before them or not. Digits above 9 are the letters, large or small. There's no `+`, no spaces, no `_` and no `0x`.

**Errors:** a [`BigIntError`](#biginterror) when it isn't that.

**Stops the program** when `base` isn't from 2 to 36.

```duckstruct
use big::{ BigInt }

print(BigInt::parse("100000000000000000000")?)     // 100000000000000000000
print(BigInt::parse("-ff", 16)?)                    // -255
```

#### `BigInt.pow`

```duckstruct nocheck
f pow(self, exponent: i32): BigInt
```

Returns the number to the power `exponent`.

**Stops the program** when `exponent` is below 0.

```duckstruct
use big::{ BigInt }

print(BigInt::of(2).pow(100))     // 1267650600228229401496703205376
```

#### `BigInt.pow_mod`

```duckstruct nocheck
f pow_mod(self, exponent: BigInt | integer, by: BigInt | integer): BigInt
```

Returns the number to the power `exponent`, modulo `by`.

It's from 0 up to `by`, and much quicker than the power itself, which may have more digits than there's room for. An odd `by` is quicker than an even one.

How long it takes depends on the numbers: see [Secrets](#secrets).

**Stops the program** when `exponent` is below 0 or `by` isn't above 0.

```duckstruct
use big::{ BigInt }

let p = BigInt::of(2).pow(127) - 1
print(BigInt::of(3).pow_mod(p - 1, p))     // 1
```

#### `BigInt.shift_left`

```duckstruct nocheck
f shift_left(self, by: i32): BigInt
```

Returns the number times 2 to the power `by`.

**Stops the program** when `by` is below 0.

```duckstruct
use big::{ BigInt }

print(BigInt::of(3).shift_left(70))     // 3541774862152233910272
```

#### `BigInt.shift_right`

```duckstruct nocheck
f shift_right(self, by: i32): BigInt
```

Returns the number divided by 2 to the power `by`, rounded down.

`/` rounds towards 0, which differs for numbers below 0.

**Stops the program** when `by` is below 0.

```duckstruct
use big::{ BigInt }

print(BigInt::of(-5).shift_right(1))     // -3
print(BigInt::of(-5) / 2)                // -2
```

#### `BigInt.sign`

```duckstruct nocheck
f sign(self): i32
```

Returns -1, 0 or 1, for a number below, at or above 0.

```duckstruct
use big::{ BigInt }

print(BigInt::of(-5).sign())     // -1
```

#### `BigInt.sqrt`

```duckstruct nocheck
f sqrt(self): BigInt
```

Returns the square root, rounded down.

**Stops the program** when the number is below 0.

```duckstruct
use big::{ BigInt }

print(BigInt::of(10).pow(40).sqrt())     // 100000000000000000000
```

#### `BigInt.to_base`

```duckstruct nocheck
f to_base(self, base: i32): string
```

Returns the number written in `base`, from 2 to 36.

With small letters, and nothing before the digits but a `-`. [`BigInt::parse`](#bigintparse) reads it back.

**Stops the program** when `base` isn't from 2 to 36.

```duckstruct
use big::{ BigInt }

print(BigInt::of(-255).to_base(16))     // -ff
```

#### `BigInt.to_be_bytes`

```duckstruct nocheck
f to_be_bytes(self, length: i32 = -1): bytes
```

Returns the number as bytes, the most significant first.

They're filled up with zeros to `length`. Left out, there are as many as the number needs, which for 0 is none.

**Stops the program** when the number is below 0 or needs more than `length`.

```duckstruct
use big::{ BigInt }

print(BigInt::of(258).to_be_bytes().to_hex())      // 0102
print(BigInt::of(258).to_be_bytes(4).to_hex())     // 00000102
```

#### `BigInt.to_f64`

```duckstruct nocheck
f to_f64(self): f64
```

Returns the nearest `f64`.

The even one of two as near, and an infinity when the number is too large for one.

```duckstruct
use big::{ BigInt }

print(BigInt::of(10).pow(30).to_f64())     // 1e+30
```

#### `BigInt.to_i64`

```duckstruct nocheck
f to_i64(self): Option<i64>
```

Returns the number as an `i64`, or `Option::None` when it doesn't fit in one.

```duckstruct
use big::{ BigInt }

print(BigInt::of(5).to_i64())               // Option::Some { value: 5 }
print(BigInt::of(2).pow(63).to_i64())       // Option::None
```

#### `BigInt.to_le_bytes`

```duckstruct nocheck
f to_le_bytes(self, length: i32 = -1): bytes
```

Returns the number as bytes, the least significant first.

Otherwise as [`to_be_bytes`](#bigintto_be_bytes).

```duckstruct
use big::{ BigInt }

print(BigInt::of(258).to_le_bytes(4).to_hex())     // 02010000
```

### `BigIntError`

```duckstruct nocheck
pub struct BigIntError { reason: string, at: i32 }
```

Says why text isn't a number. `reason` is what's wrong, and `at` is at which character, counted from 0. It implements
[`Error`](../prelude/#error).

```duckstruct
use big::{ BigInt }

match BigInt::parse("12x4") {
  Result::Ok { value } => print(value),
  Result::Err { error } => print(error.message()),     // `x` isn't a digit in base 10 at character 2
}
```

## Notes

### Secrets

How long an operation takes depends on the numbers, [`pow_mod`](#bigintpow_mod) and [`inverse_mod`](#bigintinverse_mod) included. Someone who can time a program closely, and often, can work out a
secret exponent from that. So these are for protocols whose secrets last for one login (SRP, as games and older servers use), for checking signatures, and for
numbers that aren't secret. They aren't for signing or decrypting with a private key that's kept.

### How large a number can be

It has at most 1,073,741,824 bits, about 323 million digits. One that would have more **stops the program**.

Multiplying two numbers of 64,000 bits takes about 0.2 ms natively. The time to divide, or to write a number out, grows with the square of
its length: 100,000 digits take 60 ms to write natively.

### In JavaScript

It's JavaScript's own `BigInt` there. The results are the same.

## See also

- [`bigfloat`](../bigfloat/): floats with as many digits as you ask for.
- [`rational`](../rational/): exact fractions.
- [Number types](../../core-types/): the integers of a fixed size, which are much quicker.
- [`decimal`](../decimal/): exact numbers with digits after the point.
- [`math`](../math/): functions of floats.
- [`crypto`](../crypto/): hashes, and comparing in a time that says nothing.
