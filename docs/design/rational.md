# Exact fractions: the `rational` module

Status: built, on both backends. Users' docs: the reference page (`site/.../reference/rational.md`).

The last of the numbers that [jharrilim/duckstruct#64](https://github.com/jharrilim/duckstruct/issues/64) asks for, but for `BigFloat`. It's written in Duckstruct over [`big`](big.md), with no leaves of its own.

## Goal

```duckstruct nocheck
use rational::{ Rational }

let third = Rational::of(1, 3)
print(third + Rational::of(1, 6))     // 1/2
print(third * 3 == Rational::of(1))   // true
```

## Decisions

1. **Two `BigInt`s, always in lowest terms, the bottom one above 0.** There's then one way to hold each number, which `==` and map keys need ([operators](operators.md)).
2. **An integer of any type on the right of an operator, and no floats,** as for `BigInt` and `Decimal`.
3. **`parse` reads `1/3`, and what `Decimal::parse` does.** The sign goes first: `1/-3` is an error.
4. **`from_f64` reads the float as it's written,** as `Decimal::from_f64` does, so 0.1 is 1/10. Go and Python give the float's exact value, 3602879701896397/36028797018963968. The two `from_f64`s would disagree then.
5. **`round` gives a `BigInt`, and `to_decimal` a `Decimal`,** by `decimal`'s `Rounding`. There's no `floor` or `ceil`: they're `Rounding::Floor` and `Rounding::Ceiling`.
6. **`limit_denominator`** has Python's name. At a tie, Python's gives -1 for -1/2 and 0 for 1/2. Here a number and its negative give the same but for the sign.
7. **JSON has no form for one,** as for the other two.

## How it works

- **`+`** divides by what the two bottoms share first, and then only that can be shared by the sum (Knuth's way). **`*`** takes out what each top shares with the other's bottom before it multiplies. So no number is larger
  than it has to be, and no greatest common divisor is worked out of a product.
- **`to_f64`** divides to 65 bits or more and marks whether there's anything left, so that it's rounded once. A number too small to have all its bits is rounded to a multiple of the smallest float instead.
- `big`'s `gcd` was made five times faster for this.

## Speed

Natively, for 5/12 and 7/18, on an x86-64 machine, against Go's `big.Rat`:

| | `rational` | Go |
|---|---|---|
| `+` | 162 ns | 251 ns |
| `*` | 121 ns | 164 ns |
| `/` | 152 ns | 221 ns |
| Compare | 31 ns | 73 ns |
| `to_f64` | 107 ns | 67 ns |
| `to_string` | 112 ns | 125 ns |
| 1/1 + 1/2 + … + 1/2000 | 1.4 ms | 25 ms |

## Tests

- While it was built, 9,000 pairs of fractions, of up to 1,200 bits, against Python's `fractions`, on both backends: halfway between two floats, and too small or too large for one, among them.
- `gcd`: 88,000 pairs against Python's, 8,000 of them under the address and undefined behaviour sanitizers.
- `tests/programs/rational_numbers.ds`, on both backends.

## Later

- **The exact value of a float,** if someone needs it.
