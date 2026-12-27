# Exact decimals: the `decimal` module

Status: built, on both backends. Users' docs: the reference page (`site/.../reference/decimal.md`).

Part of [jharrilim/duckstruct#64](https://github.com/jharrilim/duckstruct/issues/64). It's written in Duckstruct over [`big`](big.md), with no leaves of its own. Exact fractions are in [`rational`](rational.md).

## Goal

```duckstruct nocheck
use decimal::{ Decimal, Rounding }

let price = Decimal::parse("19.99")?
let tax = (price * Decimal::of(825, 4)).round(2, Rounding::HalfUp)
print("${(price + tax).to_fixed(2)}")     // 21.64
```

## Decisions

1. **A `BigInt` of units, and how many places they're after the point.** So `+`, `-`, `*` and `%` are exact. C#'s `decimal` has 28 digits, and Python's rounds everything to a precision that's set
   for the thread, which would be a hidden input to every function.
2. **No zeros at the end are kept:** 1.50 is 15 units of one place. There's then one way to hold each number, which `==` and map keys need ([operators](operators.md)). Java keeps them, and its
   `new BigDecimal("1.50").equals(new BigDecimal("1.5"))` is false. The price is that `print` gives `1.5` for `1.50`: `to_fixed` is what writes money. Places are never below 0, so a whole number is all in its
   units.
3. **`/` gives 34 digits,** as a 128-bit decimal float does, and rounds half to even. It never has fewer places than the left side, so that a long number divided by 1 is itself. Java stops when a quotient has no end, unless
   it's told how to round. `divide` takes the places and the rounding, and rounds once.
4. **An integer of any type on the right of an operator, and no floats.** `price * 1.2` is an error: letting it through would bring back what the type is there to avoid.
5. **`of(units, places)`** is how to write one in a program, with no text to read and no `Result`: `Decimal::of(1999, 2)`. There's no literal for it.
6. **`from_f64` reads the float as it's written,** the shortest text that gives it back. Python's `Decimal(0.1)` is its exact value, of 55 digits, which few want.
7. **Java's and Python's names for the ways to round,** as the people who need `Rounding::HalfDown` know them by those. The default is half to even, as in C#, Python and IEEE 754.
8. **`parse` reads what a string's `to_number` does,** and says at which character it isn't that. **An exponent past 9999 is an error:** 12 characters from a stranger could otherwise ask for a billion digits.
9. **`to_i64` and `to_big` are `None` for a number that isn't whole,** rather than cutting it. `(price * 100).to_i64()` then finds the half cent that shouldn't be there.
10. **JSON has no form for one,** as for a `BigInt`: most readers would make a float of a number.

## Speed

Natively, for 19.99 and 0.0825, on an x86-64 machine, against Go's `shopspring/decimal` with as many digits:

| | `decimal` | Go |
|---|---|---|
| `+` | 32 ns | 51 ns |
| `*` | 32 ns | 44 ns |
| `/`, to 34 digits | 288 ns | 155 ns |
| `/ 4`, which is exact | 163 ns | 105 ns |
| Compare | 19 ns | 32 ns |
| `round(1)` | 158 ns | 69 ns |
| `to_string` | 114 ns | 75 ns |
| `parse` | 107 ns | 41 ns |

`/` first tries for an exact answer with a few more places. Without that, `/ 4` made 34 digits and took 33 zeros off again, in 536 ns.

## Tests

- While it was built, tens of thousands of pairs of numbers of up to 60 digits, with every way to round, against Python's `decimal` and `fractions`, on both backends.
- `tests/programs/decimal_numbers.ds`, on both backends.

## Later

- **Units in an `i64`** while they fit, as Java has it, if it's too slow for someone. Each number has some memory of its own now.
- **`sqrt`, `ln` and `exp`** to a number of places.
- **Splitting an amount** into shares that add up to it.
