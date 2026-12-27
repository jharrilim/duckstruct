# Floats of any precision: the `bigfloat` module

Status: built, on both backends. Users' docs: the reference page (`site/.../reference/bigfloat.md`).

Part of [jharrilim/duckstruct#64](https://github.com/jharrilim/duckstruct/issues/64). It's written in Duckstruct over [`big`](big.md), which has one leaf for it.

## Goal

```duckstruct nocheck
use bigfloat::{ BigFloat }

let two = BigFloat::of(2, 100)     // 100 bits
print(two.sqrt())                  // 1.414213562373095048801688724209
print(two.ln())                    // 0.693147180559945309417232121458
```

## Decisions

1. **The precision is the number's,** in bits, as in Go and MPFR, and not a setting of the whole program, as in Python's `mpmath`. An operator gives the larger of its sides'. It's 256 when it's left out: whoever wants no more than
   an `f64` has one.
2. **Exactly `precision` bits, the first of them 1.** So there's one way to hold each number of a precision, and `==` and map keys work among those ([operators](operators.md)). Two of different precisions are never `==`, even if they're
   the same number. The alternative was to leave the precision out of the number, and then an operator wouldn't know where to round.
3. **An integer of any type on the right of an operator, and no floats.** `x * 0.1` has 16 good digits whatever `x` has, and that's hard to see in a program.
4. **`from_f64` is exact,** unlike `Decimal`'s and `Rational`'s, which take a float as it's written. A binary float holds what a float does, and it's a way to see it. `parse("0.1")` is 0.1 to the last bit.
5. **No infinities, `nan` or `-0`.** What would give one stops the program, as dividing by zero does for the other exact numbers.
6. **Rounding is to the nearest, half to even.** Other ways are for `round` and `to_decimal`, which leave the type.
7. **The functions are `math`'s most used ones:** `sqrt`, `exp`, `ln`, `pow`, `sin`, `cos`, `tan` and their inverses, and `pi`. Go has only `Sqrt`.
8. **Printed with the fewest digits that read back as the same number,** and laid out as an `f64` is.
9. **An angle of 2^100,000 or more stops the program:** its sine takes as many bits of pi, and text of a dozen characters could ask for a billion.

## How it works

The functions work on `BigInt`s that are times a power of 2, with 40 bits more than are asked for, and more where some will cancel out. They round once.

- **`exp`**: less whole times ln 2, halved a few times, the series, and squared as often. **`sin` and `cos`** are the same, less quarter turns, and with the angle doubled. Close to a quarter turn it's done again with as many bits more as were
  lost.
- **`ln`**: a guess `g` from an `f64`, right to 50 bits. Then `ln x` is `g + ln(x / e^g)`, whose series has a hundred bits for each term. **`atan`** is the same with the tangent.
- **pi and ln 2** are held to 1,200 bits. Past that they're worked out by formulas like Machin's.
- **`parse` and `to_string`** use exact powers of 10 up to 10^20,000, and past that ones with 64 bits to spare.

## Speed

Natively, for 256 bits, on an x86-64 machine, against Go's `big.Float`:

| | `bigfloat` | Go |
|---|---|---|
| `+` | 75 ns | 78 ns |
| `*` | 60 ns | 97 ns |
| `/` | 212 ns | 294 ns |
| `sqrt` | 0.8 µs | 0.9 µs |
| `to_string` | 2.5 µs | 6.2 µs |
| `exp`, `ln` | 3.3 µs, 4.3 µs | |
| `sin`, `atan` | 4.7 µs, 5.2 µs | |

Rounding is `big`'s `near`, one leaf for what would be a shift, a comparison and an addition.

## Tests

- While it was built, thousands of results of every operator and function against MPFR's, on both backends, from 1 bit to 1,300. All were the nearest number, but for a few that are halfway between two to more than 40 bits
  (`ln(1 - 2^-112)`). 917 were chosen to be hard: angles next to multiples of a quarter turn, numbers next to 1, and exponents of hundreds of millions.
- `tests/programs/bigfloat_numbers.ds`, on both backends, and `big_test.c` for `near`.

## Later

- **A faster pi** (Chudnovsky's series), for hundreds of thousands of digits.
- **`%`,** and the hyperbolic functions.
