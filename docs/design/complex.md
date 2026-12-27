# Complex numbers

Status: built, on both backends.

## Goal

[Issue 64](https://github.com/jharrilim/duckstruct/issues/64) asks for them. With [operators](operators.md) and [`ToString`](to-string.md), they can be a type written in Duckstruct
that reads as a built-in one does:

```duckstruct nocheck
use complex::{ Complex, i }

let z = Complex { re: 3, im: -4 }
print(z * 2 + i)      // 6-7i
print(z.sqrt())       // 2-1i
```

## Decisions

1. **A module, not a kind of number.** `crates/std/ds/complex.ds` has no leaves of its own. A program that doesn't use it pays nothing.
2. **A struct with public fields,** `re` and `im`, both `f64`. `im` is 0 when it's left out. There's no `Complex<f32>`: half the size matters for large arrays, which want a layout of
   their own.
3. **A number on the right of an operator,** of any type, and not on the left: [the left side decides](operators.md#decisions). So it's `z * 2`, and `i * 2 + 3`.
4. **No `Compare`,** as they have no order, and **`z == 3` is false,** with the warning that two types which are never equal get.
5. **`exp`, `ln`, `sqrt`, `pow`** and the rest have the names that `math` has for numbers, and `abs`, `arg`, `conj` the names that most languages have.
6. **Where a function jumps,** the sign of the imaginary part decides, `-0.0` included, as in C99. The infinities and `nan`s are C99's too, except where C99 leaves a choice.
7. **Nothing stops the program.** Dividing by zero gives what it does for `f64`s.
8. **`*` is the plain formula.** C's compilers check the result for `nan` and work it out again if an infinity went in, which slows each product down for a case that few have. C++ and C
   programs turn that off with `-fcx-limited-range`.
9. **`/` is Smith's way,** which divides by the larger part first. `c * c + d * d` is too large from 1e154 on.

## Speed

Counting the steps of the Mandelbrot set for 160,000 points takes the same time natively as the same loop with two `f64`s, 66 ms or so each: the struct is in registers. In JavaScript it takes about 2.5 times as long
(1,250 ms, against 500 ms), as each `Complex` is an object that's marked with its type.

## How it's checked

- 1,500 random numbers, from 1e-307 to 1e308 and close to where each function is 0 or jumps, against mpmath: all but `pow` with an exponent that isn't a small whole number are within 4 units in the last place of
  the result's size, on both backends.
- Each function for the 49 pairs of 0, -0, 1, -1, the infinities and `nan`, against Python's `cmath`, which has C99's table.
- `tests/programs/complex.ds`, on both backends.

## Later

- **An FFT,** which wants an array of the parts and not of structs.
- **Making a struct in JavaScript** sets its type after making the object, which is most of what the loop above spends beyond the arithmetic. That's so for every struct.
