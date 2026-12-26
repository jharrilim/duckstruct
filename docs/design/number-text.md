# Floats as text, and back

Status: built, in `crates/codegen/src/llvm/number.c`.

A float is written as JavaScript writes it, on both backends: the fewest digits that read back as the same number, and of those the
nearest to it (`0.1`, and `0.30000000000000004` for `0.1 + 0.2`). Whole numbers are in full below `1e21`, and there's an exponent from
there and below `1e-6`.

The native backend found those digits by trying: `printf` with 15 digits, `strtod` to see if that reads back as the same number, and if
not, rounded the other way, and then with 16 and 17. That's up to six calls of functions that are slow already, and 1 µs or more for most
numbers. The [vector database](vector-db.md) writes a score with each thing it finds, and it was a part of what its requests take longer
than Rust's.

## How

**Schubfach** (Raffaello Giulietti, "The Schubfach way to render doubles", 2020; Java's `Double.toString` uses it). The number, and the
ends of what reads back as it, are multiplied by one power of 10, picked so that at most a few whole numbers are between the ends. One with
a digit fewer is taken if it's there, and else the nearest. That's three multiplications of 64 by 128 bits, and no loop but the one that
writes the digits.

- **Why this one:** it's always right by itself. Grisu is as quick, but gives up on one number in 200, and would need the old way kept for
  those. Ryu needs tables of 10 kB. Dragonbox is somewhat quicker, and a good deal more code.
- **Its table is 740 bytes,** not the 10 kB of all 617 powers of 10. Every 27th is kept, and the powers of 5 up to 5^26 to multiply it by.
  That can be one off in the last bit, so two bits for each power say which way. `OFF` was worked out by a script from the exact powers,
  which checked that all 617 then come out right.
- **It's C, linked into programs that write a float,** as sorting is. It was made in LLVM by hand before, 400 lines of it. A program that
  prints a float is 2 kB larger, and one that doesn't has none of it.
- **An `f32` is written as the `f64` it is** (`0.1f32` is `0.10000000149011612`), as JavaScript has only those. So there's no shorter way
  for one.

## How long it takes

`"" + x` for 1,000 numbers, a million times in all, with the string made and let go of (2.30 GHz Xeon):

| | Before | Now |
|---|--:|--:|
| `f64` with 15 to 17 digits | 1,143 ns | 56 ns |
| The same as `f32`s | 1,175 ns | 55 ns |
| Whole numbers | 26 ns | 18 ns |

A search in the vector database's server, which writes 10 scores, takes 57 µs of the processor's time where it took 71, and 38 in Rust
(300 vectors, one connection).

By itself, without the string, it takes about 70% as long as Rust's `Display`.

## How it's checked

- `number_test.c`, in the suites: against the old way, for every power of 2 and what's beside it, numbers of few digits, and random ones of
  several kinds.
- Once, by hand: 60 million numbers against what Node writes, with none that differ, and 66 million against Rust. Rust differs for 1 in
  2,400 of those, where two of the fewest digits are exactly as near (2^-25 is `2.98023223876953125e-8`): JavaScript takes the even
  one, and so does this, and Rust the larger.

## Reading one

JSON's numbers were read from their digits, or by `strtod` when they had more than 15 or 16, or a large power of 10. That's half of
those a Python program sends, as it has no `f32` and writes up to 17 digits. Each was copied to a string of its own for it, too. With 128 of
them in a request, that was 10 of the 26 µs it took longer than Rust's.

**`ds_number_scaled(n, e)`** gives the float nearest to `n * 10^e`, from the table that's there for writing. It's the first step of
Eisel and Lemire's way (Daniel Lemire, "Number Parsing at a Gigabyte per Second", 2021), with a simpler test of whether it's enough:

- `n` times the power is kept to 128 bits. As the power is rounded, that may be too large, but by less than one in the last.
- A float has 53 of those bits. It's rounded by whether the others are more or less than half, which one less doesn't change, unless they're
  exactly half. Then it can't tell, and says so.
- Neither does it for floats that are nearly 0 or too large, or more than 18 digits. Those still go to `strtod`, so every number is the
  nearest float. (Rust's `serde_json` is quick by not promising that, unless it's asked to: `float_roundtrip`.)

For each of 128 numbers in an array, with everything else that reading it takes:

| | Before | Now |
|---|--:|--:|
| Of 17 digits | 72 ns | 39 ns |
| Of 7 digits, which were never `strtod`'s | 27 ns | 27 ns |

`number_test.c` compares it with the C library for 1.6 million numbers, with those halfway between two floats among them.
