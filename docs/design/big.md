# Whole numbers of any size: the `big` module

Status: built, on both backends. Users' docs: the reference page (`site/.../reference/big.md`).

Asked for in [jharrilim/duckstruct#44](https://github.com/jharrilim/duckstruct/issues/44), for a game server's SRP6 login, which needs powers of 256-bit numbers modulo another. It's part of
[jharrilim/duckstruct#64](https://github.com/jharrilim/duckstruct/issues/64), whose [`Decimal`](decimal.md) is built on it, as are its [`Rational`](rational.md) and [`BigFloat`](bigfloat.md).

## Goal

```duckstruct nocheck
use big::{ BigInt }

let n = BigInt::parse("894B645E89E1535BBDAD5B8B290650530801B18EBFBF5E8FAB3C82872A3E9BB7", 16)?
let secret = BigInt::from_le_bytes(random::bytes(19))
let public = (BigInt::of(7).pow_mod(secret, n) + verifier * 3) % n
let sent = public.to_le_bytes(32)
```

## Decisions

1. **Arithmetic is C natively, and JavaScript's `BigInt` in a browser.** Written in Duckstruct, over arrays of 32-bit limbs whose every step is checked for overflow, it would be several times slower. `big.c` is about 800
   lines, and is linked only into programs that use it.
2. **Not Mbed TLS's,** which is bundled: its big numbers are private to it now, and a program that adds two numbers would link it.
3. **The type and what's checked are Duckstruct** (`big.ds`): a zero divisor, a negative exponent, text that isn't a number. So the messages are the same on both.
4. **An opaque struct of one field.** Natively it holds bytes: the limbs, the lowest first, without zeros at the top, and a byte of 1 at the end if it's negative. There's one way to hold each number, so `==` and a map's
   keys work as for any struct. In JavaScript the field holds a `BigInt`, though the checker thinks it's bytes. Nothing but the leaves reads it, and `==`, keys and `Compare` work on it.
5. **An integer of any type on the right of an operator.** A float is an error, as it may not be whole. The left side has to be the `BigInt` ([the left side decides](operators.md#decisions)).
6. **`/` and `%` are the integers',** rounding towards 0. `modulo` is what modular arithmetic wants.
7. **`parse(text, base)`** rather than a `from_hex`: one function for every base, as `to_base` is the other way. **`from_be_bytes` and `from_le_bytes`** say the order in their names, as arrays' `to_be_bytes` does: SRP6 as
   World of Warcraft has it is little-endian, and TLS and JWTs are big-endian.
8. **`pow_mod` isn't constant-time,** and the docs say what that means. Signing with a kept key belongs in `crypto`, over Mbed TLS.
9. **A limit of 2^30 bits,** which is V8's. A power that would be larger is refused before it's worked out.

## How it works

- **Multiplying** is limb by limb, and Karatsuba's way from 32 limbs. **Dividing** is Knuth's algorithm D, with the quotient's limbs guessed by multiplying by a reciprocal (Möller and Granlund).
- **`pow_mod`** takes up to 5 bits of the exponent at a time. Modulo an odd number, its products are Montgomery's. Modulo an even one, each is divided.
- **`inverse_mod`** is Euclid's algorithm, and **`gcd`** is by Lehmer's way: many of its steps are worked out from the first 64 bits of each number, and done at once.
- **Text** is made 19 digits at a time in base 10 (as many as a limb holds, in any base).

## Speed

Against Go's `math/big`, whose inner loops are written in assembly, on an x86-64 machine:

| | `big` | Go |
|---|---|---|
| Add, 64 bits | 21 ns | 25 ns |
| Multiply, 256 bits | 23 ns | 57 ns |
| Multiply, 64,000 bits | 177 µs | 141 µs |
| Divide, 128,000 bits by 64,000 | 843 µs | 304 µs |
| `pow_mod`, 256 bits | 13 µs | 17 µs |
| `pow_mod`, 2,048 bits | 3.2 ms | 2.5 ms |
| Greatest common divisor, 2,048 bits | 9 µs | 10 µs |
| 100,000 digits to text | 63 ms | 4 ms |
| 100,000 digits from text | 6 ms | 12 ms |

## Tests

- `big_test.c`, by random numbers with many limbs of all zeros and all ones: what has to hold (`a / b * b + a % b` is `a`, and so on), under the address and undefined behaviour sanitizers.
- While it was built, more than 500,000 operations of each backend's arithmetic against Python's.
- `tests/programs/big_integers.ds`, on both backends, with RFC 5054's SRP-6a values.

## Later

- **Text by halves,** for numbers of many thousands of digits.
- **`&`, `|`, `^`** and testing a bit, once operators have traits for them.
- **Whether a number is prime.**
- **JSON.** It could write a `BigInt` as a number, which JSON allows of any length, but most readers would lose its digits.
