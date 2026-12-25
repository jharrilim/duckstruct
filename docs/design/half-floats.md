# `f16` and `bf16`

Status: built. Asked for in [#21](https://github.com/jharrilim/duckstruct/issues/21)'s comments,
for quantised model weights: 16-bit floats to store many numbers in, beside the tensors of
[#60](https://github.com/jharrilim/duckstruct/issues/60).

## Decisions

1. **Two more number types,** as `f32` is one: literals (`0.1f16`, `0.1bf16`), `as` to and
   from every number type, arithmetic and comparison, printing, interpolation, arrays, `is`,
   JSON, `to_bits`/`from_bits` (as `u16`s), `to_le_bytes`/`to_be_bytes` and the readers
   `read_f16_le` and `read_bf16_le` (and `_be`).
2. **Arithmetic is IEEE's:** the exact result rounded once to the type, to the nearest, ties
   to even. Every backend works a result out wider and rounds it: an `f64` (JavaScript, the
   checker) or an `f32` (LLVM, which promotes `half` and `bfloat`). For `+ - * /` both give
   the exact result's rounding, since the wider type has more than twice the precision plus
   two bits.
3. **Rounding to them is once, from the wider value:** never through an `f32` first, which
   can differ at a tie (`1 + 2^-11 + 2^-40` is `0x3c01` as an `f16`, but `0x3c00` through an
   `f32`).
4. **They print as the `f64` they are,** as an `f32` does: `0.1f16` prints `0.0999755859375`.
5. **NaN's bits are the quiet one,** as for the other floats: `0x7e00` and `0x7fc0`.

## How

- **`ast::num`:** `NumTy::F16` and `NumTy::BF16`, 16 bits wide and floats; `round_float`
  rounds an `f64` to a float format, for constants the checker works out.
- **JavaScript** keeps them in numbers, rounded after each operation by the values runtime's
  `f16round` and `bf16round` (the same algorithm as `round_float`; Node 22 has no
  `Math.f16round`). Their bits are worked out by hand for `f16` and through an `f32`'s
  `DataView` for `bf16` (`f16bits`, `f16ofBits`, `bf16bits`, `bf16ofBits`).
- **LLVM** uses its `half` and `bfloat` types. An `f16` and a `bf16` convert through an `f32`,
  which holds both exactly. Conversions from `f64` are LLVM's `fptrunc`, which rounds once
  (through `__truncdfhf2` and `__truncdfbf2`). Bits are a bitcast (`Op::BitCast`).
- **Checked:** every one of the 65536 bit patterns of each, printed, to bits and converted to
  the other, against Python's `struct`; and 4000 random pairs' `+ - * /` against exact
  rational arithmetic, on both backends.

## Fixed on the way

LLVM printed some doubles with 17 digits where JavaScript writes 16: those whose exact value
has 17 digits ending in 5, where `%.16g`'s tie to even gives the 16-digit neighbour that
doesn't read back (2^-24, the smallest `f16`, is `5.9604644775390625e-8`; JavaScript writes
`5.960464477539063e-8`). The printer now formats the number again, rounding toward the other
neighbour (`printf` follows `fesetround`), before trying more digits. (Later the digits were found
without trying: see [number-text.md](number-text.md).)

## Later

- Arithmetic in 16 bits where the machine has it (AVX512-FP16, ARM's FP16): LLVM picks it
  when the target has the feature; the results are the same.
- fp8 (E4M3, E5M2) and fp4 are block-quantisation formats, for the tensor library, not types.
