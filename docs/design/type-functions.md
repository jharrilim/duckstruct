# Type functions: `impl Type { f name(...) }`, called as `Type::name(...)`

Status: built (steps 1 to 4). Asked for by [#21](https://github.com/jharrilim/duckstruct/issues/21)'s
`f64::from_bits(b)`; also what `Set::of(xs)` ([sequence-helpers.md](sequence-helpers.md)) was
waiting for.

## Goal

```duckstruct
struct Point { x: number, y: number }

impl Point {
  f origin() = Point { x: 0, y: 0 }
  f on_x(x: number) = Point { x, y: 0 }
}

print(Point::origin())        // Point { x: 0, y: 0 }
print(Point::on_x(3).x)       // 3

let half = f64::from_bits(0x3fe0000000000000u64)   // 0.5, from the prelude's `impl f64`
```

A function that belongs to a type but takes no value of it: a way to make one (`Point::origin`,
`Set::of`), or to read one from something else (`f64::from_bits`). Today such a function is a
free one with the type in its name (`point_origin`), and the standard library has a private
version of this feature for its own modules (`__Regex__compile`, reached as `Regex::compile`).

## Decisions

1. **`impl Type { ... }`, without a trait, holds a type's functions.** Each is called as
   `Type::name(...)`. The type is a struct or enum of the program, a module or the prelude, or a
   built-in type: a number type (`f64`, `u64`, ...), `string`, `bytes` or `boolean`.
2. **Its functions take no `self`.** Methods stay in traits (`impl Trait for Type`), so `x.name()`
   still always means a trait's method. A function there with `self` is an error saying so.
   Methods without a trait can come later, in the same block.
   **Changed after step 2:** they came. See [Methods of a type's own](#methods-of-a-types-own).
3. **They go where the type goes.** A module's `pub struct T` with `impl T { ... }` gives
   `T::name` to a file that does `use m::{T}`, and `m::T::name` to one that uses `m`. A type that
   isn't `pub` keeps its functions to its module.
4. **Several `impl T` blocks may add functions,** as long as no two have one name. `decode`, `encode`, `from_json`, `to_json` and `from_row`
   are taken by the built-in JSON and database conversions, so declaring one is an error.
5. **They're ordinary functions underneath.** Lowering makes `impl T { f g(..) }` a top-level
   function named `T::g`, and a path `T::g` refers to it, so the checker, defaults and named
   arguments, pruning and both backends see a plain function. (JavaScript names change `::` to
   `$$`, as they change a module's `/` to `$`.)
6. **The standard library's own version goes.** Its `__Type__name` functions become
   `impl Type { f name(...) }`, and the linking rule that found them is deleted.

## Methods of a type's own

Writing a method in a trait only to give one type a method is more than most code wants, and
`impl Point { f m(self) }` is how most languages write it. So the same block holds methods:

```duckstruct
impl Point {
  f origin() = Point { x: 0, y: 0 }
  f shift(self, dx: number, dy: number = 0) = Point { x: self.x + dx, y: self.y + dy }
}

print(Point::origin().shift(1, dy=2))
```

- **A function whose first parameter is `self` is a method,** called as `value.m(...)`; any other
  is a type function. A method and a function of one type can't share a name, since `T::m` would
  be either, and the built-in conversions' names stay reserved.
- **Underneath, a hidden trait.** Lowering makes a block's methods a trait named `T::self`
  (`T::self2` for the type's second block with methods, and so on), with the methods'
  signatures and defaults, and an `impl T::self for T`. The checker, dispatch on a value whose
  type isn't known, and both backends then treat them as any trait's. `hir::own_trait_type`
  tells such a trait from others.
- **No import.** A trait's methods are called where the trait is in scope; a type's own trait
  always is, so a module's type brings its methods to every file with a value of it.
- **Its own method first.** When a trait in scope has a method of the same name for the type,
  the type's own is the one called (as in Rust), rather than the two clashing.
- **The types:** those a trait can be implemented for: structs, enums, `number`, `string`,
  `bytes`, `boolean`, `array`. One number type can't have methods of its own, since a trait's
  methods are every number's; the error says to write `impl number`. (Type functions can still be
  one number type's: `f64::from_bits`.)
- **`self` is one of the type,** in any impl, so a method can give back `self` or a new `Point`,
  and a mistake in what it does with `self` is an error before anything calls it. The type's other
  methods can be called on it, from this impl or one further down (`TyCheck::impls_ahead` has the
  names of them all); what such a call gives is worked out when the method is itself called. For a
  type with type parameters `self` isn't said to be anything (`Box` alone doesn't say of what),
  so there it's learned from what the method does with it, as before.
- **Not yet:** a call on `self` inside a method can't take named arguments, as the method it calls
  isn't checked yet. That's true of trait methods already.

## As built (step 1)

- `impl T { .. }` parses with `for Trait` left out; `ImplDef::trait_name` is then `None`.
- Lowering (`Database::lower_type_functions`) makes each function a top-level `FunctionDef`
  named `T::g` (its parameters' defaults named after that), and records what's wrong with one
  (`TypeFunctionProblem`), which the checker reports with the function's defaults' problems.
- After the prelude is lowered, every path whose segments joined with `::` name such a
  function is made a reference to it (`resolve_type_functions`). By then linking has named a
  module's type `m/T`, so `T::g` after `use m::{ T }` and `m::T::g` both become `m/T::g`, and
  a program's own `Set` hides the prelude's `Set::of` as it hides `Set`.
- Linking no longer takes a `::` in a function's name for an enum's variant.
- A call of a function a type doesn't have lists the ones it does.

## Steps

1. **The language:** the parser's inherent `impl`, lowering to `T::g` functions, paths resolving
   to them (program, prelude and modules, hidden prelude items included), the errors of decision
   2 and 4, JavaScript names; `Set::of(xs)` and `Set::empty()` in the prelude. Tests: a program
   on both backends, a module's type functions, parser and error-message tests; docs in
   Functions and traits and the Sets page. (Built.)
2. **The standard library:** its `__Type__name` functions as `impl` blocks, and the linking
   rule that found them deleted (`Renamer::associated`, its pruning counterpart, and the
   checker's naming of `__Type__name` as `Type::name`). (Built.)
3. **Float bits (#21):** `x.to_bits()` on `f64` and `f32`, `f64::from_bits(b)` and
   `f32::from_bits(b)`, over hidden built-ins on each backend. (Built: see below.)
4. **Bytes as numbers (#21):** `x.to_le_bytes()` and `x.to_be_bytes()` on every number type, and
   `b.read_u32_le(at)`-style readers for each type both ways, stopping the program past the end
   as `b[i]` does. `f16` and `bf16` are left for later. (Built: see below.)

## Float bits (step 3)

- **`to_bits` is the prelude's** (`trait Bits`, `impl Bits for number`): an `f32`'s 32 bits as a
  `u32`, any other number's as the `f64` it is, 64 bits as a `u64`. Its body picks with `is`:
  `is f64` first, since a call on an `f64` runs the body as written, where JavaScript can only
  tell that `self` is a number; every other number type has a version of the body (see
  `number_versions`), where each `is` is decided while compiling.
- **`f64::from_bits(b: u64)` and `f32::from_bits(b: u32)`** are the prelude's `impl f64` and
  `impl f32`.
- **Four hidden built-ins:** `__f64_bits`, `__f32_bits`, `__f64_of_bits`, `__f32_of_bits`.
  JavaScript goes through a `DataView` (a `u64` is a `BigInt`); LLVM bitcasts (`Op::BitCast`).
- **NaN:** `to_bits` gives every NaN as the one with only its quiet bit set
  (`0x7ff8000000000000`, `0x7fc00000`). x86 makes `0.0 / 0.0` a negative NaN where JavaScript's
  is positive, and a `DataView` may not keep a NaN's payload, so the backends couldn't agree
  otherwise.
- **`to_hex` of unsigned integers** failed to compile (`self <= 0 - 1` put `-1` in a `u64`), and
  of `i64` and `u64` failed in JavaScript (`slice` at a `BigInt`). Both fixed, as bits are
  usually written in hex.

## Bytes as numbers (step 4)

- **All in the prelude, in Duckstruct:** `trait ToBytes` for numbers and `trait ReadNumbers` for
  bytes, from `as`, the bitwise operators, `to_bits` and `from_bits`. No new built-ins.
- **`to_le_bytes` and `to_be_bytes`** give as many bytes as the type is wide (`__width`), from
  its bits as a `u64` (`__raw_bits`: a float's own, an integer's two's complement). `number` and
  an unsuffixed decimal are `f64`s, 8 bytes; an unsuffixed whole number is an `i32`, 4. They
  pick with `is`, `is f64` first, as `to_bits` does.
- **Readers:** `read_u8` and `read_i8`, and `read_{u,i}{16,32,64}_{le,be}` and
  `read_f{32,64}_{le,be}`, each from a position `at: i32`. `__read` checks that the bytes are all
  there first, stopping the program with "can't read 4 bytes at 3: the bytes' length is 6", and
  then gives them as a `u64`, which a built-in for each width and order (`b.__u32_be(at)`) reads
  in one load natively; signed ones wrap with `as` from the unsigned type of their
  width.
- **Fixed on the way:** LLVM did arithmetic between a number of one type and a constant of
  another (`n - 1`, `n` a `u64`, in a body lowered for arguments the checker didn't see) as
  `f64`s, losing a big integer's low bits. A constant is now made the other side's type where it
  holds it exactly, as the checker makes a literal. `to_hex` of a `u64` was wrong on LLVM because
  of it, and `__hex_of` lost its `number` annotation, which converted a `u64` to an `f64`.
