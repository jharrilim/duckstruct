# Type functions: `impl Type { f name(...) }`, called as `Type::name(...)`

Status: steps 1 and 2 built; steps 3 and 4 planned. Asked for by [#21](https://github.com/jharrilim/duckstruct/issues/21)'s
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
   `f32::from_bits(b)`, over hidden built-ins on each backend.
4. **Bytes as numbers (#21):** `x.to_le_bytes()` and `x.to_be_bytes()` on every number type, and
   `b.read_u32_le(at)`-style readers for each type both ways, stopping the program past the end
   as `b[i]` does. `f16` and `bf16` are left for later.
