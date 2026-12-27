# Number types

Status: in progress.

## Goal

```duckstruct
let count = 3              // i32
let half = 0.5             // f64
let byte = 255u8           // u8
let big = 9_000_000_000i64 // i64
let ratio = count as f64 / 2.0

f double(x) = x * 2
print(double(4))   // 8, an i32
print(double(1.5)) // 3, an f64
```

Until now every number was a 64-bit float. Programs that count, index and loop paid for
that, and the native backend couldn't use integer instructions.

## Decisions

1. **The types are `i8 i16 i32 i64 u8 u16 u32 u64 f32 f64`.** No `i128`, `isize` or
   `usize` for now.
2. **A literal says its type with a suffix**, as in Rust: `5u8`, `1.5f32`, `3f64`. `_`
   separates digits anywhere after the first (`1_000_000`). An integer suffix on a
   decimal (`1.5i32`) is an error, and so is a value its type can't hold (`300u8`).
3. **A literal without a suffix is flexible.** A plain integer (`5`) takes the number
   type of what it meets: the other side of an operator, an annotation, a parameter's
   written type, a struct field's. Nothing deciding, it's an `i32`. A plain decimal
   (`2.5`) does the same among the float types, and is otherwise an `f64`. That's what
   lets `f double(x) = x * 2` work for floats as well as integers: parameters aren't
   typed, so the `2` can't be decided when the function is written.
   - Flexibility belongs to known values: the checker already treats a known value as a
     type of its own, and a flexible number is one whose value is known (`let two = 2`
     stays flexible). When the value is lost (joined with another, `deconst`) it becomes
     its default type.
   - A flexible integer meeting a flexible decimal is a flexible decimal (`1 + 2.5` is
     `3.5`).
   - Where a flexible value meets a concrete type, the checker puts a conversion around
     it (`TypedExpr::Cast`, the node `as` makes), so neither backend has to work out
     what a literal became.
4. **Different number types don't mix.** `a + b` with an `i32` and an `f64`, or an `i32`
   and an `i64`, is an error; `as` converts (`a as f64 + b`). Nor do they in one value:
   `[a, b]`, `xs + ys` and `if c { a } else { b }` are errors too. `as` between number types
   works as Rust's does: floats to integers truncate and saturate (`NaN` is 0), integers
   wrap to narrower ones.
5. **Integer arithmetic is integer arithmetic.** `/` truncates toward zero, `%` has the
   sign of the left side. Dividing by zero stops the program.
6. **Overflow stops the program** with a message, in both backends and in every
   profile, as an index out of range does. In a value the checker works out while
   compiling, it's a compile error. `-x` on an unsigned type is an error.
7. **`number` means "any number type".** `f(x: number)` and `x is number` keep working
   and take any of them. A function's body sees the argument's own type, as before.
8. **The standard library's numbers get types.** Lengths and positions in strings,
   arrays and bytes are `i32`, and an index may be any integer type. A byte is a `u8`.
   `math` takes and gives `f64`. Ports, file descriptors and counts in `net`, `os`,
   `time` and `sqlite` are integers where they're whole.
9. **JavaScript keeps `i8` to `u32`, `f16`, `bf16`, `f32` and `f64` in JS numbers**, checking integer
   results fit their type (`Math.trunc` for division, `Math.fround` for `f32`, and the runtime's `f16round` and
   `bf16round` for the 16-bit floats: see [half-floats.md](half-floats.md)). **`i64`
   and `u64` are `BigInt`s.** Printing is the same in both backends: integers as
   integers, floats as JavaScript prints them.
10. **In the native backend each type is its LLVM type** (`i32`, `double`, ...), with
    `llvm.*.with.overflow` for checked arithmetic. A function gets one version for each
    combination of its arguments' types, as it already does for their kinds.

## How it works out

- **Settling.** A flexible value nothing decides settles where its value is lost: an
  integer to `i32`, or to `i64` and then `u64` when it doesn't fit, and a decimal to `f64`.
  Whole literals that are together settle on one type that holds them all, whichever comes
  first: every element of `[1, 9007199254740993]` is an `i64`, and so are the values of a
  map or the branches of an `if` with those two. Written where an array of another number
  type is wanted (`let xs: [u64] = [1, 9007199254740993]`), they're that type instead.
  So are those at one place of its tuples or objects: the first part of both in
  `[(1, 2), (9007199254740993, 3)]` is an `i64`, and beside a part whose type is written
  (`[(x, 2), (1, 3)]`, `x` an `i64`) it's that type. A declared tuple or object type reaches
  its parts the same way (`let t: (i64, u8) = (1, 2)`).
  A set made from them where a `Set` of a number type is declared is one of that type too
  (`let s: Set<u8> = [2, 1].to_set()`), whether by a `let`, a parameter, a field or a
  result; one made from a variable (`xs.to_set()`) holds what the variable does.
  The elements of two arrays that `+` puts together are one array's: the `0` of `[0] + ys` is
  what `ys` has, and `[300] + bytes` is an error, as `[300, bytes[0]]` is.
  An array of whole and decimal literals only (`[0, 2.5]`) is all decimals, as `0 + 2.5`
  is.
- **A literal in a branch** is what the other branches give: `if c { 0 } else { big }` is an
  `i64`, through any more `if`s, `match`es and arrays of literals in them. (Two literals and
  nothing else are an `i32`, as above.)
- **A loop that starts from a literal in an array** is of what its body puts beside it:
  `for .. |[0]| |all| all + ys` gives what `ys` holds, and so does `(0, [0])` with `ys` added
  to its second part. Starting from a value whose type is known (`[n]`), it's an error to add
  another type to it.
- **What puts two types in one place is the error** (`type::number_mismatch`, `mixes.rs` in the
  checker): an array, a map, a joined array, an `if`, a `match`, a loop, or a struct whose fields
  are one type parameter's. Places are looked at one by one, inside arrays, tuples, objects, maps and
  type arguments: `(n, big)` is fine, and `[(n, 1), (big, 2)]` isn't. An `f64` could hold neither
  an `i64` nor what it's asked for later (`xs[0] / 2`), and natively that's what it was.
  Three things aren't reported. Where the type that's wanted says `number`, or a trait, it holds
  any (`let xs: [number] = [n, big]`), and natively that rounds an `i64` past 2^53. A parameter
  declared `i32 | i64` is given one of them by each call. And a branch picked by the type of a value
  that isn't known yet (`if x is f64 { .. } else { .. }`) is checked in each call by itself.
- **A literal beside an unknown** (`f(x) = [1, x]`) is what `x` is in that call. JavaScript has
  a version of the body for it. LLVM makes it that where it lowers the body for a kind of `x`
  (`crates/codegen/src/llvm/mir/lower/literals.rs`).
- **A literal given to a function** whose parameter has no type written is what it meets in the
  body: `add(1, big)` of `f add(a, b) = a + b` is given an `i64`. The checker finds which by
  checking the body: as the literal settles by itself, or else as each type that a literal is made in
  there, or that the call gives beside it (`settle_arguments` in `numbers.rs`). One that has to be two types at once
  (`(a + x, a + y)`) stays a literal: JavaScript has a version for it, and LLVM works it out with an
  `i64` or a `u64` as one (`literal_meets` in `lower.rs`).
- **Numbers are equal if their values are**, whatever their types, where a value may be of
  more than one: `==` on an `i32 | i64`, inside arrays and objects, and as a map's keys.
  JavaScript's `===` says a `BigInt` never equals a `number`, so it's not used there.
- **Arithmetic on a union with an `i64` or a `u64`** can't also be on another type: `x + 1` and
  `x + n` with `x` an `i32 | i64` are errors, as adding an `i32` to an `i64` is, though `x + x`
  isn't. (An `f64` can't hold every `i64`, and a `BigInt` and a `number` can't be added.) Such a
  value comes from a declared parameter, as nothing else makes one. Beside
  a union with one number type (`string | i64`) a literal is that type.
- **`number` holds a value as an `f64` does.** A literal given where `number` is written
  (`f(x: number)`, a field, a match case on a `number`) becomes a `number` that keeps its
  value, worked out as a float. Mixing a concrete type with `number` gives `number`, and
  so does joining one with a value whose type isn't known yet (what a recursive call gives
  while its function is being checked).
- **A body for each number type.** Parameters aren't typed, so one JavaScript body can't
  serve an `i32` caller (integer `/`, checked results) and an `i64` one (`BigInt`s). The
  checker checks the body again for each combination of number types a call gives it,
  and JavaScript writes a version (`name__n1`) for each one whose text differs from the
  shared body's. Versions that call themselves or each other, and are otherwise alike, are
  one: they're named once all are written (`crates/codegen/src/js/versions.rs`). LLVM
  already made a version per argument kind.
- **A function that's a value carries its versions.** `by(n)` can't name one, as `by` may be
  any function. So each call through a value whose arguments hold a number that isn't an
  `f64` is given a number for their types, and asks for it: `(by.__n1 || by)(n)`. Once a
  program is checked, each function that's a value, wherever it's made, is checked again for
  the types it's asked for: those of the calls it can come to, where the checker sees them,
  and of every call of an unknown function that gives as many arguments. It's then written
  as `Object.assign(a => a / 2, { __n1: ... })`, with only the versions that something that
  runs asks for and that do something else. (`function_values.rs`, in the checker and in
  `crates/codegen/src/js`.) A function made in a function that's made in another has a
  version for each combination, so there's a limit of 256 for one written function. Past it
  a call gets the function as it's written.
- **A trait's methods have versions in JavaScript too.** A method called on a value that's
  only known by its trait (`for shape in shapes { shape.scale(n) }`, with `shapes: [Scale]`)
  is picked when the program runs. The call says which types it gives, and each `impl` is
  registered with a version for them. Each also has one for what its own `self` holds
  (`self.x / 2`, with an `i32` in `x`).
- **What such a call gives** is what the trait declares. Where it declares nothing, it's what
  every `impl` in the program gives for those arguments, if that's one type. Otherwise it
  isn't known: in JavaScript, dividing it by an integer is then a float's division, so declare
  the method's result where it matters.
- **In LLVM, `number` is an `f64`**, and numbers of different types meeting where one
  kind must hold both (a union, a `Task<number>` given a `Task<i32>`, a `Tree<number>`
  holding a `Tree<i32>`) are converted to it, unless one of the types has every value of the others:
  an `i32 | i64` is held as an `i64`. A constant is converted while compiling.
- **`is` can't always tell number types apart.** In JavaScript `i8` to `u32` and `f64`
  are all JS numbers, so where a value may be either (`x is i32` on an `x: number`) the
  test can't be made when the program runs: the checker reports it
  (`type::type_test`) and suggests `as`. A `match` case is the same: until `BigInt`, one was let through, and the
  native backend then failed on it. `as` takes a union of number types, each of which it converts.

## Tests

- Lexing and parsing suffixes, separators, bad suffixes and `as`.
- The checker: each literal's type, flexible literals against each concrete type,
  mixing errors, overflow and division by zero worked out while compiling, `as` values,
  annotations, `number` as any, `is i32`, match on number types.
- Programs in `tests/programs` for each backend: integer division, overflow stopping a
  program, casts, `i64`/`u64` beyond 2^53, `f32` rounding.
