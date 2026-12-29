# Tuple structs

Status: built, on both backends. `Result` and `Option` are made of them: see [below](#result-and-option).

A struct or an enum's variant whose fields have no names, only types. With named fields, taking an `Ok` apart under another
name was `Result::Ok { value: count }`, and building one always said `value`. That says nothing where there's one field.

```duckstruct
struct Meters(f64)
enum Reading { Celsius(number), Range(number, number), Broken }

let Meters(m) = Meters(2.5)
f show(r: Reading): string = match r {
  Reading::Celsius(degrees) => "${degrees} degrees",
  Reading::Range(low, high) => "${low} to ${high}",
  Reading::Broken => "no reading",
}
```

## Decisions

1. **Built like a call, `Meters(2.5)`,** and only that way: `Meters { 0: 2.5 }` isn't written. A struct with named fields is only
   built with braces, so what a definition looks like is what its values look like.
2. **Read by position, `m.0`,** as a [tuple](tuples.md) is.
3. **At least one field.** `struct Unit()` is an error, since `struct Unit {}` and a variant's name alone already say it.
4. **No defaults,** as there's no name to leave out.
5. **Named, unlike a tuple.** `Pair("a", 1)` isn't a `(string, number)`, nor the other way round. A tuple's pattern does take one
   apart, `let (a, b) = pair`, as `{ x, y }` takes any struct with those fields.
6. **A pattern with its name can be anywhere a value can't be tested** (`let`, `for`, a parameter) when the value is known to be that
   struct. A variant's can't: even where the checker knows which variant it is, that can change with the code that made it. A
   `let ... else` or a `match` takes those.
7. **Printed as built,** `Meters(2.5)`.
8. **JSON leaves the struct out.** One field is its value alone, and several are an array, as a tuple is. A variant needs an object for
   its `"type"`, so what its fields would be as a struct goes in `"value"`: `{ "type": "Range", "value": [3, 9] }`.
9. **The name isn't a function.** `xs.flat_map(Meters)` is an error for now. A function around it, `f(x) = Meters(x)`, does.
10. **Not for database rows, tables or C structs,** which go by their fields' names.

## How it's built

**The fields are named `0`, `1`, ...,** from `StructField::name` in the AST on. No program can write such a name, so
`hir::ty::are_positional` tells the two kinds apart by it, and the rest treats a tuple struct as a struct: layouts, reference
counting, `==`, map keys, generics and `match` coverage needed nothing new.

- **Checker:** `positional` has each one's number of fields. A call whose callee is one (`tuple_struct`) is checked as the struct
  literal with fields `0`, `1`, ... A pattern is a tuple's, whose length is checked against the struct's (`positions`).
- **Where nothing can be tested,** the type in a pattern is an `Expr::KnownAs`: an error unless the value is always that struct.
- **LLVM** keeps the fields in order by position, not as text, where `"10"` comes before `"2"`.
- **Printing and JSON** look for a first field called `0`, in both runtimes and in the debugger's printers.

## `Result` and `Option`

They're `enum Result<T, E> { Ok(T), Err(E) }` and `enum Option<T> { Some(T), None }`, so a pattern names what's in one as it
likes: `Result::Ok(count)`. They had named fields before (`Ok { value: T }`, `Err { error: E }`, `Some { value: T }`), and a program
written for those has to change:

- **`Result::Ok { value: x }` is `Result::Ok(x)`,** built or in a pattern, and `r.value` and `r.error` are `r.0`. The old ways are
  errors that say so.
- **A program's own `Result` or `Option`** works with `?` when it has the prelude's variants *and* fields, so one with the old
  named fields no longer does.
- **An `Err` written as JSON** has what it holds in `"value"`, where it was in `"error"`. An `Ok` is as it was, and so is an
  `Option`: its value, or `null`.
- **Printing** shows `Option::Some(1)`, not `Option::Some { value: 1 }`.

What the compiler makes and reads itself (`?`, a loop without a starting value, C's and the browser's optional values, JSON,
database rows) goes by the field's position, `hir::ty::HELD`.
