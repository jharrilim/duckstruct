# Generics

Status: steps 1 to 3 (generic structs and enums; generic functions and bounds; `Task<T>`
written like any generic type) done on both backends. Next: `Result`, `Option` and `?`.

Generic functions as built: inside the body, a parameter typed `T` is checked as its
bound (`T: Display` as a `Display`) or, without one, as unknown (`_`), so the body is
checked like an unannotated function's. At each call, the parameters written with type
parameters are bound from the arguments, and each type parameter must stand for one type
(`type::type_param`); a declared result written with type parameters is checked at the
call with their types in place. Bounds are for functions' type parameters only, for now.

Deliberately, a generic function's declared result is checked at its calls, not at its
definition: `f swap<A, B>(p: Pair<A, B>): Pair<B, A> = p` is accepted when defined, an
error when called with a `Pair<number, string>`, and fine when called with a
`Pair<number, number>` (where it is right). Rust instead treats type parameters as opaque
types inside the body; that is stricter than duckstruct's checking of each call with its
own types, and would need operator traits for `a + b` on a `T`.

## Goal

Let types take type parameters, so the standard library can define `Result<T, E>` and
`Option<T>` (see [errors.md](errors.md)) and `Task<T>` stops being a special case, and so
annotations can say how a function's parameter and result types relate.

## What duckstruct already has

Functions are implicitly generic. An unannotated parameter's type is learned from use,
the body is checked again at each call with that call's argument types, and LLVM compiles
a version of the function per combination of argument kinds. So `f first(xs) = ...`
already works on any array, typed precisely at each call. What's missing is **generic
types**, and a way to write down relationships that inference already follows.

## The design

```duckstruct
enum Option<T> { Some { value: T }, None }
struct Pair<A, B> { first: A, second: B }

let p = Pair { first: 1, second: "a" }     // Pair<number, string>
let o: Option<number> = Option::None
f swap<A, B>(p: Pair<A, B>): Pair<B, A> = Pair { first: p.second, second: p.first }
```

1. **Generic structs and enums** declare type parameters in angle brackets after their
   name. An enum's parameters are shared by all its variants (each variant is a struct,
   `Option::Some<T>`).
2. **Type arguments are written only where types are**: declarations and annotations
   (`Option<number>`, `Result<string, FileError>`). Never in expressions: a struct literal
   infers them from its fields, so there's no turbofish (Rust's `::<>`), and `<` in an
   expression is always "less than".
3. **An undecided type parameter stays open.** `Option::None` on its own is
   `Option::None<_>`, which fits any `Option<T>`; joined with `Option::Some<number>` (two
   branches of an `if`), it's an `Option<number>`. This is the checker's existing unknown
   type (`_`).
4. **Generic functions** (`f first<T>(xs: [T]): T`) are optional: they let annotations
   relate types. Unannotated functions stay implicitly generic.
   In the body, `T` is what its bound allows where the function's checked by itself, and what
   the call gives it where that's checked. For LLVM, a version's argument kinds say what kind
   `T` is (`type_params_of`), which a `let c: Channel<T> = channel()` needs.
5. **Bounds** use the existing traits: `f show<T: Display>(x: T)`, later `T: A + B`.
6. **Built-ins**: `Task<T>` becomes a generic type like any other; `[T]` stays the way to
   write arrays.

## Representation

- `Ty::Instance(name, args)`: a struct (or enum variant) instance with its type
  arguments, empty for a non-generic struct. Field types are the declared ones with the
  struct's parameters replaced by `args`.
- `Ty::Param(name)`: a type parameter, inside the declaration that introduces it.
  Declared field types are stored with these and replaced on use.
- An enum's type `E<A>` is the union of `E::V<A>` for each variant.
- Instances are the same type when their names match and their arguments do, an unknown
  (`_`) argument matching anything; one is assignable to another when each argument is.

## Backends

- **JavaScript** ignores type parameters: a generic struct's instances are objects like
  any other struct's.
- **LLVM** compiles each instantiation separately (monomorphization, as Rust does): a
  struct's layout comes from its field kinds, so `Pair<number, string>` and `Pair<string,
  number>` are different layouts of `Pair`. Functions already get a version per argument
  kind.
- A generic type that holds itself (`List<T>`) is boxed on LLVM, as any struct that holds
  itself is (see [memory-management.md](memory-management.md#runtime-representation)):
  one box per instantiation.

## Steps

1. Generic structs and enums: declarations, type arguments in annotations, inference in
   struct literals and enum variants, field access, `match` patterns, both backends.
2. Generic functions and bounds.
3. `Task<T>` as an ordinary generic type.
4. `Result`, `Option` and `?` ([errors.md](errors.md)).
