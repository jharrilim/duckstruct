# Type annotations

Status: implemented. Every annotation position is parsed, lowered and type-checked;
both backends compile annotated programs.

## Goal

Optional type annotations for when you want something strict, or want to say what you
mean, instead of duckstruct's inferred, structural (duck) typing. Unannotated code keeps
working exactly as before, and annotations can be added one position at a time.

## Grammar

```
TypeAnnotation = ':' Type

Type           = TypeAtom ('|' TypeAtom)*           // number | string (a union)
TypeAtom       = NamedType | ArrayType | ShapeType | FunctionType | '(' Type ')'
NamedType      = Identifier ('::' Identifier)*      // number, string, boolean, Point, shapes::Point
ArrayType      = '[' Type ']'                       // [number], [[string]]
ShapeType      = '{' (ShapeField ','?)* '}'         // { x: number, y: number }
ShapeField     = Identifier TypeAnnotation
FunctionType   = 'f' '(' (Type ','?)* ')' TypeAnnotation?   // f(number, string): boolean
```

- **Type names** are the same names trait impls already use (`impl Renderable for number`):
  `number`, `string`, `boolean`, struct names (optionally module-qualified), plus `array`
  and `object` for "any array" / "any object". They are ordinary identifiers, not
  reserved words, so existing variables named `number` keep working.
- **Shape types** describe a duck type: any value with these fields, structurally. A struct
  instance with those fields satisfies one.
- **Union types** (`number | string`) are a value of any of their members. `|` binds
  loosest, so a function type's return type takes the whole union after it
  (`f(): number | string`); parentheses group (`(f(): number) | string`). In the checker,
  `Ty::Union` is built with `Ty::union`, which flattens, drops values and merges members
  that join (`number | number` is `number`; two arrays become an array of the union of
  their elements). An `if`/`else` whose branches have different types, and a mixed
  array's elements, have a union type. A union fits a type when every member does, and a
  value fits a union when it fits a member. An operation on a union applies to each
  member and gives the union of the results. `x is T` narrows it (below).
- **Function types** mirror function declarations: `f(params): return`.
- **`match`** (an expression): `match subject { T name => value, _ => value }`. A case's
  type is anything `is` can test, or a union of them (any one matches); the name is
  optional and binds the value narrowed to the case; `_` matches anything. Commas
  separate cases (a trailing one is allowed). The subject is evaluated once; a variable
  subject is narrowed in each case, to what's left that the case matches. Known members
  no case covers are an error ("doesn't cover"); a case that can't match anything left,
  or follows cases that cover everything, is a warning and dropped. A subject of unknown
  type with no `_` fails at runtime when nothing matches (`fallback`: JavaScript throws;
  LLVM aborts, through `switch_on_union_partial`, or reports a compile error when the
  subject isn't a union and no case fits its kind). A case may take the value apart with
  a pattern after its type (`Point { x, y: h }`), or be an array pattern alone
  (`[a, _]`, written without a type: the parser reports `array [a, _]`, and the HIR gives
  it the type `array`): the HIR binds the value to a hidden name and reads each part
  with a `let`, as destructuring `let` does. A top-level array pattern also tests
  length: it matches arrays with at least as many elements (`min_len`; `[]` exactly
  none, `exact_len`), so it covers only arrays of known, long enough length, or every
  array left after `[]` and a pattern needing one element (`[first, ...rest]`), in
  either order; others stay for later cases, and a shorter array falls through at
  runtime (LLVM chains the cases a kind fits in `match_cases`). Nested patterns only bind. A case may instead be a
  literal (`0`, `-1`, `"quit"`, `true`; any expression the checker knows the value of),
  matching a value equal to it; and any case may have a guard (`... where condition =>`),
  checked after its names are bound. A literal case narrows the subject to its value and
  covers only values known to equal it, except that a boolean left after `true` is
  `false` (`split_by_literal` keeps values rather than widening them), so `true` and
  `false` together cover `boolean`. A guarded case covers nothing. JavaScript tests
  `=== literal` and wraps the body in `if (guard)`; LLVM's case chain compares with the
  literal and checks the guard, falling through to the next case at either. A pattern
  may hold literal values (`Shape { kind: "circle" }`, `[0, y]`): each becomes a
  check, a `PatternRead` of its part and the literal (`MatchCase::checks`), typed as a
  boolean `==` and tested after the names are bound, before the guard. A case with a
  check that may fail covers nothing, like a guarded one; a check that can't pass warns
  that the case never matches. A `let` pattern can't hold values (`Expr::BadPattern`,
  an error when checked). An array pattern may hold one `...name` or bare `...`, anywhere
  (in `let` too; a second is a `BadPattern`): names before it read from the start
  (`PatternStep::Element`), names after it from the end (`FromEnd`, typed
  `ArrayElementFromEnd`: JavaScript `.at(-k)`, LLVM `len - k` with an abort when the
  array is shorter than the pattern's names), and the rest is the elements between, as a
  new array (`PatternStep::Rest`, `TypedExpr::ArrayRest`; JavaScript `.slice(a, -b)`,
  LLVM a generated `ds_rest_<kind>` that dups what it copies). It doesn't count toward a
  case's length test.
  On LLVM, an element of a mixed array reads as a union; it's narrowed to the member its
  checked type names when there is one, and an operator on a union aborts on a pairing of
  members it doesn't take (the checker leaves those out as impossible) rather than
  failing to compile.
  Warnings come only from checking a function's definition: the body checked again at
  each call, with that call's argument types, records errors but not warnings
  (`Diagnostics::quiet_warnings`).
- **Type tests** (`x is T`, an expression that binds like `==`) ask whether a value has a
  type that can be told apart at runtime: `number`, `string`, `boolean`, `array`,
  `object`, a struct name or a trait name. Element-typed arrays, shapes and function
  types can't be tested. In `if x is T { a } else { b }` with `x` a variable, `x` has the
  members of its type that fit `T` in `a` and the rest in `b`; a member whose type can't
  decide (an unknown type) becomes `T` in `a` and stays in `b`. A test the type decides
  folds to `true`/`false`. Tests combine through `!` (swapping the branches), `&&` (both
  sides' facts hold when it's true; the right side is checked with the left's) and `||`
  (the reverse). An annotated parameter keeps its written type when inlined at a call
  whose argument's type is unknown.

## Where annotations go

| Position | Syntax |
|---|---|
| Struct fields | `struct Point { x: number, y: number }` |
| Function parameters | `f slope(c: { x: number, y: number }, scale)` |
| Lambda parameters | `f(x: number) = x + 1` |
| Return types | `f area(s): number { s.w * s.h }`, `f twice(x): number = x * 2` |
| Lambda return types | `f(x): number = x + 1` |
| Trait method signatures | `f render(x: number): string;` |
| `let` | `let total: number = sum(xs)` |
| Destructuring | `let { x, y }: Point = p`, `let [a, b]: [number] = xs` |

Every annotation is optional except struct fields, which must be annotated (a struct field
is only a name and a type).

Struct fields are separated by commas or newlines; a trailing comma is allowed:

```duckstruct
struct Point {
  x: number,
  y: number,
}
```

## Decisions

- **`name: Type`**, the TypeScript/Rust convention. `:` already appears in object literal
  fields (`{ x: 1 }`, a value) and destructuring aliases (`let { x: alias } = z`, a
  name); annotations never appear in those positions.
- **Destructuring is annotated as a whole** (`let { x, y }: Point = p`). `let { x: number }`
  already means "bind field `x` to a variable named `number`", and keeps that meaning.
- **`struct Point { x: number }` vs `Point { x: number }`:** the first declares a type,
  the second gives `x` the value of a variable named `number`. Same shape, different
  position, as in TypeScript and Rust. Type names stay unreserved for now; reserving them
  would make the second form an error but could break programs using those names.
- **Impl targets are unchanged** (`impl Trait for Point`); they already name types.

## Implementation status

- Lexer, parser, AST and HIR: done. Unannotated code produces the same syntax trees as
  before.
- Type checker:
  - **Struct fields: done.** Written types resolve to `Ty`; `[T]` is an array whose every
    element is `T` (`ArrayTy::Of`, next to `ArrayTy::Elements` for arrays whose elements
    are known one by one). A mixed array's elements have a union type (`[1, "a"]` holds `number | string`). `Name { ... }` needs exactly the
    declared fields, each of its declared type (a struct-typed field takes that struct; a
    shape-typed one any value with those fields). Reading a field gives its declared
    type, reading an undeclared one is an error (unless it's a trait method), and struct
    instances satisfy duck-typed parameters through their declared fields. A struct can't
    contain itself directly.
  - **`let`: done.** The value must fit the annotation (same rule as struct fields); the
    binding keeps the value's own, more precise type, so known values still fold.
    An array, a map or a set may still be given all it's declared to hold: after
    `let all: [number | string] = [1]`, `all.push("a")` is fine (`inference/held.rs`).
  - **Parameters and returns: done.** An annotated parameter starts as (and keeps) its
    written type instead of having one learned from the body: reading a field or calling
    a method its type doesn't declare is an error. Calls check arguments against it (a
    struct-typed parameter takes that struct; a shape-typed one any value with those
    fields). A return annotation checks the body's type, and becomes the function's
    return type when the body's isn't known.
  - **Trait signatures: done.** An impl method inherits its trait's annotations wherever
    it doesn't write its own, and is then checked like any annotated function; where both
    annotate, they must agree. A trait name is a type (`Ty::Trait`): a value fits when its type has an `impl` of
    the trait (struct instances and primitives) or it's an object (duck-typed; the
    checker can't tell an object literal from a duck-typed parameter's learned type).
    Only the trait's methods can be called on it, typed by the trait's signatures.
    Traits are registered before any statement is checked, so a trait type can come
    before its trait. Dispatch: LLVM lowering resolves a trait method call per function
    version, from the receiver's kind (`TyCheck::trait_impl_for`); the JavaScript backend
    tags instances of structs with trait impls (under a non-enumerable `Symbol`),
    registers each impl, and sends calls on values of unknown type through
    `Duckstruct.Lib.Traits.call`, which picks the implementation by tag or `typeof`
    (`crates/std/src/js/traits.js`).
  - **`match`: done** (`infer_match` in `inference/narrowing.rs`, without destructuring
    cases yet). LLVM switches on a union subject's tag and lowers each member's first
    matching case; JavaScript calls a function of the value that tests each case in turn.
    An `if`/`else` with a branch of unknown type is itself unknown (it used to take the
    other branch's type, which decided type tests on it wrongly).
  - **Type tests and narrowing: done** (`inference/narrowing.rs`). LLVM decides a test
    from the value's kind; an `if` testing a union switches on its tag and lowers each
    branch only for the members that take it, with the variable bound to the member.
    `&&`/`||` switch on the variables their left side tests, so the right side is lowered
    only for the kinds that reach it; under a switch every test is a known answer
    (`static_truth`). A version whose body gives only some members of its declared union
    return type wraps the value in that union.
    JavaScript checks with `typeof`/`Array.isArray`, the struct tag (instances of any
    struct named in an `is` test are tagged too) and `Traits.implements`, which looks up
    impls or, for objects, the trait's method names (registered with `Traits.trait`).
