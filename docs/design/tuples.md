# Tuples

Status: built, all five steps, on both backends. Step 1 of [sequence-helpers.md](sequence-helpers.md)
([jharrilim/duckstruct#66](https://github.com/jharrilim/duckstruct/issues/66)).

A tuple is a fixed number of values, each of its own type, with no names: what `enumerate` and
`zip` give, a function's two results, or a sort key of several parts. Today a program makes up
an object, `{ index, value }`, or uses an array, which can only hold one type.

```duckstruct nocheck
let point = (3, "three")
let (n, name) = point
print(point.0 + 1)                 // 4
print(point)                       // (3, "three")

f divide(a: i32, b: i32): (i32, i32) = (a / b, a % b)
for (i, word) in ["a", "b"].enumerate() { print("${i}: ${word}") }
match divide(7, 2) {
  (q, 0) => print("exactly ${q}"),
  (q, r) => print("${q} rest ${r}"),
}
```

## The language

| | Written |
| --- | --- |
| A tuple | `(a, b)`, `(a, b, c)`; one of one element is `(a,)` |
| Its type | `(A, B)`; `(A,)` |
| An element | `t.0`, `t.1`, and `t.0.1` in one inside another |
| A pattern | `(a, b)` in `let`, `match` and `for`, nesting other patterns: `(i, { key, value })` |

## Decisions

- **`(a)` is still `a` in brackets;** a comma makes a tuple, so one element is `(a,)`, as in Rust
  and Python. `()` isn't a value: there's no unit type to give it, and nothing needs one yet.
- **Two elements at least is what's useful,** but `(a,)` is allowed so code that makes tuples of
  any length has no hole at one.
- **Elements by position, `t.0`.** `t.0.1` lexes today as `t`, `.`, `0.1`: after a `.`, the
  parser splits a number with a point into two indexes. An index past the end is an error that
  says how many there are.
- **Exact types:** `(i32, string)` is only `(i32, string)`. Unlike objects, there's no width
  subtyping, and a tuple of three isn't one of two. Each element's type joins as an array's
  elements do when two tuples meet, as in the two arms of an `if`.
- **`==` and map keys compare element by element,** as for structs. A tuple of key types is a
  key type, so `Map<(i32, i32), string>` works for a grid.
- **`t.0` on a value of unknown type doesn't teach it an object with a field `0`,** as
  `p.x` teaches a parameter it's an object with an `x`. A lambda like `f(p) = p.0` is
  checked at each call with what it's given.
- **Printed as written:** `(3, "three")`, strings quoted as inside an array, and `(1,)`.
- **JSON is an array:** `encode` writes `[3, "three"]`, and `decode` into a `(i32, string)` wants
  an array of exactly that many elements, each of its type.
- **Patterns in `let`, `match` and `for`;** not in a function's parameters, where no pattern is
  allowed yet (`f(p) = p.0`, or a `let` in the body). That is for all patterns, later.
- **`match` knows a tuple's elements:** `(q, 0)` then `(q, r)` covers all, and two `Option`s
  matched together, `match (a, b)`, are checked case by case.
- **Immutable,** as arrays and objects are.

## How it's built

- **Parser:** a `,` after the first expression in `(` ... `)` makes a `TupleExpression`;
  `TupleType` and `TuplePattern` likewise. `.` takes a number as well as a name.
- **Checker:** `Ty::Tuple(Vec<Ty>)`, with exact equality and assignability, printed `(A, B)`.
  Reading `p.0` on a parameter of unknown type doesn't teach it an object with a field `0`.
- **Below the checker, a tuple is an object whose fields are `0`, `1`, ...:** HIR destructuring
  reads them with `PatternStep::Field("0")`, so `match` coverage, which follows fields, works on
  tuples as it does on structs. On LLVM, `Kind::Object` is already a fixed, by-value struct of
  mixed kinds, with equality, hashing as a map key, counting and freeing over any shape. Its
  fields are kept in order by position, not as text (where `"10"` comes before `"2"`).
- **JavaScript:** a plain array, `[a, b]`, and `t[0]`: `Values.equals` and map keys already work
  on arrays. Printing tells a tuple from an array by its type, as the code knows it there.

## Tests

- Programs on both backends: making, reading and taking tuples apart; nested ones; `(a,)`;
  `match` coverage; `==`; tuples as map keys; printing; JSON both ways; a function giving one.
- Errors: an index past the end, a tuple of the wrong length or types, `t.x`.
- The parser and formatter on each new form, and `t.0.1`.

## Steps

1. Parser, AST, HIR and formatter.
2. The checker: `Ty::Tuple`, element reads, patterns and coverage, errors.
3. Both backends, printing and `==`.
4. Map keys and JSON.
5. Docs: a section in the syntax guide, and types.
