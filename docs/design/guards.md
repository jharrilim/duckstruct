# Guards: `let ... else` and `guard ... else`

## Goal

Duckstruct has no `return`, so checking something up front and giving up early means
nesting the rest of the function inside an `if` or a `match`. `?` already flattens this
when giving up means an error, but not when it means an ordinary value:

```duckstruct
f describe(input) {
  match parse(input) {
    Result::Ok { value } => if value < 0 { "negative" } else {
      // the real work, two levels deep
    },
    _ => "not a number",
  }
}
```

Guards give the same function a flat shape, without adding `return`:

```duckstruct
f describe(input) {
  let Result::Ok { value } = parse(input) else { "not a number" }
  guard value >= 0 else { "negative" }
  // the real work
}
```

Function clauses with guards (Haskell's or Elixir's `f fib(n) | n < 2 = n`) were
considered and left out: they're another way to write a `match` on the parameters,
don't reduce nesting, and spread a function's duck constraints over several clauses.

## Decisions

1. **Two forms.**
   - `let <pattern> = <value> else { <block> }`: when the value matches the pattern, its
     names are bound for the rest of the block; when it doesn't, the `else` block runs.
   - `guard <condition> else { <block> }`: when the condition is false, the `else` block
     runs. `guard` becomes a keyword (no program or test uses it as a name).

2. **The `else` block gives the value of the enclosing block, which ends there.** It
   doesn't leave the function unless that block is the function's body. This is what
   keeps it from being a `return`: a guard means "the rest of this block is the case
   where this holds". In a function's body that's the function's value; in an `if`
   branch it's the branch's value; in a `for` body it's that iteration's value.

3. **They are written as what they mean, in lowering (HIR).** A block
   `{ a; let P = v else { e }; rest }` is lowered as `{ a; match v { P => { rest }, _ => e } }`,
   and `guard c else { e }` as `if c { rest } else { e }`. The type checker and both
   backends see only `match` and `if`, so narrowing, the coverage check, types (the
   block's type is the union of `rest`'s and `e`'s), async and memory work as they do
   for those.

4. **Any `match` pattern.** `let ... else` takes everything a `match` case does: variant
   and struct patterns, typed parts (`number n`), literals. A plain `let` keeps rejecting
   patterns that can fail ("typed part in a let pattern"), with a help line pointing at
   `let ... else`.

5. **The `else` block is checked like any other branch.** A function declared `: string`
   needs a string from it too, and it can use `?` like the rest of the function.

6. **A pattern that always matches is a warning**: "this `else` never runs", from the
   coverage check that already warns about a `match` case that's never reached, with
   wording for a `let ... else`. Likewise `guard true`.

7. **Not at the top level of a program.** A program's statements have no value to give,
   so a guard there is an error: "a guard needs a block to end; put it in a function".

8. **The value can't end with a block.** In `let v = if c { a } else { 0 }`, the `else`
   would be ambiguous: the `if`'s own, or the guard's. As in Rust, a `let ... else` whose
   value ends with `}` (`if`, `match`, a block, a `for` with a block body) is a parse
   error, with help to put the value in parentheses. `guard`'s condition is the same.

## Questions to settle

- **Guards in any block, or only a function's body?** Decision 2 is consistent wherever
  a guard goes, but someone expecting `return` may be surprised that a guard inside an
  `if` branch leaves only the branch. Allowing them anywhere is simpler to explain
  ("the rest of this block"); allowing them only in a function's body is safer to start
  with and can be relaxed later. Recommended: any block.
- **A `where` on `let ... else`?** `let Some { value } = x where value > 0 else { 0 }`
  would save a line, but `guard value > 0 else { 0 }` on the next line says the same.
  Recommended: not now.
- **Nothing after the guard.** `guard c else { e }` as a block's last statement makes the
  block's value `e` or nothing (`void`). That's what an `if` without `else` does, so it's
  allowed, but it's probably a mistake when the block's value is used; the existing
  unused-result checks may catch it.

## Steps

1. Parser: `guard` keyword, `GuardStatement`, and `LetStatement` with a `match` pattern
   and an `else` block (decision 8's error); parser tests in `crates/parser/src/lib.rs`;
   the tree-sitter grammar (`tree-sitter-duckstruct`).
2. AST and HIR: lowering a block's statements after a guard into the guard's success
   branch; HIR needs a block without its own syntax node for that branch.
3. Type checker: the messages for decisions 4, 6 and 7, with spans on the guard rather
   than the `match` or `if` it's lowered to.
4. Tests: a program (`tests/programs/guards.ds`) run on both backends, including a guard
   in an async function and in a `for` body; error-message snapshots; docs (a "Guards"
   section in the syntax page, and `errors.md`'s note that `?` is the guard for errors).
