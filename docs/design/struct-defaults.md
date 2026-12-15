# Default values for struct fields

Status: done.

## Goal

A struct with many settings can be built by giving the ones that matter:

```duckstruct nocheck
pub struct Timeouts {
  idle: number = 60000,
  request: number = 30000,
  response: number = 30000,
}

Timeouts { idle: 5000 }
```

It came from `http`, where `app()` became `Server {}`.

## Decisions

1. **A default is a function next to the struct.** `idle: number = 60000` adds
   `f __ds_default$Timeouts$idle(): number = 60000` after the struct (`lower_default` in
   `crates/hir/src/db.rs`), and a literal that leaves the field out calls it. So:
   - its names mean what they do where the struct is, not where the literal is: a
     parameter called `limit` there doesn't change a default that uses a `limit` here;
   - it can use private items of its module, and a local struct's can use what's around it;
   - it's checked once, against the field's type, with messages about the field;
   - neither backend has anything new: they see a function and calls of it.
2. **Worked out for each literal**, not once for the program, as a call in the literal
   would be. Values can't be changed, so it only shows when a default prints or is slow.
3. **It can't see the other fields.** They'd need an order, and a function that builds the
   struct says it better.
4. **It can't wait.** A literal would turn into a task because of a field it doesn't name.
5. **Only literals use defaults.** `decode` and `from_row` still say a field is missing:
   for text from outside, a default would hide a misspelt key. `Option<T>` is how a field
   says it may be missing there.
6. **Not for enum variants yet.** `Shape::Circle` without fields is a value, and it isn't
   clear it should be one when every field has a default.

## Not handled

- A default that builds its own struct without end (`struct S { next: [S] = [S {}] }`)
  overflows the stack when it runs, as any function that always calls itself does.
