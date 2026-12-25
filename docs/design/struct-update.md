# A struct with some fields changed

Status: built.

```duckstruct
struct Point { x: number, y: number, z: number }
let p = Point { x: 1, y: 2, z: 3 }
print(Point { ...p, x: 9 })   // Point { x: 9, y: 2, z: 3 }
```

Values never change, so a program with state makes the same struct again and again with a field or two that differ. Writing out the
others is noise that hides which those are, and adding a field to the struct means finding every place. The
[vector database](vector-db.md) had five of them.

## Decisions

1. **`...`, as in patterns.** `[first, ...rest]` takes the rest out, and `Point { ...p }` puts it in. Rust's `..p` would be a range
   without a start.
2. **It comes first.** Then it reads as "`p`, but with this `x`". JavaScript allows it anywhere, and what comes later wins, so
   `{ x: 1, ...p }` loses the `x`. Here that's an error that says to write it first.
3. **The same struct only.** Structs are told apart by name everywhere else. One of several variants of an enum isn't enough: which it is
   has to be known, by a `match` or an `is`.
4. **No defaults.** The base has every field, so what isn't written is the base's.
5. **Not for objects, yet.** What `{ ...o, n: 1 }` has depends on what `o` has, which isn't known for a parameter without a type
   while it's being worked out from its uses. It would need a type that says "all of `o`'s, and `n`".
6. **A warning when every field is written** is left out: it's harmless, and stops being so once the struct gains a field.

## How it's built

`Point { ...p, x: 9 }` is checked as `Point { y: p.y, z: p.z, x: 9 }`, so nothing after the type checker knows of it. That matters
for more than simplicity: the native backend changes a field's array in place when nothing else holds it, which it sees from each
field being read by itself.

- A base that isn't a variable, or a field of one, is given a hidden name first (`lower_struct_literal`), so it's worked out once.
- The base's fields are read first, in the order the struct declares them, and then those written are worked out, in the order
  they're written.
- For a parameter without a type, reading the fields teaches the checker that it has them, as reading them by hand does. That it's the
  right struct is checked at each call.

**It costs what writing the fields out does.** Four programs that change a struct 20,000 times in a loop, in a struct in a struct, from a call's
result and by calling themselves were each as large as the same with every field written, and as quick. The vector database's index has as many
bytes of machine code as before, and saves the same file.
