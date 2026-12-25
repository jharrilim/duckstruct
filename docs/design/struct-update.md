# A struct or an object with some fields changed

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
5. **Objects too**, from an object or a struct, and with fields that the base doesn't have. See [below](#objects).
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

## Objects

`{ ...o, n: 1 }` has all of `o`'s fields, and which those are isn't always known where it's written: `o` may be a parameter without a
type, or one whose type names only some of what it's given. That would seem to need a type that says "all of `o`'s, and `n`". It
doesn't, as a function's body is checked again for each call, with what that call gives.

- **Where the base has just the fields its type says** (a struct, or an object that's written out), it's an object with each of them
  read, as for structs.
- **Otherwise it's an `OpenObject`**, which keeps the base. The type checker gives it the fields it knows of, or no type if it knows none.
  The native backend compiles a function for each kind of thing it's given, so it always knows the fields, and reads each there. In
  JavaScript it's `{ ...o, n: 1 }`, without the mark that says which struct `o` is.
- **It keeps the fields that a parameter's type doesn't say.** `f show(p: { x: number }) = p` already gives back all of what it was given,
  so `{ ...p }` does as well.
- **An opaque struct has none to give** outside its module.
- **A base that may be one of several things** needs the same fields in each, as an object's fields are the same each time.

What a call gives is known only at the call here, so two things that weren't checked there are now: that it's what the function declares to
return (`f go(p): { x: number } = { ...p, x: "s" }`), and that a field read of it is one it has (`go({ y: 1 }).z`).
