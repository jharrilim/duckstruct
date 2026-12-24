# Passing large values

Status: built, in `crates/codegen/src/llvm/mir/by_pointer.rs`.

```
struct Order { id: i32, customer: string, country: string, items: i32, … }   // twelve fields

f fits(rule: Rule, o: Order): boolean = match rule {
  Rule::All { a, b } => fits(a, o) && fits(b, o),
  …
}
```

An object or an enum is a struct at the LLVM level, a value rather than a place in memory. That's what lets LLVM take
it apart, and why one of a few fields costs nothing. But a function was passed each of its fields: six in registers, and
the rest copied to the stack for every call. Rust passes a pointer.

## What's passed by pointer

An object, a closure's captures or a union with **more than 4 parts** (numbers and pointers, all the way in: a
`[string]` is two). The function reads what it uses through the pointer, and nothing else.

These still are passed as their fields:

- Smaller ones: reading them from memory again costs as much as passing them. A union of a tag and a word in two registers is why
  `expressions` is quicker than in Rust.
- Those given to an async function, which goes on after its caller has.
- Those of functions C calls, or that are known by their address.

## Pointing to where it is

The gain is in not copying, so a caller points to where the value is already, if that's in memory: an element of an array, what's
in a box, what the caller was itself given by pointer, or a field or variant of one of those.

That must stay as it is until the call returns. Nothing changes a value while something holds it, as an update in place needs
its only reference. So it's enough that the array or box is held:

- It's *lent*: something else holds it for as long as the caller runs ([memory-management.md](memory-management.md), stage 6).
- Or it's used after the call, if only to be dropped. The caller holds it until then.
- Or it was read out of something that is.

In `for o in orders { fits(rule, o) }` that's so, as `orders` is needed for the next round. In `fits(rule, [a, b][i])` it isn't:
the array is let go of as soon as it's been read. What isn't sure to stay is copied to the caller's stack, and what isn't in memory yet
is put there. This is worked out once the `dup`s and `drop`s are written, as they say how long things are held.

## Last calls

A call that's the last thing a function does takes the function's place on the stack. So two functions that each end by calling the
other can go on forever. A copy for the call would be in the place that it takes, and they'd run out of stack: at 3
million calls they did. So where a last call would copy something for a function that can come back to the caller, that function
is passed its fields. (A function that ends by calling itself is a loop before it gets here.)

## What it gave

| ms | Fields | Before | Now | Rust |
|---|--:|--:|--:|--:|
| A tree, with a large variant in one leaf of 8 | 4 | 166 | 123 | 72 |
| | 8 | 271 | 191 | 149 |
| | 32 | 561 | 300 | 286 |
| An array of enums, through three calls each | 4 | 61 | 65 | 58 |
| | 8 | 67 | 63 | 58 |
| | 32 | 227 | 66 | 56 |
| An array of structs, through five calls each | 4 | 91 | 89 | 78 |
| | 8 | 120 | 92 | 94 |
| | 32 | 338 | 89 | 88 |
| `rules`, 300 rounds | 12 | 1,699 | 1,286 | 1,347 |

With 2 or 6 for the limit, those of 5 and 6 parts told them apart: a tree of them is a quarter quicker by pointer, and there's no
difference below.

What was in the benchmarks has nothing so large, and isn't changed. Of what's in `tests/programs`, it's mostly those with an
HTTP request (11 words). Object files are 0.5% bigger.

**Async functions' frames are a little bigger**: programs with HTTP allocate 1 to 2% more bytes, in as many allocations. The room for a
copy is marked as used for only as long as the call, or it would be twice that.

## What was tried and left out

**A block of its own for a large variant**, with a pointer in the enum. By hand in C, a tree is walked in 60 ms whatever the size
of its large variant, as the small ones don't make room for it. But where most values are the large one, an array of them takes twice as
long to make and read. Which it'll be isn't known while compiling. As in Rust, it can be written that way: a variant
that holds an array, or another of the same enum, holds a pointer.

## Not done

- What a function *returns* is still written to memory by it and read back whole.
- An array that's let go of early could be kept until after the call, so that nothing is copied.
