---
title: Memory management
description: How native Duckstruct programs free their memory without a garbage collector, by counting references where the compiler can see them, in the style of Perceus.
---

A native Duckstruct program frees every block of memory it allocates, as soon as nothing
needs it, with no garbage collector and no `free` in your code. The compiler works out
where each value is last used and inserts the reference counting itself. The approach
comes from [Perceus](https://www.microsoft.com/en-us/research/publication/perceus-garbage-free-reference-counting-with-reuse/),
the reference counting of the Koka language, with borrowed parameters from Lean 4.

This is about native programs, built with the LLVM backend. A program built for
JavaScript leaves its memory to the JavaScript engine's garbage collector.

## Why counting is enough

Reference counting has a well-known weakness: two values that refer to each other keep
each other's counts above zero, and neither is ever freed. A Duckstruct program can't
make such a cycle. Nothing can be changed once it's made: fields can't be reassigned, and
`push` gives a new array rather than changing the old one. So a value can only refer to
values that existed before it, and plain counting frees everything. There's no cycle
collector and no pause to scan memory.

The compiler also knows the layout of every value. Each function is compiled once for
each combination of argument types it's called with, so in compiled code every value has
one known kind: a number, a string, an array of a known element kind, a struct of a known
shape, and so on. The code that counts and frees is generated for each kind, and values
need no type tags at run time.

## What is counted

| Value | How it's held |
| --- | --- |
| Number, boolean | A plain value: nothing to count. |
| String, bytes | A counted block. |
| Array | A counted block of its elements. Copying the array shares the block. |
| Map | A counted block. |
| Task | A counted block. |
| Struct instance, function value | A plain value, not a block. Its fields, or what the function captured, are counted. |
| A struct that holds itself | A counted block holding the struct, so that it can nest to any depth. |
| String literal | A block marked static, never counted or freed. |

Every counted block holds its count. A string's or an array's block starts with a small
header: its count, its length and its capacity. The value points just past the header,
so a string still ends in a NUL for the C library. What reads a string goes by the length,
though, since a string can hold a NUL of its own (`"a\0b"`).

## Where counts change

The compiler counts with two operations: `dup` adds one to a value's count, and `drop`
takes one away, freeing the block when the count reaches zero. Every expression gives a
value that whatever uses it owns. Then:

- A variable's **last use** moves the value along, with no counting at all.
- A use before the last one shares the value, so it takes a `dup`.
- A variable that's no longer needed is dropped right away, rather than at the end of
  its scope.

Here are two functions, and the compiler's mid-level IR for them after counting:

```duckstruct
f greet(name: string) { "hello " + name }
f show(name: string) {
  let g = greet(name)
  print(g)
  print(g + "!")
}
```

```text
fn f_show__s(v0 (name): string) -> number {
bb0:
  v1: string = call f_greet__s(v0)
  print v1
  v2: number = number 0
  v3: string = string "!"
  v4: string = concat v1 v3
  drop v3
  print v4
  drop v4
  v5: number = number 0
  ret v5
}
```

- `print(g)` only reads `g`, so `g` stays where it is.
- `g + "!"` is the last use of `g`, so `g` moves into the `concat`. Nothing else holds it,
  so the `"!"` is appended in place rather than to a copy (see below).
- The joined string is dropped once it's printed, which frees it.
- Dropping `"!"` does nothing: a literal is static.
- `name` is never counted. Neither function does more than read it, so both borrow it.

A branch that doesn't use a value drops it at its start. In
`f pick(c: boolean, a: string, b: string) { if c { a } else { b } }`, the `if` branch
drops `b` and the `else` branch drops `a`, so whichever isn't returned is freed.

Inside a loop, a variable from outside the loop is never at its last use, since the loop
body runs again. Each round takes a `dup` of it, and it's dropped after the loop. The
accumulator moves into each round and the round's result moves back.

## Borrowed parameters

A parameter that a function only reads, and never stores, returns or captures, is
*borrowed*: the caller keeps ownership, and a call counts nothing for it. The compiler
works this out for every function in the program at once. A parameter passed on to
another function stays borrowed only if that function borrows it too, so recursive
functions are settled by repeating the check until nothing changes.

This is the one place Duckstruct gives up some of Perceus's promptness. A borrowed value
is freed when its owner drops it, which can be after the borrowing function has finished
with it.

## Updating in place

Duckstruct's values can't be changed, but a value that nothing else holds can be updated
where it is, since no one could see the difference. `push` and string `+` do this:

- **Count of 1, with room:** write the new element or the new characters in place.
- **Count of 1, full:** grow the block to twice its capacity, then write. The block may
  move.
- **Shared, or static:** copy it, and leave the original alone.

So a loop that builds an array one element at a time takes linear time, not quadratic:

```duckstruct
let squares = for i in 0..1000 |[]| |acc| acc.push(i * i)
```

The accumulator moves into each `push`, and nothing else holds it, so every `push` writes
in place.

A loop does the same for what it goes through. An array holds its elements, so changing one would copy it.
But when nothing else holds the array, and the loop is the last to read it, each element is taken out as
the loop comes to it:

```duckstruct
f with_end(rows: [[i32]]): [[i32]] = for row in rows { row.push(0) }

print(with_end([[1, 2], [3]]))   // [[1, 2, 0], [3, 0]]
```

Every `push` here writes in place. Going through a map does too, by its entries or its `values()`. If the
array is used again after the loop, or it's a `let` at the top level, which is kept for the whole run, each `row` is copied.

## Small blocks

Blocks of up to 1024 bytes come from the program's own pool rather than from `malloc`.
A freed block goes on a list of free blocks of its size, and the next allocation of that
size takes it back, in a few loads and stores. A program that makes and frees many small
strings, such as one that splits text into words, spends far less time allocating.

## Large blocks

On Linux, on x86-64, a program asks for pages of 2 MB rather than 4 KB for each block of 4 MB or
more, such as a long array or a large map. They're quicker to get and to read from, and a block may
take up to 2 MB more than it uses. Run a program with `DUCKSTRUCT_LARGE_PAGES=0` to turn that off.

## What isn't done

Perceus can also reuse the memory of a value being freed for a new value of the same
size, made in the same function. Duckstruct doesn't need this for structs, which aren't
blocks of their own, and doesn't do it for strings and arrays.

A `let` at a program's top level is kept for the whole run: the system takes back its
memory when the program exits.

## How it's checked

Every test program runs with a count of its allocations, and must end with none left.
The LLVM backend's own tests also run under AddressSanitizer, so freeing a value too
early, or twice, fails a test.
