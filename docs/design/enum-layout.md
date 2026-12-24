# How enums are laid out

Status: built, in `crates/codegen/src/llvm/unions.rs`. Large variants are still copied whole (see the end).

```
enum Token { Number { n: i32 }, Word { s: string }, Open { at: i32, deep: i32 } }
```

A value that may be one of several kinds is a *union*: any enum, `Option` and `Result`, or `i64 | string`. It was a
tag, saying which kind it holds, and then room for **each** of them, though it only ever holds one:

```text
before   { i64 tag, i32, string, i32, i32 }       5 fields, 32 bytes
now      { i64 tag, i64 }                         16 bytes
Rust     String's own spare bits are the tag      24 bytes
```

That cost more than memory. A union is passed to a function as its fields, each in a register or on the stack, so a
walk over an expression tree passed five words to each call where one or two would do.

## The layout

After the tag, each kind is laid out as it is anywhere else, all from the same place. A union is as big as its
biggest kind.

At the LLVM level a union is still a struct that's a value, not a place in memory, as LLVM does better with those.
Its fields after the tag are *slots*. For each word (8 bytes) of the room:

- **If all that have something there have the same**, the slots are that. So `Option<i32>` is `{ i64, i32 }`, as it was,
  and a word that's a pointer in every variant stays one.
- **If not, it's an `i64`.** What's put there is made an integer, a small one shifted to its bytes, and made what it was
  when it's taken out. These cost little or nothing: LLVM cancels one with the other, and a pointer or `f64` moves
  between registers in an instruction.

What a word is made of never moves anything. So a kind can be read at its address in memory, 8 bytes past
its union's, which is how maps read their keys and how a debugger reads everything.

That needs care in one place. LLVM puts each field of a struct as soon after the last as it can, but in memory there may be
a gap: `{ { i64, i16 }, f16 }` has its `f16` at 16, and in `{ i64, i16, f16 }` it's at 10. A word whose slots wouldn't
land where the kind has them is an `i64`. `slots_are_where_they_say` goes through a thousand structs for this. Random
programs found it, as maps looked for such keys in the wrong place.

What a union's kind doesn't use is left undefined. Nothing may read it: compare, hash, copy or free a union by its tag.

Debug info has a field for each kind, all at 64 bits, so a debugger shows every one and `tag` says which is there.
The scripts for gdb and lldb show that one, as `print` writes it.

## What it gave

Best of 7, in turns, on the same machine:

| | Before | Now | Rust |
|---|--:|--:|--:|
| `expressions`: a tree of an enum with four variants | 446 ms | 324 ms | 349 ms |
| An array of 100,000 shapes, added up 500 times | 148 ms | 77 ms | 83 ms |
| Arrays of 100,000 tokens, made and read 100 times | 77 ms | 65 ms | 99 ms |
| A JSON-like tree, added up 1,000 times | 230 ms | 143 ms | 128 ms |

- No other benchmark moved.
- Of the 313 programs in the tests, 206 allocate fewer bytes and none more. `http_client` allocates 27% less.
- Over 42 programs, object files are 11% smaller and compile about 5% sooner, as there's less to pass about.

## What was tried and left out

By hand in C, for `expressions`:

| | |
|---|--:|
| A slot for each type (`{ tag, i64, pointer }`) | 365 ms |
| A tag of 32 bits, with a small number beside it | 307 ms |
| **A tag and a shared word** | 306 ms |
| One word, with the tag in the low bits of the pointer | 392 ms |

The second is as quick, but moves things about for what's only sometimes smaller. The last is half the size and slower:
each use has to take the tag off first.

## Not done

- **Large variants** are passed to functions whole, where Rust passes a pointer to them. An enum with one variant of ten
  fields is ten words in every call. Not measured yet.
- **Smaller tags.** `Option<i32>` could be 8 bytes, and `Option<string>` could be one pointer, as in Rust. That would
  make arrays of them smaller.
