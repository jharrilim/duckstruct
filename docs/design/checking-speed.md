# Quicker type checking

Status: built. Numbers are for `vector-db` and `api-server` (`examples/`), on 4 processors unless
it says otherwise.

## Where the time goes

Checking is half of a dev build of `vector-db`. A call is checked by checking the body of its function again with what it's given
(`check_called_body`), and the calls in that the same way. What a check found is kept, and stands for a later call if everything
it can depend on is the same (`inference/repeats.rs`). Of the 246 ms that checking the program itself took with one processor, about 205
went to bodies checked for calls:

| Why the body was checked | Bodies | Typed expressions made | Time |
|---|--:|--:|--:|
| The first call of the function | 800 | 19,064 | 36 ms |
| Called with new types | 97 | 2,409 | 4 ms |
| **The same types, but another value or expression** | 1,365 | 29,631 | 63 ms |
| **The same key, but what was kept didn't fit** | 318 | 30,225 | 66 ms |
| **The same key, but nothing was kept** | 131 | 4,934 | 27 ms |
| Versions for number types | 193 | 5,338 | 10 ms |

(3,329 more were answered by what was kept.) So three quarters of the work is checking again what was checked before.

## Design

1. **Keep a check that didn't unroll a loop.** A statement works out loops over known elements one by one until it has checked 4,096 bodies
   (`MAX_UNROLLED_BODIES`). After that nothing with such a loop was kept, so the bodies around it were checked at each call: 234 of the 318
   above. But the count only goes up within a statement. A check that refused a loop notes how far past its start that was, and stands
   for any call from which it would be refused too.
2. **A parameter stands for itself where its type says it all.** A parameter is bound to the caller's *expression*, so two calls that give
   an `i32` can differ. If a parameter is annotated, its type is plain data (`is_plain`), and the argument's is exactly that, with no value known and
   nothing more it may hold (`held.rs`), the body is checked with the parameter itself, as it is now for an argument whose type isn't known.
   All those calls then share one check.
3. **Only what's from outside a body keeps it from being kept.** Calling a method the checker finds by following a variable's name counted as
   something that can't be repeated, even for a variable the body made. It only needs to for one that was there before.
4. **Report calling what can't be called where it's written.** `f g(x: i32) = x(1)` is an error only once something calls `g`, as it's the caller's
   expression that's looked at. With 2 it would be missed there too, so the parameter's own type says it, in the definition's check.

It's in `repeats.rs`, `methods.rs` and `inference.rs`.

## What it gives

In turns with `ds` from before, the middle of 10. A build is one after a comment changed:

| | Before | After |
|---|--:|--:|
| `vector-db`, `ds check --json` | 330 ms | 248 ms |
| `vector-db`, `--dev` | 699 ms | 578 ms |
| `vector-db`, `--incremental` | 709 ms | 627 ms |
| `api-server`, `ds check --json` | 106 ms | 96 ms |
| `api-server`, `--dev` | 342 ms | 334 ms |
| `api-server`, `--incremental` | 375 ms | 374 ms |
| `vector-db`, `ds check --json`, one processor (the middle of 6) | 869 ms | 700 ms |

Checking `vector-db`'s own program makes 71,000 typed expressions, from 115,000. A program gains more the more its functions call each other, with
annotated parameters.

What was checked, against `ds` from before:

- 437 programs of `tests/programs`, `vector-db` and `api-server` come to the same LLVM IR, byte for byte, and the same messages. (2 more
  programs don't build in that way with either.)
- 500 files have the same diagnostics, and the same JavaScript.
- Of 520 versions of `vector-db` with tokens changed at random, 519 have the same diagnostics. The other calls a `u64` parameter, which is now reported
  in the module that does so (4), rather than in the first that uses it.

## Not worth it

- **Checking callees first.** A function that calls one defined further down is checked with a look ahead (`call_ahead`), which is 31% of the
  instructions, counting what's under it. In the prototype, checking the functions between two other statements in the order they call each other took
  `vector-db` from 145 ms to about 130. But it changed the JavaScript or the diagnostics of 200 of the 495 files, and
  the diagnostics of 4 of 260 with mistakes, as more is known of what's called.
- **Keeping checks that look ahead** until the function is defined. With 1 to 3 it changed nothing: 70,768 typed expressions, from 70,953.

## Left to look into

- **Number versions** (`number_version`) are only read by the JavaScript backend, though they also find functions that call themselves with a new
  type each time, and some results. A native build could do without most. About 5,300 typed expressions.
- **A known value that the body doesn't use** still has it checked again: about 5,000 typed expressions. A check could note
  which values it looked at.
- **A `let` in a body with the name of something in its caller** goes by a hidden name, so what's found for one caller doesn't fit another:
  about 5,000.

# Scopes and memory

Status: findings and a prototype, not built. Before is with the design above.

Checking `vector-db` takes 4,334 million instructions. Flattening scopes (`Scope::flatten`) was 12.8% of them, and allocating and freeing memory about
27%.

## Flattening scopes

A closure has a flattened copy of the scope it was made in. The tables share what they have, so copying one is cheap, but laying the caller's frames and
the closure's over each other goes through every name both have, hundreds in a large program, nearly all of which mean the same already.

1. **Sort only the names that change.** Each table was put in the order its names were given in, before finding out that nearly all could be left
   alone. Now those are left out first (`Names::iter_if`).
2. **Look up whose a name is when it's asked.** Each closure had a map of every name it can see, for whether it's from the body it was made in
   (`own_names`). It's asked about a few of them, so it can keep the body's frames and look in those.
3. **Leave out two lookups for each name.** In a flattened frame, a name is only in one of `defs`, `args` and `captured`.

Together they take 6.5% off `vector-db`'s instructions, and 3.1% off `api-server`'s. Flattening is 6.5% after. A debug build still compares each scope with
one flattened frame by frame.

**Not worth it: flattening only when a function is called.** Of 4,190 scopes put off, 1,846 were flattened after all, and those are the ones that take long: 0.1%.

## Another allocator

`ds` uses the C library's. With mimalloc as the Rust code's (`#[global_allocator]` in `src/main.rs`, which only `ds` has), it takes 0.2 MB more on disk.
It's MIT licensed, and built from C, as SQLite is. Compiled programs don't have it. Having it do LLVM's memory too (`override`) gained nothing more.

### One of our own

Two were tried, each about 60 lines, with a 1 MB chunk for each thread. One only goes up and never frees anything up to 64 KB. The other
puts what's freed, up to 1 KB, in a list for its size (each 16 bytes) and gives it out again. The C library does the rest. All with the changes to scopes,
medians in turns:

| | C library | mimalloc | Only up | With lists |
|---|--:|--:|--:|--:|
| `vector-db`, `ds check --json` | 342 ms | 294 ms | 331 ms | 299 ms |
| `vector-db`, `--dev` | 688 ms | 593 ms | 659 ms | 578 ms |
| `api-server`, `ds check --json` | 98 ms | 90 ms | 103 ms | 84 ms |
| `api-server`, `--dev` | 323 ms | 296 ms | 328 ms | 290 ms |
| `vector-db`, `ds check --json`, one processor | 763 ms | 645 ms | 800 ms | 694 ms |
| `vector-db`, `ds check --json`, most memory | 154 MB | 193 MB | 666 MB | 174 MB |

Never freeing gains little, probably as each new block is memory the processor hasn't touched yet. With lists it's as quick as mimalloc, within what the times
move by, and takes less memory. But what a thread had in its lists is lost when it ends, which would have to be handed on for `ds repl`, and it's unsafe code to look after.

## What they give

Medians in turns, each with a cache of its own:

| | Now | Scopes | Scopes and mimalloc |
|---|--:|--:|--:|
| `vector-db`, `ds check --json` | 351 ms | 346 ms | 281 ms |
| `vector-db`, `--dev` | 685 ms | 682 ms | 578 ms |
| `api-server`, `ds check --json` | 103 ms | 97 ms | 90 ms |
| `api-server`, `--dev` | 375 ms | 382 ms | 338 ms |
| `vector-db`, `ds check --json`, one processor | 746 ms | 700 ms | 565 ms |
| `vector-db`, `--dev`, one processor | 1,067 ms | 993 ms | 882 ms |
| `vector-db`, `ds check --json`, most memory | 173 MB | 161 MB | 206 MB |
| `api-server`, `ds check --json`, most memory | 68 MB | 68 MB | 85 MB |

Four processors unless it says so, 12 rounds (6 with one). The times move by 5% or more from run to run, so what the scopes give shows only with one processor
and in the instructions.

With both, the native code of 439 test programs is the same byte for byte, 504 files have the same diagnostics and JavaScript, and 520
versions of `vector-db` with tokens changed at random the same diagnostics. The suites haven't run with mimalloc, and it's only been built on Linux.
