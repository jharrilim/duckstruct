# Quicker optimized builds

Status: step 1 is built (`rc.rs`, `tasks.rs` and `parts.rs` in `crates/codegen/src/llvm/`). Step 2 is prototyped, and waits
for a decision (see [Decisions](#decisions)).

## Goal

`ds compile` of a program that uses `http` takes far longer than it should: about 10 s for
[`examples/vector-db`](vector-db.md), where the same program in Rust takes 3.5 s once its dependencies are built.
**Make it much quicker, without making the compiled programs slower.**

## Where the time goes

`examples/vector-db`, on 4 virtual processors of a cloud machine (Intel Xeon, 2.10 GHz). The middle of 3 builds, but
for the smaller rows, which are typical ones:

| | Time |
|---|--:|
| Loading and checking the modules, each by itself | 0.7 to 1.0 s |
| Checking the program as a whole | 0.5 s |
| Lowering to MIR and writing LLVM IR | 0.2 s |
| **LLVM: optimizing** | **5.2 s** |
| Writing `index.ll` (10 MB) | 0.15 s |
| **LLVM: making the object file** | **3.3 s** |
| Linking, with the C runtimes already compiled (1.5 s more when they aren't) | 0.1 s |
| **All of it** | **10.3 s** |

So LLVM is over 80%, as thought. No single pass is to blame. In optimizing, the largest are InstCombine (20%), the
inliner (12%), jump threading, GVN and SimplifyCFG (7% each). In making the object, it's instruction selection (39%).
The time follows how much code there is.

And there's a lot, because **optimizing makes it nearly three times as large**: 62,000 lines of IR go in, and 173,000
come out. By where the functions are from:

| | Before | After |
|---|--:|--:|
| The backend's own helpers, and the prelude's | 28,000 | 54,000 |
| The program | 13,000 | 55,000 |
| `http` | 8,200 | 38,000 |
| `json` | 7,700 | 11,000 |
| `net`, `file`, `url`, `time`, ... | 5,000 | 15,000 |

"It's the HTTP library" is only part of it. The growth is our own small helpers, copied to wherever they're called.
Freeing a string (`ds_drop_s`) is inlined 670 times. So are the helpers for tasks, 536 times between them, and the ones
that free an array or a struct with everything in it.

## How much is the same between builds

A function's code is compared with all that it calls and could be inlined into it, since that's what decides the result.

| Built before | Built now | The same |
|---|---|--:|
| `vector-db` | with a comment added | 100% |
| | with a constant changed | 98% |
| | with a message changed | 97% |
| | with a route added | 89% |
| `vector-db` | `examples/api-server` | 60% |
| `http_basic` (a test, a small server) | `examples/api-server` | 44% |
| `http_basic` | `vector-db` | 27% |

(The first row compares the IR as we write it, and the others the pieces described under "Units".)

- **Edits change little**, even in a file everything uses.
- **Between programs, what has the same name has the same code**, without exception in `vector-db` and `api-server`.
  What differs is which versions there are. The server's largest functions (`__dispatch`, `__serve_connection`) have a
  version for each set of handler types, so a new route with a new kind of closure makes new versions of them.
- Only 28% of what goes into LLVM for `vector-db` is in all of six programs that use `http`.

Three things made identical code look different, and a key has to leave them out: the order functions have in the module,
the numbers of loops' metadata, and whether LLVM picked its own calling convention for a function, which depends on
what else is in the program. Messages with a file's path in them differ too, by where `ds` is run from.

## Options

| Option | Building `vector-db` | Speed of programs |
|---|--:|---|
| As it is | 10.3 s | |
| Less inlining everywhere (`-inline-threshold=45`) | LLVM's work cut by 40 to 50% | Up to 10% more instructions (`words`), 10% for the index |
| **Freeing and task helpers out of line** | 9.0 s | The same |
| **... and the object made in 4 parts at once** | **7.0 s** | The same |
| **... and optimized in units, 4 at once** | **5.7 s** | 3 to 4% more instructions for the server, 2% fewer for the index, up to 3% more by benchmark |
| ... with the units kept, after a small edit | **2.5 to 2.8 s** | |
| ... after adding a route | 4.3 s | |
| A prebuilt library | At best 28% less for LLVM to do | |

(Units were timed with 69 of them, and what they cost was counted with a unit for each function of the library. The smaller
ones keep more after a new route, 89% against 44%, so that build should come out quicker than this.)

The machine is noisy: an identical copy of a benchmark took from 0.87 to 1.32 times as long. So speed is counted in
instructions (`valgrind --tool=cachegrind`), which come out the same each time to within 1% (the server's with one connection, as with more they depend on timing).
That doesn't show what caches or branches do, so step 1 has to be timed on a quiet machine too.

### Less code

Lowering LLVM's inlining limit is the wrong tool, as it treats a loop's helper and a connection's clean-up alike. What
works is choosing:

- `ds_drop_*`: the check of the count stays inline, and what happens at the last reference (dropping what's inside, and
  freeing) goes to a function of its own, `ds_drop_*_last`, which is never inlined. It only needs the block's address.
- `ds_task_new`, `_await`, `_finish` and `_stop` are never inlined. Each goes with a wait for something.

| Instructions, over those now | |
|---|--:|
| The 21 benchmarks, on average | 1.000 |
| The one that loses most (`words`) | 1.008 |
| `vector-db`: building the index and searching | 0.970 |
| `vector-db`: the server, 300 `PUT`s and the searches | 0.99 |
| Size of the program's code | 0.79 |

201 programs of `tests/programs` were built with both this and the parts below, and do the same as before: the same
output, errors, exit status and backtraces (64 of them fail at run time).

Two that looked as good and aren't: never inlining a whole `ds_drop_*` (4% more for the index), and never inlining
allocation (21% more for `binary_trees`).

### Making the object in parts

Once the module is optimized, nothing goes between functions, so it can be cut anywhere. Each part is made by a thread
with an LLVM context of its own, from the same bitcode. It takes 1.1 s where it took 3.3, and the code is the same.

### Units

What `function-cache.md` says is so: optimized functions depend on each other through inlining. But only on what can be
inlined into them, and that can go with them. A **unit** is some functions with copies of the small functions they
call, directly or not (`available_externally`: LLVM may inline a copy, and makes no code for it). That's how LLVM's own
ThinLTO works. A unit can be optimized apart from the others, and kept under a hash of its text.

**Keying on the text covers whole-program facts.** Whether the program can cancel tasks, or counts atomically
([sharing.md](sharing.md)), is in the code of each function it changes and of the copies in its unit. There's nothing
to remember to add to a key.

What was found by trying:

- **A function called from one place has to go with its caller**, as LLVM always inlines those. Left apart,
  `map_update` runs 12% more instructions. Doing this for the library's functions as well would halve what's shared
  between programs, since who calls what depends on the program. So it's done for the program's own files only.
- **Constants passed between functions** are lost to units (9% more in `knapsack`). Working them out for the whole
  program first brings it back, but then library code depends on the program: 60% shared becomes 34%. (The server then
  runs 0 to 3% more instructions rather than 3 to 4%.)
- So **a small program is best compiled whole**, as now. It's quick already, and all of `bench/` is that small.
- Copies are optimized again in each unit: 10 to 12 s of processor time for `vector-db`, where the whole takes 7. On one
  processor a first build with units would be slower than without.

### A prebuilt library

It would hold the 28% that's in every program, need a build of its own for each combination of whole-program facts, and
be shipped with `ds`. A cache holds more after one build, and needs none of that. Not worth it.

### Handlers called through their address

Tried after step 1, for the cache. Natively a function value's kind says which function it is, so everything that holds a
server's routes had a version for each set of handlers. In the prototype `route`, `middleware` and `after` make what they're
given into an **erased** function (`Kind::Erased`): a pointer to a counted block with the address of its code, how to drop
what it captured, and that. All that take and give the same are one kind.

The same code between builds, going into LLVM, with copies of the small functions it calls:

| Built before | Built now | Before | Erased |
|---|---|--:|--:|
| `vector-db` | with a route added | 93.4% | 99.8% |
| `api-server` | with a route added | 83.9% | 98.2% |
| `http_basic` | `api-server` | 54% | 59% |
| `api-server` | `http_basic` | 70% | 78% |
| `vector-db` | `api-server` | 8.5% | 9.0% |

- **It's for edits to one program.** `vector-db` counts atomically since it searches on threads, and shares next to nothing
  with programs that don't, erased or not.
- **Without a cache it gains little**: 3 to 6% less processor time to build the examples, close to noise.
- **The indirect call costs nothing to speak of, but what's around it can.** Instructions for a whole small request, over those before:

  | | `api-server`, `/add` | `vector-db`, `/stats` |
  |---|--:|--:|
  | A task around each handler and around the server | 1.061 | 1.032 |
  | Around each handler only | 1.040 | 1.007 |
  | Around those that wait only | 1.007 | 1.007 |
  | The same, with all routes one kind whether they wait or not | 1.023 | 1.009 |

  Without the last, a program's first handler that waits, or doesn't, makes new versions again (94.2% for `vector-db`). Requests
  a second were the same for all of these, within noise.
- **An error loses its type** on the way out of `server.handler()`: it's one with the same message. Only a program that calls
  the handler itself, as tests do, can tell. A real one could keep the error erased instead.
- The prototype hides types from the checker (`__not_a_task`), which a real one shouldn't.

## Decisions

1. **First, less code and the object in parts.** Both are small, neither depends on a cache being warm, and programs
   come out the same or lighter. 10.3 s becomes 7.0.
2. **Then units, with a cache, for larger programs.** To be decided, as it isn't free: 3 to 4% more instructions in
   the server. Where they come from hasn't been looked into, and some can likely be won back. Most of a build after an edit is then our own checking. If any loss is too much, units
   can be for a profile of their own, with `release` staying whole.
3. **No prebuilt library**, and no lower inlining limit.

## Step 1 as built

- `release_then` (`rc.rs`) puts what happens at the last reference in `{name}_last`, given the block's address. That's
  for strings, bytes, arrays, maps, tasks and channels. `drop_boxes` stays as it is: it's a loop.
- `ds_task_new`, `_await`, `_finish` and `_stop` are never inlined (`tasks.rs`).
- `parts.rs` cuts an optimized module into runs of functions, one part for each 10,000 instructions and 8 at most.
  **How many depends on the module, never on the machine**, so that the same source gives the same program anywhere. Only
  how many are made at once depends on the processors.
- Functions and changing globals become `hidden` rather than `internal`, and constants `linkonce_odr hidden`, as in
  `pieces.rs`. The first part has the globals. The last is `index.o`, and has the function that marks where the program's
  code ends, so it's linked last. The others are beside it (`index.0.o`, ...), and removed once the program is linked.
- Made whole, as before: a program with debug info or a sanitizer, a library, one that isn't linked by `ds`, and **one that
  links C libraries of its own**. There a function called `open` is `f_open`, which a C library can have too, and the linker
  would now see both.

Parts of 10,000 instructions came out as quick as larger ones or quicker, on 4 processors. On one processor
`vector-db` still takes less time than before, 9.4 s rather than 10.8.

| Building | Before | Now |
|---|--:|--:|
| `examples/vector-db` | 10.8 s | 7.3 s |
| `examples/api-server` | 5.7 s | 4.0 s |
| `http_basic`, a small server | 4.3 s | 2.6 s |

(The middle of 3 or 4, in turns. The first build with a new `ds` takes 1 to 2.5 s more, once: it compiles the C runtimes and
checks the standard library.) And the programs, in instructions over those before:

| | |
|---|--:|
| The 21 benchmarks, on average | 1.000 |
| The one that loses most (`words`) | 1.008 |
| The same with threads, whose counts are atomic: six that count the most | 1.000 to 1.014 |
| `vector-db`: the index | 0.996 |
| `vector-db`: the server | 0.98 |
| Size of `vector-db`'s code | 0.83 |

In time, the seven benchmarks whose code changed most took 0.96 as long on average, and the server answered as many
searches a second, both within this machine's noise. (This is since [sharing.md](sharing.md)'s first two steps, which made
the index quicker by themselves. The tables above are from before those. With the example searching on several threads, as it
does now, it compiles in 8.0 s rather than 11.7, and answers as fast.)

## Tests

- `programs_llvm_in_parts`: every program of `tests/programs` in parts of 50 instructions, so nearly all are in several,
  prints what it should, or fails with the same message and backtrace.
- `llvm_large_programs_are_made_in_parts`: a small program is made whole, and one in parts is the same bytes each time.
- `llvm_only_the_count_is_inlined_where_values_are_let_go`: `ds_drop_s_last` is called, and `ds_drop_s` isn't.
- `parts.rs`: how many parts there are, and what goes in each.
- The memory snapshot: every program makes as many allocations as before. Async functions' frames are other sizes.
- For step 2: a table of what goes in each unit for a small module. An edit compiles only its own again. Two programs that
  differ only in whether they cancel tasks, or start threads, don't share what that changes.

## Found on the way

A program that bound a C function by a name one of its own functions gets when compiled (`f_fib__i32`) called its own, and
said nothing. It was meant to be an error, but that only worked where the program's function had been compiled first. Now it
is one either way.

## Steps

1. **Less code, and the object in parts.** Built.
2. **Units and their cache** (if decided): about 5.7 s the first time, and 2.5 to 2.8 after most edits. The prototype
   reads the whole module again for each unit, about 3 s of processor time that a real one wouldn't need. Before it
   ships: what size counts as small, and removing old entries, which `function-cache.md` still leaves undone.
3. **Loading modules**, 0.7 to 1.0 s: each of the program's own modules is checked by itself, and then again as part of the
   whole. After step 2 that's the largest part of a build after an edit, `ds run`'s too. It needs a look of its own.
