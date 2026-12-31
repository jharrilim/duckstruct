# Quicker optimized builds

Status: steps 1 and 2 are built (`rc.rs`, `tasks.rs`, `parts.rs` and `units.rs` in `crates/codegen/src/llvm/`). "Options"
has what the prototypes measured, and "as built" what came of them. So is
[step 3](#step-3-loading-and-checking-modules), in `modules.rs` (`crates/compile`) and `scope.rs` (`crates/tycheck`).
[Step 4](#step-4-quicker-dev-builds) is mostly for builds that aren't optimized, in the same files and `link.rs`.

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
2. **Then units, with a cache, for who asks: `--incremental`.** Units cost the program a little, and the goal is that none
   gets slower. So `ds compile` goes on optimizing the whole, and an incremental build goes in a folder of its own, so that it
   isn't shipped by mistake.
3. **No prebuilt library**, and no lower inlining limit.

## Step 1 as built

- `release_then` (`rc.rs`) puts what happens at the last reference in `{name}_last`, given the block's address. That's
  for strings, bytes, arrays, maps, tasks and channels. `drop_boxes` stays as it is: it's a loop.
- `ds_task_new`, `_await`, `_finish` and `_stop` are never inlined (`tasks.rs`).
- `parts.rs` cuts an optimized module into runs of functions, one part for each 10,000 instructions and 8 at most.
  A small one is cut too: up to 4 parts of 2,500. (That was added later: see [below](#smaller-parts).)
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

## Step 2 as built

`ds compile --incremental`, and `ds run` and `ds test` with `--release --incremental`. The code is `units.rs`, which
cuts the text of the module with what `pieces.rs` has for unoptimized builds.

1. What the program never uses is dropped. With fewer than 10,000 instructions left, it's optimized whole, as ever.
2. Functions that are only called get LLVM's `fastcc`, and LLVM works out the attributes of each from itself and what it calls.
   Nothing here depends on a function's callers, so a library's functions are the same in every program.
3. The text is cut into units:
   - **What's small (100 lines or fewer) is in no unit of its own.** Each unit has a copy of those it can come to call
     (`linkonce_odr`, in a comdat), and the linker keeps one of those that are left. The prototype had a unit for each of
     these too: 1,080 of the 1,375 functions of `vector-db`.
   - A large function of a library is a unit. So is each of the backend's own, and of an `impl`.
   - The large functions of one of the program's modules are one unit together.
   - `main`, the top level, the functions of the program's first file and the globals that change are the rest.
   - What's called from one place, in the program's own code, is in its caller's unit. What nothing in another unit
     names is `internal`.
4. A unit's object is kept in `<cache>/units` under a hash of its text, the names of its functions in the source, LLVM's
   version and the machine. Those that are missing are optimized and compiled, the largest first, a thread for each processor.
5. Each unit has a table of its functions for backtraces, made once it's optimized. The program's last object, made every
   time, has the table of those tables, and the end of the program's code.

**Looking up units needs no LLVM**: the prototype read the whole module again for each, 3 s of processor time in all. That,
and the copies, are why this is quicker than what the prototype promised.

| Building, 4 processors | Whole | Incremental, the first | After an edit | With a new route |
|---|--:|--:|--:|--:|
| `examples/vector-db` | 6.5 s | 3.7 s | 2.2 s | 2.3 s |
| `examples/api-server` | 3.4 s | 1.8 s | 1.0 s | 0.9 s |

(The middle of 3. The edits: a constant, a message, a number in `graph.ds`. With only a comment changed, nothing is compiled, and
`vector-db` takes 1.7 s.) A new route makes 21 of `vector-db`'s 257 units again, all small: `__dispatch` and the others with a
version for each set of handlers. So [erased handlers](#handlers-called-through-their-address) would gain next to nothing.
On one processor the first incremental build takes as long as a whole one, 9.8 s.

What the program pays, in instructions over the same built whole:

| | |
|---|--:|
| `vector-db`: a small request | 1.013 |
| `vector-db`: building the index and searching | 1.016 |
| `api-server`: a small request | 1.02 |

A unit no build has used for 30 days is removed, by a build that makes others, once a day at most. `vector-db`'s take 2.5 MB.

An incremental build is made whole where `parts.rs` would make one object (debug info isn't accepted with it): a sanitizer, a
library, and a program that links C libraries of its own.

### Smaller parts

At 10,000 instructions a part, a program that prints a [table](dataframe.md) or groups its rows was made whole, on one processor. Now it's as in the middle column:

| Building, on 4 processors | One for each 10,000 | Up to 4 of 2,500 | One for each 2,500 |
|---|--:|--:|--:|
| Printing a table | 0.53 s | 0.48 s | 0.48 s |
| Sorting it | 0.76 s | 0.63 s | 0.63 s |
| Grouping it | 0.92 s | 0.74 s | 0.74 s |
| The test of all that groups can do | 2.47 s | 2.49 s | 2.62 s |

It takes 2 to 6% more of the processors' time. More than 4 small parts are slower, as each reads the whole module, so past that it's 10,000 each as before, and `vector-db` takes what it did.

## Tests

- `programs_llvm_in_parts`: a few programs of `tests/programs` (all with `DS_ALL_PROGRAMS=1`) in parts of 50 instructions, so nearly all are in several,
  prints what it should, or fails with the same message and backtrace.
- `llvm_large_programs_are_made_in_parts`: a small program is made whole, and one in parts is the same bytes each time.
- `llvm_only_the_count_is_inlined_where_values_are_let_go`: `ds_drop_s_last` is called, and `ds_drop_s` isn't.
- `parts.rs`: how many parts there are, and what goes in each.
- The memory snapshot: every program makes as many allocations as before. Async functions' frames are other sizes.
- `programs_llvm_incremental`: the same programs in units, sharing a cache, prints what it should or fails
  with the same message. Its backtrace starts and ends with the same functions: those between depend on what's inlined.
- `units.rs`: what goes in each unit of a small module and how it's defined there, how metadata is numbered, which
  unit an edit changes, and which files are cleared.
- `an_incremental_build_goes_beside_the_release_one`: the flag, its folders, and what it can't be used with.
- `llvm_units_are_made_once`: a second build makes none, an edit one, and a small program is made whole.

## Found on the way

A program that bound a C function by a name one of its own functions gets when compiled (`f_fib__i32`) called its own, and
said nothing. It was meant to be an error, but that only worked where the program's function had been compiled first. Now it
is one either way.

The same program built with two cache folders wasn't the same bytes. The C runtimes were compiled from files with the number
of the process in their names, and an object has its source's name in it. Those names are always the same now.

## Steps

1. **Less code, and the object in parts.** Built.
2. **Units and their cache**, with `--incremental`. Built.
3. **Checking modules while the program is checked**, and two fixes to the checker: see
   [below](#step-3-loading-and-checking-modules). Built.
4. **Quicker dev builds**, and a smaller fix to the checker: see [below](#step-4-quicker-dev-builds). Built.

## Step 3: loading and checking modules

Status: built.

What was left of an incremental build of `vector-db` after an edit was mostly checking, 1.0 of 1.3 s inside the compiler:

| | Time |
|---|--:|
| Checking its 12 modules, each by itself, one after another | 0.63 s |
| Checking the program as a whole | 0.39 s |
| Code (nothing but a comment changed) | 0.28 s |
| Linking | 0.05 s |

A module is checked by itself for its own mistakes, linked with those it uses. The program is then linked with all of
them and checked again. Nothing of a module's own check is used after that but its warnings. `examples/api-server` is one
file, so it has none of this: it takes 0.1 s to load and check.

### What it spends the time on

Of the 7.7 billion instructions that `ds check` takes:

- **A third is making closures' scopes** (`Scope::flatten`). A closure gets every name it can see, in one table. It's made
  by laying each frame of the scope over the one before, name by name. Within calls within calls that's up to 40 frames,
  many with every name of the program, and it's done again for each closure.
- **10% is parsing the prelude**, 65 times: once for each program linked, and once more for each module linked that has an
  item of a name of the prelude's.
- **7% is looking for C's types** in every file, in two walks through all of its syntax. Few have any.

### Design

1. **Check the modules on other threads, while the program is checked.** (Now only those that the program's check has found
   something wrong with, after it: [modules-at-once.md](modules-at-once.md).) A module's own check needs only syntax and names, and
   gives only text: its warnings, or its mistakes. A syntax tree's green nodes can be shared between threads, and each thread
   makes its own tree from them. Loading only parses, then, and remembers what to check.
   - What's reported stays as it is: the first module with mistakes, in the order they're loaded, and nothing of the program
     then. Warnings are in that order too. A file that can't be read or parsed is told about after the mistakes of the modules
     loaded before it, as now.
   - The program is then checked also when one of its modules has mistakes, which never happened before, and what comes of it is
     dropped. With one token changed at random in a module of `vector-db`, 260 times, 65 had mistakes, and none of them made that
     check crash or hang.
   - With one processor, or where there are no threads (the playground's WebAssembly), they're checked in turn, before the program.
2. **Flatten what's under a called function's body once**, for all the closures made in it: its caller's frames and its closure's
   stay as they are while it's checked. That's not so where a name in them waits for a function that isn't defined yet, and
   then it's done as now. The same is laid over in the same order, so names keep theirs.
3. **Parse the prelude once** in a process, and look for C's types in one walk that makes no nodes.

### What it gives

`vector-db` with a comment changed, before and after. The middle of 4, in turns:

| | 4 processors | 2 | 1 |
|---|--:|--:|--:|
| `ds compile --incremental` | 1.45 s → 0.74 | 1.68 s → 1.18 | 1.56 s → 1.38 |
| `ds compile --dev`, as `ds run` builds it | 1.69 s → 1.08 | 1.67 s → 1.13 | 1.71 s → 1.37 |
| `ds check --json`, which editors run after each change | 1.17 s → 0.43 | | |

What each part gave the prototype (the middle of 2 or 3):

| | Loading and checking, 4 processors | The whole build, 4 processors | The whole build, 2 | The whole build, 1 |
|---|--:|--:|--:|--:|
| Before | 1.17 s | 1.60 s | 1.56 s | 1.43 s |
| 2 and 3 | 0.97 s | 1.39 s | 1.43 s | 1.18 s |
| 1, 2 and 3 | 0.40 s | 0.83 s | 1.13 s | 1.20 s |
| Not checking the modules by themselves at all | 0.39 s | 0.86 s | 0.70 s | 0.65 s |

It uses as much memory as before (357 MB). 495 files (`tests/programs`, the examples and benchmarks) have the same diagnostics, and
the 338 that were compared the same JavaScript.

### Not worth it

- **Remembering which modules had no mistakes**, in the cache. (For a program of a few modules. With 189, their checks were most of a
  build. They're hardly any of it since [modules-at-once.md](modules-at-once.md).) With 4 processors there's nothing left to gain, as the last row shows. It
  would gain up to half a second with one or two. But its key has to have all that a check depends on: the module's
  text, that of every module under it, the libraries in the manifest, and `ds` itself. It can be added later.
- **Another allocator.** A quarter of the instructions are `malloc` and `free`, but `mimalloc` made the build only 4% quicker with 4
  processors, and 11 to 18% with one or two. It'd be one more dependency.
- **Using a module's own check in the program's.** What a function's body means depends on the types it's called with
  ([modules.md](modules.md)), so most of it is checked again anyway.

### Tests

- `own_check_tests` in `modules.rs`: modules with mistakes, one that doesn't parse after one with mistakes, one that's missing, a mistake in a
  module of a module, and warnings. Each comes to the same with 0, 1, 2 and 5 other threads as checking one after another.
- In debug builds with `DS_CHECK_SCOPES=1`, `Scope::flatten` does it frame by frame too, and stops if any name differs, or the order
  they're in. `tests/tycheck.rs` sets it, as does `runt docker test --llvm --all` for every program. It's off otherwise, as it was most
  of what a debug build took to check a large program.
- `scope.rs`: a closure made after a function its scope names is defined, and one made in a function that's checked ahead of being
  reached. No program of `tests/programs` depends on either.

## Step 4: quicker dev builds

Status: built. Everything here is with 4 processors, after a change, with the C runtimes in the cache.

### Where the time went

| | `--dev` | `--incremental` | Optimized | `ds check --json` |
|---|--:|--:|--:|--:|
| `api-server` | 0.37 s | 0.31 s | 2.5 s | 0.09 s |
| `vector-db` | 0.80 s | 0.65 s | 4.3 s | 0.32 s |

An incremental build was quicker than a dev build, though it makes better code. What a dev build of `vector-db` did, in ms, with every
function in the cache:

| | Before | Prototype |
|---|--:|--:|
| Loading and checking | 311 | 307 |
| Lowering to MIR, checking it and building the module | 132 | 129 |
| LLVM's `default<O0>` over the whole module | 88 | 15 (only drops what's unused) |
| Printing the module and cutting it | 89 | 53 |
| Looking up the objects, and making the program's own | 63 | 24 |
| Linking | 100 | 48 |
| **All** | **784** | **577** |

### Design

1. **Cut dev builds as `--incremental` ones are** (`units.rs`), with `default<O0>` over each unit that isn't in the cache, not over the
   whole module first. A unit is one function here, and nothing is copied between them. The backtrace table, which was compiled every
   time, is then in parts too. The cache of functions dev builds had is gone ([function-cache.md](function-cache.md)): there's one way
   to cut a module and one cache, which removes what isn't used for 30 days.
2. **Link with one thread** (`-Wl,--threads=1`) where it's LLD. Starting threads costs it more than they give for programs this small.
   The program is the same, byte for byte:

   | | Objects | As many threads as it likes | 1 thread |
   |---|--:|--:|--:|
   | `vector-db`, `--dev` | 1,313 | 97 ms | 50 ms |
   | `api-server`, `--dev` | 751 | 71 ms | 43 ms |
   | `vector-db`, `--incremental` | 256 | 45 ms | 36 ms |
   | `vector-db`, optimized | 7 | 35 ms | 32 ms |

3. **Leave a name alone in `Frame::lay_over` if it means the same already.** Most do: a closure's names are mostly those of the
   scope it's called in. Each was taken out of seven tables and put back.

### What it gives

The middle of 9 to 11, in turns:

| | Before | After |
|---|--:|--:|
| `vector-db`, `--dev`, a comment changed | 775 ms | 560 ms |
| `vector-db`, `--dev`, a function changed | 772 ms | 572 ms |
| `vector-db`, `--dev`, no function in the cache (the middle of 4) | 1,021 ms | 931 ms |
| `api-server`, `--dev`, a comment changed | 362 ms | 274 ms |
| `vector-db`, `--incremental`, a comment changed | 632 ms | 588 ms |
| `api-server`, `--incremental`, a comment changed | 306 ms | 297 ms |
| `vector-db`, `ds check --json` | 317 ms | 290 ms |
| `api-server`, `ds check --json` | 84 ms | 84 ms |

The third part of the design is 9% fewer instructions for checking `vector-db`, and 20% fewer on its main thread. It does nothing for a
small program.

All 434 programs of `tests/programs` that say what they print do the same built for dev before and after, with the same errors and
backtraces. 495 files have the same diagnostics, and 338 of them the same JavaScript. So have 260 versions of `vector-db` with tokens changed
at random.

The `index.ll` a dev build writes is now as it was before LLVM's passes, as an incremental one's is: async functions aren't lowered in it yet.

One thing changes with the third part: a name left alone keeps its place in the order of names, which "did you mean" goes by when two are as near.
None of the mistakes above came out differently. In debug builds, `Scope::flatten` also lays every name over
again, and stops if any means something else.

### Not worth it

- **Running the second half of `default<O2>` in the parts the object is made in.** After inlining, LLVM's pipeline takes each function by
  itself, so that half could run on several threads, and no inlining would be lost. But it's the small half: 0.47 s of 3.2 for
  `vector-db`, and 0.27 of 2.0 for `api-server`. At best that's 0.35 s of 4.3, or 8%, and `ds` would have to
  have LLVM's pipeline written out, to be kept up with each version of LLVM. The other half is one walk up the calls, where each function
  needs those it calls finished.
- **Merging equal functions before optimizing** (`mergefunc`). `vector-db`'s module comes to 6% fewer lines, but LLVM's passes over
  it only take 2.75 s, from 2.84, and `api-server`'s 1.70 s, from 1.72. Which name a merged function has in a backtrace would have to be
  settled too.
- **Building `ds` with link-time optimization**, or with `mimalloc`, `jemalloc` or `tcmalloc`: 5% at best, which is within the noise.

So an optimized build only gets much quicker by optimizing less code, or by keeping what was optimized, which is what `--incremental` does.
