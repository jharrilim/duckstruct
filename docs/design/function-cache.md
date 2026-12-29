# A cache of compiled functions

Status: built, for unoptimized builds (`ds run`, `ds test`, `ds compile --dev`). The code is
`crates/codegen/src/llvm/units.rs`, which optimized builds share with `--incremental`, over what
`pieces.rs` has for cutting a module's text. See step 4 of [optimized-builds.md](optimized-builds.md) for
what that gave over the cache of its own this had before.

## Goal

A build doesn't compile again a function it has compiled before, in this program or
another. Most of what a program using `http` or `net` links is the standard library's,
the same from one build to the next.

## Why per function, and not per module

A module can't be compiled once and linked in: a program is linked before it's checked,
only what it reaches is kept, and each function is compiled once per combination of
argument kinds (see [modules.md](modules.md), [reachable-modules.md](reachable-modules.md)).
Which versions of `http`'s functions exist depends on the program. A version, though,
is the same wherever it turns up, and its name says what it is (`names.rs`).

## Where the time is

An unoptimized build of a small `http` server, about 1.3 s: checking 0.55 s, machine code
0.38 s, linking 0.2 s, the rest under 0.1 s each. For `tests/programs/http_client.ds`,
about 2.8 s: checking 0.76 s, machine code 1.27 s. The cache takes away the machine code
of everything but the program's own top level: those builds come to about 1.0 s and 1.8 s.

## Design

1. The module is built, checked, and rid of what nothing uses. `index.ll` is written from it, before
   LLVM's passes.
2. Its text is cut into units: one for each function, with the types and constants it names and
   declarations of what else it uses, and attribute groups written out (their numbers depend on the rest
   of the module). `main`, the top level and the globals that change are one more, the rest.
3. A unit's object file is kept under a hash of its text, of what backtraces call its functions, of LLVM's
   version and of the target machine, in `<cache>/units`. One that isn't there is compiled, several at a time:
   LLVM's `default<O0>` runs over it (it lowers coroutines, whose parts stay in their function's unit), and a table
   of its functions is added for backtraces.
4. The program's own object, made every time, only has the table of those tables, and the function that marks where
   the program's code ends (`backtrace.rs`). It's linked last.

Constants a function names (string literals) are in each piece that names them, as
`linkonce_odr`, so the linker keeps one and their addresses are the same everywhere.
Functions and the globals in the rest are no longer the module's own (`internal`,
`private`), since other objects name them.

Nothing here is right for an optimized build, where LLVM inlines functions into each
other: the code of one depends on the others.

Text that `pieces.rs` doesn't know (a `personality`) gives no units, and the module is then compiled
whole, as it is with debug info, whose metadata functions share.

## Who gets it

A `Compiler` that reuses builds (`reusing_builds`, as the `ds` command does), building for
the dev profile, a program it links. The key doesn't hold the `ds` that built the piece:
a unit's text decides its code, so the cache outlives a rebuild of `ds`. `format` in
`units.rs` is changed when how units are compiled changes.

## Tests

- `pieces.rs`: what a small module is cut into. `units.rs`: which functions are in which unit.
- `llvm_functions_are_compiled_once` (codegen): a second build writes no object, and a
  changed function only its own.
- `programs_llvm_dev` (`tests/programs.rs`): a few programs of `tests/programs` (all with `DS_ALL_PROGRAMS=1`) built
  this way, sharing one cache, prints what its `.out` says.

## Left to do

- Checking is now the larger part of a build. (Before that, a program's module is built whole every time.)
- `<cache>/functions`, which builds before step 4 filled, isn't used or removed. It can be deleted.
