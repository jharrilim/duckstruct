# A cache of compiled functions

Status: prototype, for unoptimized builds (`ds run`, `ds test`, `ds compile --dev`). The
code is `crates/codegen/src/llvm/pieces.rs`.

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

1. The module is built and LLVM's `default<O0>` pipeline runs over it whole, as before
   (it lowers coroutines). `index.ll` is written from it, unchanged.
2. Its text is cut into pieces (`pieces::cut`): one for each function, with the types and
   constants it names and declarations of what else it uses, and attribute groups written
   out (their numbers depend on the rest of the module).
3. A piece's object file is kept under a hash of its text, LLVM's version and the target
   machine, in `<cache>/functions`. One that isn't there is compiled, several at a time.
4. What can only be in one object is in the rest, compiled every time into the program's
   own object: globals that change, the backtrace table, `main` and the top level.
5. The link takes the functions' objects in the module's order, then the rest, whose last
   function marks where the program's code ends (`backtrace.rs`).

Constants a function names (string literals) are in each piece that names them, as
`linkonce_odr`, so the linker keeps one and their addresses are the same everywhere.
Functions and the globals in the rest are no longer the module's own (`internal`,
`private`), since other objects name them.

Nothing here is right for an optimized build, where LLVM inlines functions into each
other: the code of one depends on the others.

`pieces::cut` gives nothing for text it doesn't know (metadata, a `personality`), and the
module is then compiled whole, as before.

## Who gets it

A `Compiler` that reuses builds (`reusing_builds`, as the `ds` command does), building for
the dev profile, a program it links. The key doesn't hold the `ds` that built the piece:
a piece's text decides its code, so the cache outlives a rebuild of `ds`. `FORMAT` in
`pieces.rs` is changed when how pieces are cut or compiled changes.

## Tests

- `pieces.rs`: what a small module is cut into.
- `llvm_functions_are_compiled_once` (codegen): a second build writes no object, and a
  changed function only its own.
- `programs_llvm_dev` (`tests/programs.rs`): every program of `tests/programs` built
  this way, sharing one cache, prints what its `.out` says.

## Left to do

- Nothing is ever removed from `<cache>/functions`. The 311 programs of `tests/programs`
  leave about 7 MB there; an edited function of the program's own adds an object each time.
- The program's own top level is compiled every time, and so is checking: now the larger
  part of a build.
- Optimized builds have a cache of their own, for `--incremental`: see [optimized-builds.md](optimized-builds.md). That
  one removes what isn't used.
