# Debug info

Status: phase 1 (line tables) built. Issue #58.

## Goal

A native program can be followed in gdb, lldb and profilers by its own names, files and
lines: break at `src/shapes.ds:3`, step through it, and read `bt` as the source has it.

## Phases

1. **Line tables** (built): where each function and each piece of machine code is written.
2. **Variables**: locals and parameters by name, with their values shown through their
   runtime layouts (strings, arrays, structs, reference counts). This needs a design of its
   own for showing reference-counted values.
3. **Runtime errors that say where**: an index out of range at `src/main.ds:12:5`, as
   `assert` already does. Duckstruct's own `backtrace:` stays a list of names until then:
   giving it lines means reading the line tables while the program runs, or keeping a table
   of its own.

## How a place gets from the source to the object file

Positions were lost on the way to the native backend: the typed HIR kept no link back to
the HIR, and MIR instructions had no location. Each layer now carries one.

1. **The checker** notes, for each typed expression, the HIR expression it was checked from
   (`TypedDatabase::note_source`, in `infer_expr`). The first one wins: the checker makes
   some expressions again from others. `TyCheck::written_at` turns that into a file (the
   program's own, a linked module, or the prelude) and a span.
2. **Lowering** keeps a current place in the `FunctionBuilder`. `Lowerer::expr` sets it to
   the place of the expression being lowered and puts the outer one back after, so each
   instruction gets the innermost expression it's part of. An instruction made where no
   expression is (reference counting, inserted after lowering) has none, and is at the
   place before it. A function version's place is its body's.
3. **Files** are numbered as they're met (`debug::Files`), with a line index for each, so a
   place is found without reading its file from the start. Line and column count from 1,
   the column in characters, as in the compiler's messages and `here()`.
4. **Emitting** gives each function a `DISubprogram` and sets the builder's location before
   each instruction's code. A location in another file than its function's (an inlined part
   of the prelude) is scoped by a lexical block in that file.
5. **Tidying** (`Emitting::tidy`), once the module is built: the runtime's helpers are made
   with the same builder, mid-function, while it still has a location, and some code is
   emitted where no instruction is (a coroutine's set-up). LLVM rejects a call that can be
   inlined without a location in a function with debug info, and a location in a function
   that isn't its scope's. So a function without debug info loses every location, and in
   one with it, an instruction without one takes the one before it, or the function's own.

## Decisions

1. **Off by default, on with `--debug` or a profile's `debug = "lines"`.** The
   [function cache](function-cache.md) cuts the IR text into functions, and a module with
   debug metadata can't be cut that way, as its functions share it. So a debug build
   compiles everything every time. On by default, it would make every dev build slower.
   `"lines"` leaves room for `"full"` (phase 2). The setting is part of the build
   fingerprint, so switching it never reuses the other build.
2. **The standard library's sources are written out.** Its modules (`std::json`) and the
   prelude have no file on disk: a debug build writes them beside it, as
   `index-sources/std/json.ds` and `index-sources/prelude.ds`, rewriting a file only when its
   text changed. The program's own files and modules keep their paths, made absolute.
3. **Functions go by their source names**, `twice`, and `shapes::area` for a module's
   (written `shapes/area` in backtraces). A name with a space (`a closure`, a test's body)
   is none a debugger can be given, so those keep their LLVM names, as do `main` and
   `ds_top`.
4. **No linkage names.** For a C compile unit, gdb shows a function's linkage name in
   place of its name: `f_later` rather than `later`. Versions of one function share its
   name; their addresses tell them apart.
5. **Full emission, DWARF 4.**
   - Line-tables-only emission describes only the functions that are inlined somewhere,
     so in a dev build the others went by their LLVM names. Full emission adds nothing else
     while there are no variables or types to describe.
   - DWARF 5 adds a name index (`.debug_names`), which gdb ignores with a warning each time
     it loads the program. Clang doesn't emit one on Linux either.
6. **The language is C.** DWARF has no code for Duckstruct, and C is the one every
   debugger knows. Nothing yet depends on how the debugger reads expressions.
7. **The C runtime is built with `-g` too**, and cached apart from the runtime without it
   (its flags are part of its key). Its source is kept beside its object, since the object
   names it.

## Checks

`tests/cli_debug.rs` builds a two-file project that uses `json` and `time`, with a closure
and an async function, and checks:
- its IR names functions and files as above;
- `llvm-dwarfdump --verify` passes, where it's installed;
- gdb stops at a line in a module and its backtrace has files and lines, where gdb is
  installed;
- a profile can turn debug info on, and a build without it has none.

By hand, lldb stops at `shapes.ds:3` and shows the column, and stepping into `json::parse`
shows `index-sources/std/json.ds`.
