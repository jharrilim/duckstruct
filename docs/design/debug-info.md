# Debug info

Status: phases 1 (line tables), 2 (variables) and 3a (where a failure is) built. Issue #58.

## Goal

A native program can be followed in gdb, lldb and profilers by its own names, files and
lines: break at `src/shapes.ds:3`, step through it, and read `bt` as the source has it.

## Phases

1. **Line tables** (built): where each function and each piece of machine code is written.
2. **Variables** (built): parameters, locals and top-level variables by name, with types
   that describe each value as it's laid out in memory.
   - **2b, later:** readable printing through gdb's Python pretty-printers and lldb's
     formatters: arrays as `[1, 2, 3]`, only the member a union holds, a map's entries, a
     string with a NUL in it. That needs its own decision on how debuggers load the
     scripts, as gdb asks before it runs one it loads by itself.
3. **Runtime errors that say where.**
   - **3a** (built): a failure in the program's own code says where, in every native build:
     `index 5 is out of range: ...` then `  at src/main.ds:12:5`, as `assert` already did.
     See [Where a failure is](#where-a-failure-is).
   - **3b:** in a debug build, each `backtrace:` frame gets its file and line too, read
     from the binary's own line tables when it fails. A build without debug info keeps a
     list of names.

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

## Variables

1. **Lowering says where each name is bound.** MIR named only a few values, `let` wasn't
   among them, and one value can have several names (`let b = a`). So where a name comes
   into scope, the builder adds `Op::DebugBind(name, value)`: parameters, `let`s,
   destructuring, loop bindings, `match` bindings, `is` narrowing and captures. Lowering's
   made-up names (`__ds_destructure0`) are left out.
   - **It reads nothing as far as other passes are concerned**: no operands, no result.
     Reference counting, drop placement and the removal of unread constants are the same
     with debug info as without, and a bind of a value that was removed is skipped.
   - **It's made only with `debug = "full"`**, so other builds' MIR is unchanged.
2. **Each variable has a stack slot**, made in the function's entry block the first time
   its name is bound, and declared to debuggers (`#dbg_declare`). Each bind stores the
   value there. This is what clang does at `-O0`, and it works at both levels: at `-O2`
   LLVM turns the slots into value records, keeping what it can. Value records on SSA
   values (`#dbg_value`) were the other choice, but an unoptimized build loses them for
   values that are LLVM structs, as arrays and Duckstruct structs are.
   - **One variable for each name and kind in a function.** A name given again shows the
     newest value; one given again as another kind is a variable of its own.
   - **A slot is a copy.** Setting a variable in the debugger changes the slot, which
     nothing reads.
   - **Stores have no location**, as clang's stores of parameters don't. LLVM puts a
     breakpoint at a function after its first instructions without a location, so it
     stops after the parameters are stored. The tidying pass now gives a location only to
     calls without one, which LLVM requires.
   - **Across an `await`**, a slot only written before it isn't kept in the coroutine's
     frame. After each `Await` and `Suspend`, each slot is loaded and stored back, which
     keeps it there.
3. **Top-level `let`s are globals**, described as global variables. A global nothing reads
   (each use was folded) is dropped, with debug info or without: debug info describes the
   program, and doesn't change what it runs. A debugger then has no such variable, as it
   has none for a C variable the compiler took out.
   Its linkage name is its name, as gdb looks up a C global by its linkage name.
4. **Types are C-shaped**, laid out with the target machine's data layout:
   - `number` and the number types are base types, `boolean` is DWARF's boolean.
   - A string is `string`, a `char *` to its NUL-terminated text, which every debugger
     prints. `bytes` is an `unsigned char *`.
   - A struct is a struct of its name, made unique (instances of a generic struct share
     it), with its fields at their offsets. A closure is the struct of its captures.
   - An array is `{data, length}`: `*xs.data@xs.length` shows its elements.
   - A union is `{tag, ...}` with a field for each member, named for it (`Some`, `number`).
   - A box is a pointer to its value. One met again inside itself is a pointer to its
     struct declared by name, which debuggers resolve to the definition.
   - A map, task or channel is a pointer to a struct declared by its name (`Map<string,
     number>`): what's in it is the C runtime's.

## Where a failure is

A failure (`Terminator::Fail`) holds the place of the code it was lowered for, which
`FunctionBuilder::fail` takes from the builder's current place. So places are worked out in
every build, not only in debug builds: the checker notes them anyway, and lowering needs
them for this. Only DWARF is left to debug builds.

The emitter gives `ds_fail` the place as a static string: `  at `, then the file's label as
the compiler's messages give it (the path the program was built from, or a module's), line
and column. `ds_fail` writes it after the message, before the backtrace. Checks in a function
that fail with the same message share one call to `ds_fail`, so that each costs only a
branch; that call takes the place of the check that went to it through a phi. A message
joined from numbers (`ds_fail_<parts>`) passes it on. Nothing else changes in what the
program runs.

- **Only the program's own files.** A failure inside the standard library or the prelude
  has no `at` line: the line there isn't where the bug is. Its messages name the function
  the program called, and phase 3b adds the program's call to the backtrace.
- **No `at` for an `assert`**, whose message has one already (from `here()`), nor for a `?`
  at the top level: that's the program's own error, which says what went wrong.
- **JavaScript prints only the message**, as before. The program tests' `.err` files are
  shared by both backends, so the `at` line goes in the native `.backtrace`.
- **The function cache** keys a function by its text, which now has the place of each
  failure in it. A function that can fail is compiled again when its lines move, which
  touching the code above it does.

## Decisions

1. **Off by default, on with `--debug` (`"full"`) or a profile's `debug = "lines"` or
   `"full"`.** The
   [function cache](function-cache.md) cuts the IR text into functions, and a module with
   debug metadata can't be cut that way, as its functions share it. So a debug build
   compiles everything every time. On by default, it would make every dev build slower.
   The setting is part of the build fingerprint, so switching it never reuses the other
   build.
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

The program tests' `.backtrace` files have each failure's `at` line, including one inside a
module (`module_failure`), and `tests/cli_test.rs` has a native test's.

`tests/cli_debug.rs` builds a two-file project that uses `json` and `time`, with a closure
and an async function, and checks:
- its IR names functions and files as above;
- `llvm-dwarfdump --verify` passes, where it's installed;
- gdb stops at a line in a module and its backtrace has files and lines, where gdb is
  installed;
- gdb shows parameters (at a function's first line too), locals, top-level variables, a
  struct with a string in it, an array's elements, and an async function's local after it
  waited, and has no top-level variable whose uses were all folded, where gdb is installed;
- its IR describes variables and their types, and no made-up names;
- a profile can ask for lines or full debug info, a lines-only build has no variables, and
  a build without it has none.

`DS_PROGRAMS_DEBUG=1` builds every program in `tests/programs` with full debug info, in
`programs_llvm` (optimized) and `programs_llvm_dev`: each prints what it prints without it.
Only the memory snapshot's sizes change (async functions' frames are larger), with every program still letting go of all it
allocated.

By hand, lldb stops at `shapes.ds:3` and shows the column, stepping into `json::parse`
shows `index-sources/std/json.ds`, and `frame variable` and `p input` show the same values
gdb does. In a release build gdb shows what LLVM kept, and `<optimized out>` for the rest.
