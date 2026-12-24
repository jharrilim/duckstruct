# Debug info

Status: phases 1 (line tables), 2 (variables, with 2b, printing values: #183) and 3 (runtime errors that say where) built. Issue #58.

## Goal

A native program can be followed in gdb, lldb and profilers by its own names, files and
lines: break at `src/shapes.ds:3`, step through it, and read `bt` as the source has it.

## Phases

1. **Line tables** (built): where each function and each piece of machine code is written.
2. **Variables** (built): parameters, locals and top-level variables by name, with types
   that describe each value as it's laid out in memory.
   - **2b** (built, #183): values shown as `print` writes them, through gdb's Python
     pretty-printers and lldb's summaries, and `ds debug`. See
     [Printing values](#printing-values).
3. **Runtime errors that say where.**
   - **3a** (built): a failure in the program's own code says where, in every native build:
     `index 5 is out of range: ...` then `  at src/main.ds:12:5`, as `assert` already did.
     See [Where a failure is](#where-a-failure-is).
   - **3b** (built): in a debug build, each `backtrace:` frame says where it was, and the
     functions inlined into a frame get frames of their own, read from the program's own
     DWARF when it fails. A build without debug info keeps a list of names. See
     [Frames with places](#frames-with-places).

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
   - A struct is a struct named as `print` writes its kind (`Color::Rgb`, `{}` for one
     without a name, `()` for a tuple), with `#2`, `#3` after a name given again (instances
     of a generic struct share it), and its fields at their offsets, listed in the order
     they're declared. A closure is the struct of its captures, named `f(_, _)` for its
     parameters.
   - An array is `{data, length}`: `*xs.data@xs.length` shows its elements.
   - A union is `{tag, ...}` with a field for each member, named for it (`Some`, `number`), all at
     the same place after the tag ([enum-layout.md](enum-layout.md)): only the one `tag` says is there.
   - A box is a pointer to its value. One met again inside itself is a pointer to its
     struct declared by name, which debuggers resolve to the definition.
   - A map is a pointer to its table (`Map<string, number> block`): how many keys it
     has, how many buckets and which one's value isn't held just now, then each bucket's key
     and value, as `map.c` lays them out. Which are used, and in what order, is after those:
     `core.py` reads that for the printers.
   - A task or channel is a pointer to a struct declared by its name (`Task<number>`):
     what's in it is the C runtime's.

## Printing values

Debuggers show the types above as C's: an array as `{data, length}`, a union as every
member. Two scripts make them show values as `print` writes them (`[1, 2, 3]`, `Option::Some
{ value: 3 }`), from `codegen/src/llvm/debug/printers/`:

- **One core, written once**, `core.py`, which writes a value from what the types above
  say: it goes by their names (`string`, `[...]`, `a | b` with a `tag`, `Map<...> block`)
  and reads the headers before strings and maps for their lengths. Each debugger's part
  (`gdb.py`, `lldb.py`) says how to look at a value: its type, its fields, its memory. The
  two are joined into one file for each.
- **The same for every program**: what differs between programs is in their types, so
  nothing is generated per program. What the types lacked was added to them instead:
  written names, fields in declared order and maps' entries. They describe the program,
  and change nothing it runs.
- **Written beside a build with variables** (`debug = "full"`): `<program>-gdb.py`, which gdb
  loads with the program from a folder it trusts (`auto-load safe-path`), and
  `duckstruct_lldb.py`, which lldb loads when told (`command script import`), as it loads
  nothing by itself.
- **`ds debug`** builds with debug info into the run folder `ds run` uses and starts the
  debugger, trusting gdb's script (`-iex add-auto-load-safe-path`) or importing lldb's. It
  starts lldb on macOS and gdb elsewhere, whichever is on the `PATH`, unless asked for one.
- **Where a value can't be read** (freed, optimized out, not a Duckstruct value after all),
  the script gives up on it and the debugger shows it as it's laid out.
- **Strings' control characters are escaped**, where `print` writes them as they are: a
  NUL or an escape sequence would otherwise be lost or change the terminal.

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
  the program called, and with debug info the backtrace has the program's call.
- **No `at` for an `assert`**, whose message has one already (from `here()`), nor for a `?`
  at the top level: that's the program's own error, which says what went wrong.
- **JavaScript prints only the message**, as before. The program tests' `.err` files are
  shared by both backends, so the `at` line goes in the native `.backtrace`.
- **The function cache** keys a function by its text, which now has the place of each
  failure in it. A function that can fail is compiled again when its lines move, which
  touching the code above it does.

## Frames with places

In a debug build, `ds_backtrace` reads the program's own DWARF as it fails (`backtrace.c`,
`dwarf_*`), on Linux:

1. **The sections** from `/proc/self/exe`: `.debug_info`, `.debug_abbrev`, `.debug_line`,
   `.debug_str`, `.debug_ranges`. Only Duckstruct's compile unit is read: the one whose
   producer is `duckstruct`, in DWARF 4. The C runtime's (DWARF 5) is skipped: its
   functions aren't named in backtraces anyway. Where the program was loaded comes from
   `dl_iterate_phdr`.
2. **The spans of code** of each function and inlined call (`DW_TAG_subprogram`,
   `DW_TAG_inlined_subroutine`), with how deep each is in the tree, once. The spans a
   return address is in, outermost first, are the function whose frame it is and the
   calls inlined into it, innermost last.
3. **Each frame's place** is where it called the next one in: the line table's row for the
   innermost, and for the others, the call site the inlined call below records
   (`DW_AT_call_file`, `_line`, `_column`).
4. **Names** come from `ds_debug_names`, a table the program carries in debug builds: each
   function's name in the debug info, with its name in backtraces. `ds_frames` still names
   the frame's own function. **Files** come from `ds_debug_files`: each file's path as the
   line table spells it, with what to call it, the compiler's label for the program's own
   files and the path under `index-sources/` for the standard library's.

What it prints:
- **The first frame has no place**: it's where the program failed, which the `at` line
  says. Line 0 (code of no one line, like a shared stop) gives no place either.
- **A recursion is folded only where the name and the place repeat**, so the innermost call
  of one, from another line, takes a line of its own.
- **A test's body inlined into the runner** is the top of the test, as its own frame is.
- **Anything unexpected** (no such section, a form it doesn't know, a compressed section, a
  read past the end) leaves names only. Every read is bounds-checked.

Debug info still doesn't change what the program runs: the reader runs only once it has
failed, and only in a debug build (the tables are empty without one). macOS keeps names
only: there, DWARF stays in the object files unless `dsymutil` collects it.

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

`tests/cli_debug.rs` prints a variable of each kind (a map, arrays, a string with a NUL,
a struct, an enum, `Option`, bytes, an empty array and map, a tuple, a struct without a
name, a set, a closure, a recursive struct, a boolean, a task) through gdb with its
script loaded by itself and through lldb, where each is installed, and checks that each is
as `print` writes it. It checks that `ds debug` starts each with its script, and that a
build with lines only has no scripts.

With `DS_PROGRAMS_DEBUG=1`, each program's backtrace may only gain places and inlined
frames over its `.backtrace` (`same_frames`). `tests/cli_debug.rs` checks a debug build's
backtrace through a module, a recursion, a closure and an async function, in an optimized
and a dev build, and a debug test's.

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
