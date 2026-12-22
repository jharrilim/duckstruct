# Calling C: foreign functions, libraries, and the unsafe boundary

Status: phases 1 and 2 done. Built: `extern "c" { }` blocks of functions taking numbers,
booleans, strings, `bytes` and number arrays, and giving numbers, booleans, strings and
`Option<string>`; `type`s held as checked handles, with `take` and `taken()`; `out`
parameters; `Ptr` read in `unsafe` with `text()`, `text(n)` and `bytes(n)`; and programs'
own `opaque struct`s; and `[libraries]`, linked when a file names them (see
site/src/content/docs/docs/calling-c.md). Phase 2 added C-layout `struct`s in an `extern`
block, given by pointer and filled through `out`; `Buffer<T>`; and `read`, `write` and
`offset` on a `Ptr` (#162). Phase 3a added callbacks: a Duckstruct function given as an
`extern f(...)`, with `context` for its captures and `keep` for one C holds on to (#17).
Phase 3b added calling through C function pointers: `type Name = f(...)` in an `extern`
block, called with `call` in `unsafe` (#24), which with `dlsym` loads a library while
running (#48). Phase 3c showed a C library's event loop and the task scheduler sharing a
thread, with a task pumping the loop (#19). Phase 4a added being called from C: `export f`
in a project with `kind = "library"`, built as a shared library with its header (#26).
Phase 4b added Duckstruct values C holds (`export type`), and `out` parameters of exports.
Phase 4c added exports from a library's modules, and 4d `bytes` across an export. Then C
could call a library from any thread, and a library could let go through its own
functions (`take`), to stand behind a C interface someone else wrote.

Covers issues #14 (`extern` and linking), #15 (`unsafe`) and #16 (the types at the
boundary), and lays out #17 (callbacks), #24 (function pointers), #48 (loading a library
while running) and #26 (being called from C) as later phases. Natively only.

## Goal

A program can't call a C library. The only functions not written in Duckstruct are the
standard library's own, implemented by C runtimes the compiler carries (`net.c`,
`sqlite.c`). Programs need GUI toolkits (Qt, through a C shim: #19), embedded databases
with a C API (MooFile: #25), inference runtimes, graphics, audio.

Duckstruct's promise is that the worst a bug does is stop the program with a message: no
leaks, no null, no memory used after it's freed. One C call can break all of that. So FFI
has to make the places it can happen few and easy to find, and check what can be
checked while the program runs.

```duckstruct nocheck
// moofile.ds: a module of the program's own, the only place MooFile is called.
use json::{ Json }

extern "c" from "moofile" {
  type Collection
  f moofile_open(path: string, config: string, err: out Option<Ptr<u8>>): Option<Collection>
  f moofile_insert(c: Collection, doc: string, err: out Option<Ptr<u8>>): Option<Ptr<u8>>
  f moofile_close(take c: Collection, err: out Option<Ptr<u8>>): i32
  f moofile_free_string(s: Ptr<u8>)
}

pub struct MooError { message: string }
impl Error for MooError { f message(self) = self.message }

// A string MooFile made and the caller frees.
f taken(p: Ptr<u8>): string = {
  let text = unsafe { p.text() }
  moofile_free_string(p)
  text
}

f failure(err: Option<Ptr<u8>>): MooError = match err {
  Option::Some { value } => MooError { message: taken(value) },
  Option::None => MooError { message: "failed without saying why" },
}

pub opaque struct Moo { c: Collection }

pub f open(path: string): Result<Moo, MooError> = {
  let (c, err) = moofile_open(path, "{}")
  match c {
    Option::Some { value } => Result::Ok { value: Moo { c: value } },
    Option::None => Result::Err { error: failure(err) },
  }
}

impl Moo {
  // `with let m = open(path)? { ... }` calls this however the block ends.
  // Closing again does nothing, as `with let` expects of a `close()`.
  f close(self): Result<i32, MooError> = if self.c.taken() { Result::Ok { value: 0 } } else {
    let (code, err) = moofile_close(self.c)
    if code == 0 { Result::Ok { value: 0 } } else { Result::Err { error: failure(err) } }
  }
}
```

```toml
[libraries.moofile]
lib = "moofile"
search = ["vendor/lib"]
```

## What you'd write

| | What it does |
|---|---|
| `extern "c" from "name" { ... }` | declares functions and types of the library `[libraries.name]` describes |
| `extern "c" { ... }` | declares functions of libc and libm, which every native program links |
| `f name(params): T` (in an `extern` block) | a C function, callable only in the module that declares it |
| `type Name` (in an `extern` block) | a foreign pointer type (`Name*`), held as a checked handle |
| `p: out T` | an out-parameter: left out of the call, and returned after the result |
| `p: take T` | a handle the function frees or closes: no copy of it works after the call |
| `h.taken()` | whether a handle has been taken, so a `close()` can do nothing the second time |
| `Ptr<T>` | an address, never null, that only `unsafe` code reads through |
| `unsafe { ... }` | an expression in which raw memory can be read: `p.text()`, `p.bytes(n)` |
| `[libraries.name]` in `duckstruct.toml` | where a library is found, or how it's built |

## Decisions

### 1. The module is the boundary, and `unsafe` is only for raw memory

A function declared in an `extern` block can be called only inside the module that declares
it, and can't be `pub`. Programs use the module's own functions, which wrap the foreign ones
safely. This is what the standard library already does: a module's leaves are visible
only inside its own source, and `file` or `net` hand out safe functions over them. So
`grep extern` lists every module that's a boundary.

A call to a foreign function needs no `unsafe { }`. Rust needs one at each call, because what
a caller passes (raw pointers) can break the callee. Here a caller passes values copied or
borrowed for the call (decision 3) and checked handles (decision 5), so marking calls would
mostly be noise, and confining them to the module already shows where they are.

`unsafe { ... }` is needed only where Duckstruct code itself reads raw memory: reading a
string or bytes through a `Ptr`, and, in later phases, reading or writing a C struct through
one or calling a function pointer. So `grep unsafe` finds every one of those.

There's no `unsafe f` and no effect for the checker to pass along calls: a function with an
`unsafe` block in it is safe to call, which is what its author promises by writing it.

The other way, Rust's, makes every foreign call need `unsafe { }`. It's stricter at the call,
and noisier in every binding, and adds nothing once handles are checked.

### 2. The declarations

```duckstruct nocheck
extern "c" from "qt" {
  type Window
  f qt_window_new(title: string, width: i32, height: i32): Window
  f qt_window_show(w: Window)
  f qt_run(): i32
}
```

- `"c"` is the calling convention, the platform's C one. It's the only one, and the C++ way
  is through a shim with `extern "C"` functions, since C++ has no ABI to call (a mangled
  name won't link). The docs say so, because calling a C++ function is the first thing tried.
- `from "name"` names a library `duckstruct.toml` describes (decision 7). Without it, the
  block is libc and libm.
- A function's name is its C symbol. When that's a Duckstruct keyword, or would clash,
  `f c_select(...): i32 = "select"` names the symbol.
- Variadic functions (`printf`) can't be declared.
- `type`, `out`, `take` and `from` are keywords only where these places need them, as
  `opaque` is before `struct`, so programs using them as names keep working.
- Native only: a program with an `extern` block compiled to JavaScript gets the same error a
  native-only module does.

### 3. The types at the boundary

| Duckstruct | C |
|---|---|
| `i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32`, `u64` | `int8_t` ... `uint64_t` |
| `f32`, `f64` | `float`, `double` |
| `boolean` | `bool` |
| `string` (in) | `const char *`, NUL-terminated |
| `bytes`, `[i32]` and other arrays of numbers (in) | `const uint8_t *`, `const int32_t *`, ...: their elements |
| `string` (returned) | `const char *`, copied |
| `Option<string>` (returned) | `const char *` that may be NULL |
| `Option<string>` (given) | `const char *`: NULL for `None`, else a copy freed after the call |
| `Name` (a `type`) | `Name *`, as a checked handle (decision 5) |
| `Option<Name>` | `Name *` that may be NULL |
| `Ptr<T>`, `Option<Ptr<T>>` | `T *`, and one that may be NULL |
| nothing written | `void` |

- **Only 64-bit targets.** `size_t` is `u64`. There are no `int` or `long` aliases, since
  `long` is 32 bits on Windows and 64 elsewhere: a declaration writes the width. `f16` and
  `bf16` aren't allowed.
- **What goes in is borrowed for the call.** A string's characters are already followed by
  a NUL (`memory-management.md`), and an array's elements are packed at their width, so
  nothing is copied. C must not keep the pointer or write through it. A string holding a NUL
  of its own reads as shorter in C; a function that takes a length should be given
  `s.to_bytes().length()`.
- **What comes back is copied** into a Duckstruct value, so C keeps its memory. A `string`
  must be valid UTF-8, and a NULL or invalid UTF-8 for one declared `string` stops the
  program with a message naming the function. `Option<string>` makes NULL `None`.
- **Memory C hands over**, which the caller must free (MooFile's `char *` results), is a
  `Ptr<u8>`: the binding copies it with `unsafe { p.text() }` and frees it with the library's
  own function.
- **`Ptr` is never null.** A C pointer that may be NULL is `Option<Ptr<T>>`, so nothing can
  read through NULL without matching it first.

### 4. Out-parameters come back with the result

Duckstruct values have no addresses, so a C function that writes through a pointer it's given
(`char **err_out`, `OrtSession **out`) can't be handed a variable. A parameter marked `out`
is left out of the call instead. The compiler gives C a slot set to zero, and returns what's
in it after the call, after the function's result:

```duckstruct nocheck
f moofile_open(path: string, config: string, err: out Option<Ptr<u8>>): Option<Collection>

let (c, err) = moofile_open(path, "{}")   // (result, outs...)
```

- With several, they come back in order: `(result, a, b)`.
- For a function returning nothing, the outs alone: one is the value, several a tuple.
- An `out` can be a number, a `boolean`, a handle (`Option<Name>`), an `Option<Ptr<T>>` or an
  `Option<string>` (copied, C keeps it).

That covers the error strings in every MooFile call and the handles ONNX Runtime's functions
give, which are most of the out-parameters C APIs have. A buffer C fills is a `Buffer` (phase 2).

### 5. Foreign handles are checked

A `type` in an `extern` block is a pointer C gives and takes back (`MooFileCollection *`). Its
values aren't pointers in Duckstruct: each is an index into a table the program's runtime
keeps, as `file`'s and `net`'s handles are indexes into their runtimes' tables.

- A pointer C returns as a handle is put in the table. Passed back to C, it's looked up.
- A parameter marked `take` (on the function that frees or closes it) takes it out of the
  table. Every copy of that handle stops working.
- Using a handle that's been taken stops the program with a message: "`Collection` used
  after `moofile_close` took it". So freeing twice, and using after freeing, are a message,
  not corrupted memory.
- `h.taken()` says whether it has been, so a `close()` can do nothing when called again, as
  `with let` expects (`cancelling.md`: closing what's closed does nothing).
- Each index has a generation, so an old one never matches a handle made later in its slot.
- The table is locked, so handles can be used on threads.

So what Rust leaves to `unsafe`, this checks while the program runs, at the cost of a lookup
on each call, which is small next to the call. What isn't checked: C freeing a handle by
itself (a child widget dying with its parent) when the declarations don't say so.

A program may declare an `opaque struct` of its own (today only the standard library may),
so a binding's wrapper can't be made outside its module, and its `close()` works with
`with let`.

### 6. A foreign call blocks everything

Tasks take turns on one thread (`async.md`), and a foreign call can't be paused. While one
runs, every task waits, as for any computation. The docs point to `thread(...)`, which is
for this (`threads.md` names a slow C library). Foreign calls are allowed on threads: what
they're given is copied or borrowed as on the main thread, and handles are locked. Whether
the library itself can be called from several threads is the binding author's to know.

### 7. Libraries in `duckstruct.toml`, one table each

```toml
# Found on the system: -lmoofile, looked for in vendor/lib too
[libraries.moofile]
lib = "moofile"
search = ["vendor/lib"]

# Found by pkg-config: its compiler and linker flags
[libraries.qt]
pkg-config = "Qt6Widgets"

# Built from sources, the language by extension (.c, .cpp, .cc, .m)
[libraries.qtshim]
sources = ["shim/qt.cpp"]
include = ["shim"]
defines = ["QT_NO_DEBUG"]
uses = ["qt"]

# Prebuilt archives or objects
[libraries.foo]
objects = ["vendor/libfoo.a"]

# Different on each system
[libraries.gl.linux]
lib = "GL"

[libraries.gl.macos]
framework = "OpenGL"
```

- **A library is linked only when it's used:** when a module whose `extern` block names it is
  part of the program, as the standard library's C runtimes are now. A dependency wrapping
  five libraries doesn't make every program link five.
- **`uses`** gives a library's sources another library's compiler flags (the shim includes
  Qt's headers), and links them in that order.
- **Settings are the library's own.** `include` and `defines` apply to its sources only.
- **Sources are compiled** with the compiler, flags and cache the C runtimes use (`link.rs`),
  so they're rebuilt only when they change. C++ sources need a C++ compiler, and link the
  C++ standard library.
- **Mistakes name the library.** An `extern` block naming a library the manifest doesn't
  have is a compile error. A library that isn't found, a `pkg-config` that doesn't know the
  package, and a failed link are `error:` lines naming it, never a panic.
- **Dependencies' libraries come with them**, their paths relative to the dependency's
  folder. Two packages describing a library of the same name differently is an error.
- **`ds run`, `ds test` and `ds compile`** link the same way.
- **A lone `.ds` file**, with no manifest, can use `extern "c" { }` for libc and libm.

## Phases

1. **Functions and libraries.** Decisions 1 to 7: `extern` blocks, the types of decision 3,
   `out`, `take` and handles, `Ptr` with `text()`, `text(n)` and `bytes(n)` in `unsafe`,
   programs' `opaque struct`s, and `[libraries]`.
   - One typed C call in MIR, replacing nothing yet: the standard library's leaves keep
     their own way.
   - The acceptance test is a binding shaped like MooFile's (#25), against a small C library
     in the tests: handles, out-parameters, strings C owns and the caller frees, errors, and
     a handle used after it's closed.
2. **C structs and buffers (#162).** Built as follows.
   - A `struct` in an `extern` block: C's field order, alignment and padding, and fixed-size
     arrays of numbers (`name: [u8; 256]`). In Duckstruct it's an ordinary struct, private
     to its module; only crossing lays it out as C's. A `string` field is an error (C
     doesn't say who frees it): it's an `Option<Ptr<u8>>`.
   - It crosses by pointer, without `unsafe`: a parameter is copied into memory C borrows
     for the call, and an `out` is zeroed memory that comes back as the value. Passing one
     by value needs each target's calling-convention rules, which LLVM leaves to the front
     end, so it waits (see Later).
   - `Buffer<T>`: memory the program owns, shared and counted like `bytes`, given to C as
     `T *`. Made with `Buffer::filled(value, count)`, since `T` is told by a value; read
     and written with bounds-checked `get`, `set`, `to_array` and `to_bytes`.
   - `p.read()`, `p.write(v)` and `p.offset(n)`, in `unsafe`, for a `Ptr` to a number, a
     `boolean`, such a struct or a `Ptr`. A `Ptr<T>`'s kind in the native backend carries
     `T`'s, so a generic body given one is lowered for what it's to.
   - Unions, bitfields, packed structs and C keeping a buffer after the call wait.
3. **Function pointers.**
   - C calling Duckstruct (#17), built in 3a. A parameter typed `extern f(...)` takes a
     Duckstruct function. Natively, each function value given as each signature gets a
     trampoline: a C-ABI function that checks it may be called, converts what C gives it the
     way a C function's result is converted, calls the function, and converts its result
     the way an argument is.
     - It runs synchronously: one that awaits doesn't fit the parameter's type.
     - A function that captures nothing is its address alone. One that captures needs a
       `context`, declared where C has it in the C function's parameters and the
       callback's: Duckstruct gives a box of the captures there, and the trampoline reads
       them back. Without one, a capturing function is a compile error naming what it
       captured (from the native backend, which knows a closure's captures).
     - It's lent for the call: a thread-local count of the calls lending callbacks says
       whether C may call one, so C calling it after, or on another thread, stops the
       program with a message. `keep` keeps the box (counted once more) until the program
       ends, released then with the memory report on, and lets it be called on a thread
       that gave C one to keep.
   - Calling through a function pointer, and through tables of them (ONNX Runtime: #24),
     built in 3b. `type Name = f(params): R` in an `extern` block declares a pointer's
     type with a C function's signature (`out` and `take` too). It lowers to an opaque
     struct of its `address`, which no code makes (only C gives one), and a `call` method
     whose body is the C call through `self`. So everything a `Ptr` crosses as, it does:
     NULL coming back stops the program or is `Option::None`, and in a C struct it's an
     address. `call` needs `unsafe`, counted as a raw read.
   - Loading a library while running (`dlopen`: #48) needs nothing more: `dlopen`,
     `dlsym` and `dlclose` are C functions, declared with a `type` for the library and a
     `dlsym` for each signature looked up (`= "dlsym"`). A cross-platform module over
     them can come later.
   - A GUI's event loop and the task scheduler waiting together (Qt: #19), done in 3c
     with no change to the scheduler. A task pumps the toolkit (a `processEvents`-style
     call, then `sleep` for a frame). Each `sleep` is a timer the scheduler's wait is
     bounded by, so while the program awaits the network, the toolkit is pumped at least
     once a frame. Its listeners are callbacks, which can send on a channel a task
     awaits. A blocking `exec()`-style loop runs callbacks but no tasks until it returns;
     the docs say which to choose. Waiting on the toolkit's own file descriptor with the
     network's, so an idle program sleeps until an event comes rather than waking each
     frame, can come later if polling costs too much.
4. **Being called from C (#26).**
   - **4a, built:** `export f name(params): R` at a file's top level declares a C function
     named `name` (unmangled). Its parameters are what C gives, with the rules of a
     callback's (`Text`, `OptionalText`, `Struct` by pointer, ...), and it gives a number,
     a `boolean`, a `Ptr`, nothing, or a string C frees (`strdup`; `Option<string>` may be
     NULL). The HIR keeps a table of exports beside the function; the backend makes each a
     C-ABI wrapper (as a callback's trampoline is) that makes C's values Duckstruct's,
     calls the function, and gives C its result. One that awaits (`: Task<T>`, C getting
     the `T`) runs the scheduler until its task is done (`AwaitBlocking`, as `sync` does).
   - `[target] kind = "library"` builds `lib<name>.so` (`.dylib`) and `<name>.h`. All C
     is compiled `-fPIC`; the link is `-shared`, with a version script (an exported
     symbols list on macOS) so that only the exports are global: the runtime's `ds_*`
     functions stay the library's own, and two Duckstruct libraries (or a program and a
     library) can share a process. `main` is renamed `ds_library_load` and put in
     `.init_array` (`__mod_init_func`): the top level runs at load, and refuses to await.
     Thread-locals use the local-dynamic model, which a `dlopen`ed library needs.
   - The header declares each export, after the C structs (from their layout), `type`s
     (incomplete structs) and function pointer `typedef`s it uses.
   - A runtime error in an export ends the process, as in a program: nothing unwinds into
     C. C may call from any thread: see "Exports from threads", below.
   - Exports were the entry file's in 4a and 4b (4c lifted that). `ds run` refuses a
     library.
   - **4b, built:** `export type c_name = Struct` (a struct of its own file, once). C
     sees `typedef struct c_name c_name;` and `void c_name_free(c_name *)`. A handle is
     the address of a box of the value (3a's box for kept captures): giving one is
     `MakeBox`, then `HandOver`, which counts it once more for C; taking one reads the
     value out of the box (`CallbackContext`), borrowed; `c_name_free` is `ReleaseHandle`,
     counting it once less (NULL does nothing). The box's kind is one for the type
     (`kind_from_ty` of the struct), values coerced into it, so what's given and taken
     back agree. NULL for a plain one C gives stops the program; `Option<Struct>` is NULL
     for `None` both ways.
   - `out` parameters of exports: `name: out T` parses in any function's parameters, and
     is refused but in an `export f`. The HIR drops them from the function's own
     parameters and makes its declared result `(R, outs...)` (or the one `out` alone, with
     no result; inside `Task` when it awaits), so the checker checks the body against
     that. The wrapper takes a pointer for each, reads the tuple's elements (switching on
     a union of tuple shapes), and writes each `out` through C's pointer unless it's NULL
     (`CStore`). An `out` is anything a result can be, handles included; a string is a
     copy C frees.
   - A library built with the memory report reports as it's unloaded
     (`ds_library_unload` in `.fini_array`), not at the end of its top level, which
     would have let go of the globals its exports use. That's how the tests check that C
     freeing each handle leaves nothing (Valgrind can't: the runtime's pool holds them).
   - **4c, built:** exports from the project's modules. Every `export f` and
     `export type` in a module the library loads is part of its C interface.
     - Linking renames a module's items (`Store` is `store/db/Store`), so a file's
       exports are lowered once its renamer exists (`lower_pending_exports`): a handle's
       type is looked up as it's linked, so a type exported by one file is a handle in
       another's exports. Exported types are stored by their linked names; an export
       records its module, which the backend finds its function by.
     - Exports are roots of both prunings (`prune::reached` before lowering, and
       `keep_reached`), as are exported types' structs: C calls what nothing in
       Duckstruct may.
     - What's wrong in one file is that file's own check's. Names clashing across files
       (an export, or a type's `_free`) are a syntactic check of the linked program's
       files, `ffi::export`, at the entry file's when it's one of them, else at the
       `use` of the module, naming each place.
     - The header lists the entry file's exports, then each module's in the order
       they're linked, under `/* From src/store/db.ds. */`. C structs and function
       pointer types a module's exports use are declared from that module.
     - A `use` is always at a file's top level, so there's no module only tests load,
       which the design had left out.
   - **4d, built:** `bytes` (and `Option<bytes>`) as an export's parameter, result or
     `out`: a pointer and a `size_t` length, copied each way.
     - A parameter `data` is `const uint8_t *data, size_t data_len`, copied into new bytes
       (`ds_ffi_export_bytes`). NULL with a length of 0 is no bytes; with any other, the
       program stops naming the parameter. NULL is `None` for an `Option`.
     - The result is a `uint8_t *` to a `malloc`ed copy (`ds_ffi_export_copy`, never NULL),
       with its length written through a last parameter, `size_t *result_len`; an `out` is
       `uint8_t **data, size_t *data_len`. NULL for a length's pointer leaves it unwritten.
     - `ExportSig::c_params` lays the pairs out; the wrapper splits C's parameters by them.
       A length named as another parameter is `ffi::declaration`.
     - Not yet: `Buffer<T>` or arrays of numbers in exports, text with a length, and
       bytes given to or by callbacks.
   - **Exports from threads, built:** C may call a library's exports from any thread, at
     once. Counts aren't atomic ([threads.md](threads.md)), and the scheduler, `net.c`'s
     state and the library's globals are the process's, so one thread at a time runs the
     library's code.
     - Each export and each `_free`, in a library, calls `ds_library_enter` first and
       `ds_library_leave` last (`ffi.c`), after every drop the ownership pass put in. It's
       one process-wide mutex, made recursive on first use (`pthread_once`): an export can
       call C, which calls back into another export on the same thread. Taking and
       giving it up orders one thread's changes to counts before the next thread's reads.
     - What's each thread's own needs nothing: the allocator's free lists are per thread,
       and a block freed on another thread joins that thread's lists, as with `thread`.
       A C thread that ends takes its lists' memory with it; nothing the memory report
       counts.
     - The lock is held through the C calls an export makes. Giving it up around them,
       as Python's does, would let other threads in while one is in C, but then whatever
       the call was given must stay as it was, which nothing yet makes sure of.
     - A program's exports take no lock: C can't load a program.
     - Tested by 8 C threads making and freeing handles, reading a global string and
       bumping a counter in a `Buffer`, with a callback calling back in. Without the lock,
       hundreds of bumps were lost each run and Helgrind reported races; with it, none.
   - **`take` in exports, built:** so a library can stand behind a C interface someone
     else wrote (MooFile's, #25), with its own names for letting go.
     - `name: take T` parses where `out` does, and is refused but in an export
       (`ffi::declaration`). `T` is an exported type, or `string`, or an `Option` of
       either.
     - A taken handle is borrowed from its box for the call (`CallbackContext`), then its
       reference released (`ReleaseHandle`), unless it's NULL. A taken string is copied
       in as any is, then the `char *` freed (`ds_ffi_free`): the library's strings are
       `malloc`ed copies.
     - An exported type an export takes gets no `_free`: `freed_types` leaves it out of
       the functions lowered, the symbols exported and the header. An export may then
       have the `_free` name; the per-file and cross-file name checks know which types are
       taken (`taken_types`, by the name written).
     - The header declares a taken handle `T *` and a taken string `char *`, not `const`,
       and its notes name the function C lets go with (`letting_go_of`,
       `string_taker`).
     - Tested by a library with MooFile's seven functions: it exports exactly those, and
       a C program compiled against MooFile's own header runs against it, leaving
       nothing live (a cursor not let go of shows).

### `Option<string>` given to C, built

Checked against MooFile's real C interface, bound from Duckstruct out of the repo: every
function fit, except that `moofile_open`'s `config_json` and `moofile_find_ex`'s
`options_json` may be NULL for the defaults, and an `Option<string>` couldn't be given.

- `c_type` gives `OptionalText` for an `Option<string>` both ways.
- Going in, `None` is NULL and `Some` is a `strdup` of the text, freed with `ds_ffi_free`
  once the call returns. A copy, so the text needn't outlive the `Option` it was read from
  while C has it, and freeing it is the same whichever case was given.
- Tested on `dlopen` in `ffi_libc.ds`: NULL opens the program itself, a path that isn't
  there gives NULL back, and an `Option` only known when it runs.

## Tests

- Checker tests for each rule: a foreign function called outside its module or made
  `pub`, a `Ptr` read outside `unsafe`, `out` and `take` on types they don't fit, a block
  naming a library the manifest doesn't have, and an `extern` block compiled to JavaScript.
- Programs on libc: `strlen`, `getenv` (`Option<string>`), `dlopen` (`Option<string>`
  given), numbers of each width.
- A project in the tests with its own C library and `[libraries]` table, run natively:
  - the MooFile-shaped binding: open, insert, find, close;
  - an error string through an `out`, copied and freed;
  - a handle used after it's taken, and taken twice: each stops with its message;
  - a `NULL` for a `string`, and text that isn't UTF-8.
- Linking: a library that isn't found, a `pkg-config` package that doesn't exist, and a
  source that doesn't compile, each an `error:` naming the library.
- The memory report: borrowed values are dropped after the call, and copies are counted.

## Later

- Passing C structs by value.
- Unions, bitfields and packed structs; C keeping a `Buffer` after the call returns.
- Other calling conventions (`stdcall` on 32-bit Windows isn't needed while only 64-bit
  targets are).
- Generating declarations from a C header.
