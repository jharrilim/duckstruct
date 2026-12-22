---
title: Calling C
description: Declaring C functions in an extern block, the types that cross into C and back, linking a project's C libraries, building a library C calls, and what stops a program at the boundary.
---

A native program can call functions from the C library, and from any other C library its
project [describes](#libraries). Declare them in an `extern "c"` block at the top of a file,
then call them like any other function:

```duckstruct
extern "c" {
  f strlen(s: string): u64
  f getenv(name: string): Option<string>
}

print(strlen("duckstruct")) // 10
print(getenv("HOME"))       // Option::Some { value: "/home/duck" }
```

C functions need a native build. Compiling a program that has an `extern` block to
JavaScript is the error `ffi::native_only`, because a browser can't call C. That includes a
program that uses a module of its own with one.

## Declaring a function

Each function in the block is written as a Duckstruct function with no body. Every parameter
has a type, and the result's type comes after `:`; a function without one gives nothing
back. The function's name is the C symbol it calls. To call it by another name, write the
symbol after `=`:

```duckstruct
extern "c" {
  // C's `abs`, called `c_abs` here.
  f c_abs(n: i32): i32 = "abs"
  f srand(seed: u32)
}

print(c_abs(-42)) // 42
```

The only calling convention is `"c"`. Functions that take a variable number of arguments,
such as `printf`, can't be declared.

A C function belongs to the module that declares it, as everything in an `extern` block
does. It can't be `pub`, so another module reaches it only through a function of its
module that calls it. That module is where the care goes: its own functions can check what
goes in, and decide what a C function's results mean, before anything else sees them.

```duckstruct
extern "c" {
  f strlen(s: string): u64
}

// How many bytes `s` takes in UTF-8.
pub f byte_size(s: string): u64 = strlen(s)
```

A file can't declare the same C function twice, or define a function with the same name as
one it declares.

## Types at the boundary

| Duckstruct | C | Direction |
|---|---|---|
| `i8`, `i16`, `i32`, `i64` | `int8_t` to `int64_t` | both |
| `u8`, `u16`, `u32`, `u64` | `uint8_t` to `uint64_t` (`u64` for `size_t`) | both |
| `f32`, `f64` | `float`, `double` | both |
| `boolean` | `bool` | both |
| `string` | `const char *`, borrowed for the call | in |
| `Option<string>` | `const char *` that's NULL for `None`, a copy for the call | in |
| `string` | `const char *`, copied | back |
| `Option<string>` | `const char *` that may be NULL | back |
| `bytes` | `const uint8_t *` to the bytes, borrowed for the call | in |
| `[i32]` (any number type) | `const int32_t *` to the elements, borrowed for the call | in |
| `Name`, a `type` of the block | `Name *`, as a checked handle | both |
| `Option<Name>` | `Name *` that may be NULL | both |
| `Ptr<T>` | `T *`, never NULL | both |
| `Option<Ptr<T>>` | `T *` that may be NULL | both |
| `Name`, a `struct` of the block | `const struct name *` to a copy, borrowed for the call | in |
| `Buffer<T>` | `T *` to the buffer's memory, borrowed for the call | in |
| a function, for `extern f(...)` | a C function pointer, C's [while the call runs](#callbacks) | in |
| `Name`, a [function pointer type](#function-pointers) of the block | a C function pointer, never NULL | both |
| `Option<Name>` of one | a C function pointer that may be NULL | both |

A `number` has no width in C, so it can't cross: write the C type's width. Neither can `f16`
or `bf16`. A literal argument takes the parameter's type, as it would in any call.

Arguments are only read. A string's characters already end with a NUL, so C gets them
without a copy. An `Option<string>` is for a function that takes NULL as well, such as
`dlopen` or a library's optional settings: `None` is NULL, and `Some` gives C a copy of the
text, freed once the call returns. An array or `bytes` gives C a pointer to its first element, and not its
length: pass that as another argument. Nothing C is given may be kept after the call
returns.

A `string` that C gives back is copied, so C keeps what it gave. Copying it stops the
program when:

- it's NULL. Declare the result `Option<string>` when the function can give NULL, and NULL
  is `Option::None`.
- it isn't UTF-8, as every Duckstruct string is.

```duckstruct
extern "c" {
  f getenv(name: string): Option<string>
}

let editor = match getenv("EDITOR") {
  Option::Some { value } => value,
  Option::None => "vi",
}
print(editor)
```

## Handles

A C library that keeps something for you, such as an open file or a database, gives a
pointer to it and takes that pointer back in its other functions. Declare its type with
`type` in the block, and its values are handles:

```duckstruct
extern "c" {
  type CFile
  f tmpfile(): Option<CFile>
  f fputs(text: string, file: CFile): i32
  f fclose(file: take CFile): i32
}
```

A handle isn't the pointer. It's a number in a table the program keeps, which is looked up
each time the handle goes back to C. `take` marks the function that frees or closes it, and
that call takes the handle out of the table. Every copy of it then stops working: giving it
to C again stops the program, rather than freeing C's memory twice or using memory that's
been freed:

```text
a `CFile` given to `fputs` after `fclose` took it
```

`h.taken()` says whether a handle has been taken. A pointer C gives twice is the same
handle both times.

A C function that gives NULL where a handle is declared stops the program, as one for a
`string` does. Declare it `Option<Name>` when it can, and NULL is `Option::None`. An
`Option<Name>` given to C is NULL for `None`.

### Wrapping a handle

A module that binds a library gives the rest of the program its own types, not C's. An
[opaque struct](/docs/modules-and-imports/#opaque-structs) holding the handle can't be made
or read outside the module, and a `close` method that does nothing the second time lets
`with let` close it:

```duckstruct
extern "c" {
  type CFile
  f tmpfile(): Option<CFile>
  f fputs(text: string, file: CFile): i32
  f fclose(file: take CFile): i32
}

// A file C keeps, deleted when it's closed.
pub opaque struct Scratch { file: CFile }

pub f scratch(): Option<Scratch> = match tmpfile() {
  Option::Some { value } => Option::Some { value: Scratch { file: value } },
  Option::None => Option::None,
}

pub trait Closes {
  f write(self, text: string)
  f close(self)
}
impl Closes for Scratch {
  f write(self, text: string) = { fputs(text, self.file); }
  f close(self) = if !self.file.taken() { fclose(self.file); }
}

match scratch() {
  Option::Some { value } => with let s = value { s.write("duck") },
  Option::None => print("no file"),
}
```

## `out` parameters

A C function that writes through a pointer it's given, such as `int *exponent`, can't be
given a Duckstruct variable. Mark that parameter `out` instead. It's left out of the call:
C gets a slot set to zero, and what it wrote there comes back after the result, in a tuple:

```duckstruct
extern "c" {
  f frexp(x: f64, exponent: out i32): f64
  f strtol(text: string, end: out Option<Ptr<u8>>, base: i32): i64
}

print(frexp(8.0))                 // (0.5, 4)
let (n, end) = strtol("42abc", 10)
print(n)                          // 42
```

With several, they come back in order: `(result, a, b)`. A function that gives nothing
gives its `out`s alone: one is the value itself, and several are a tuple.

An `out` is a number, a `boolean`, or an `Option` of a `type`, a `Ptr` or a `string`. C can
leave a pointer NULL, so those are `Option`s.

## `Ptr` and `unsafe`

A `Ptr<T>` is an address C gave, for memory the program can't check: text C allocated
and expects you to free, or the end of what `strtol` read. It's never NULL: declare
`Option<Ptr<T>>` where C can give NULL. Only C makes one, and a `Ptr` can be given back to
C as it is.

Reading through a `Ptr` needs an `unsafe` block, since only you can know that the address
is still good and what's there:

| Read | What it gives |
|---|---|
| `p.text()` | the text there, up to its first NUL, copied |
| `p.text(n)` | the `n` bytes there as text, copied |
| `p.bytes(n)` | the `n` bytes there, copied |

Text that isn't UTF-8 stops the program. These three read a `Ptr<u8>` or a `Ptr<i8>`.
`T` is a number type, a `type` or `struct` of the block, or another `Ptr`.

```duckstruct
extern "c" {
  f strdup(text: string): Ptr<u8>
  f free(p: Ptr<u8>)
}

let p = strdup("duck")
let copy = unsafe { p.text() }
free(p)
print(copy) // duck
```

Reading and writing what a `Ptr` points to, as C lays it out, also needs `unsafe`:

| Operation | What it does |
|---|---|
| `p.read()` | the `T` there, copied |
| `p.write(v)` | puts `v` there, as C lays out a `T` |
| `p.offset(n)` | the `Ptr` `n` `T`s on (or back, for a negative `n`) |

`T` is a number type, a `boolean`, a [`struct` of the block](#structs-and-buffers), or a
`Ptr` or `Option<Ptr>`. A `type`'s memory is C's alone, so a `Ptr` to one can't be read,
written or moved: that's the error `ffi::unsized_pointer`.

```duckstruct
extern "c" {
  f calloc(count: u64, size: u64): Ptr<i32>
  f free(p: Ptr<i32>)
}

let counts = calloc(4, 4)
for i in 0..4 {
  unsafe { counts.offset(i as i64).write((i + 1) * 10) }
}
print(unsafe { counts.offset(2).read() }) // 30
free(counts)
```

`unsafe` is only for these. Calling a C function needs none: what goes in is borrowed or
checked, and what comes back is copied or a handle. So searching for `unsafe` finds every
place a program reads or writes memory C gave. An `unsafe` block with none of that in it is
a warning.

`unsafe` is a word only before a `{`. Anywhere else it's a name, as are `type`, `out` and
`take` outside an `extern` block.

## Structs and buffers

A `struct` in an `extern` block is laid out as C lays out the struct of the same fields:
in their order, each aligned as C aligns it, with C's padding between them. Its name and
its fields' names are yours: only their order and types have to match C's.

```duckstruct
extern "c" {
  struct Tm {
    sec: i32, min: i32, hour: i32, mday: i32, mon: i32, year: i32,
    wday: i32, yday: i32, isdst: i32, gmtoff: i64, zone: Option<Ptr<u8>>,
  }
  f gmtime_r(time: Buffer<i64>, result: out Tm): Option<Ptr<Tm>>
  f strftime(text: Buffer<u8>, max: u64, format: string, tm: Tm): u64
}

let (given, tm) = gmtime_r(Buffer::filled(1700000000i64, 1))
print(tm.year + 1900) // 2023
let text = Buffer::filled(0u8, 32)
let n = strftime(text, 32, "%Y-%m-%d", tm)
print(text.to_bytes().slice(0, n as i32).to_text_lossy()) // 2023-11-14
```

In Duckstruct, it's a struct like any other, private to the module that declares it: made
with a literal, compared with `==`, printed. Only when it crosses into C is it laid out as
C's. Its fields can be:

- a number type of a fixed width, or a `boolean`;
- a `Ptr<T>` or an `Option<Ptr<T>>`;
- another `struct` of an `extern` block;
- an array of a number type with its length, `[u8; 16]`, which is C's `uint8_t name[16]`.
  In Duckstruct it's an ordinary array. One shorter than its length is filled out with
  zeros for C, and one longer stops the program.

A `string` field is an error, since C doesn't say who frees what it points to: declare an
`Option<Ptr<u8>>`, and read it with `text()` in `unsafe`. Fields have no defaults and the
struct no type parameters, as C's don't. A length is written only for a field of one of
these structs.

A struct crosses by pointer, never by value:

- **Given to C,** as a parameter `tm: Tm`, it's copied into memory C is given a
  `const struct tm *` to, for the call. C mustn't keep the pointer.
- **Filled by C,** as an `out Tm`, C is given zeroed memory, and what it wrote comes back as
  the value.
- **Through a `Ptr<Tm>`** C gave, `read()` copies it out and `write(v)` copies it in, in
  `unsafe`.

A function that takes or gives a struct by value (`div_t div(int, int)`) is the error
`ffi::declaration`: how a struct is passed by value is different on each system.

### `Buffer`

A `Buffer<T>` is memory the program owns, laid out as C lays out `count` `T`s, for a C
function to fill or read: the `char *buf, size_t len` of `strftime`, `snprintf` or `fread`.
`T` is a number type or a `struct` of an `extern` block. A buffer is shared, not copied, so
what C writes is there for every copy, and it's freed when the last copy goes.

| | What it does |
|---|---|
| `Buffer::filled(value, count)` | `count` copies of `value` (none, for a count below 0) |
| `b.length()` | how many values it holds, an `i64` |
| `b.get(i)` | the value at `i`, copied, or `Option::None` past the end |
| `b.set(i, v)` | writes `v` at `i`; `false`, and writes nothing, past the end |
| `b.to_array()` | each value, copied |
| `b.to_bytes()` | the bytes it holds, copied |

None of these need `unsafe`: each checks that `i` is in the buffer. Given to C, a buffer is
a pointer to its first value, and its length is another argument, as C expects. C can't
give one back, and mustn't keep the pointer after the call returns.

Not yet: unions, bitfields, packed structs, and C keeping a buffer after the call.

## Callbacks

A C function that calls back takes a C function pointer: declare that parameter
`extern f(...)`, with the types C calls it with and what it gives back, and give it a
Duckstruct function.

```duckstruct
extern "c" {
  f qsort(base: Buffer<i32>, count: u64, size: u64, compare: extern f(Ptr<i32>, Ptr<i32>): i32)
}

let values = Buffer::filled(0i32, 4)
for (i, v) in [3, 1, 4, 2].enumerate() { values.set(i as i64, v) }
qsort(values, 4, 4, f(a: Ptr<i32>, b: Ptr<i32>) = unsafe { a.read() - b.read() })
print(values.to_array()) // [1, 2, 3, 4]
```

What C calls it with is copied in, as what a C function gives back is: a number type, a
`boolean`, a `string` or `Option<string>`, a `Ptr` or `Option<Ptr>`, or a
[struct of the block](#structs-and-buffers) by pointer. A `type`'s handle isn't one: C would
give the same pointer again, so take a `Ptr` to the `type`. What it gives C back is a number
type, a `boolean`, a `Ptr` or `Option<Ptr>`, or nothing. A `string` is an error, since it
would be gone when the callback returns.

The function runs while C waits for it, so it can't `await`. If it stops the program, the
program stops there: nothing unwinds through C.

### What it captures

C is given a function's address alone. So a function that captures values (its function's
locals or parameters) can be given only to a C function that hands a pointer back to the
callback, as most do (`void *user_data`). Declare that pointer `context`, in the C function's
parameters and in the callback's, where C has them. The caller doesn't give it: Duckstruct
does, a pointer to what the function captured.

```duckstruct nocheck
extern "c" from "bell" {
  f bell_on_ring(listener: keep extern f(context, i32), data: context)
}

f listen(name: string) = bell_on_ring(f(n: i32) = print("${name} rang ${n}"))
```

A function that captures something, given where there's no `context`, is a compile error
that names what it captured. A top-level `let` isn't captured, so a function that uses one
needs no `context`.

### How long C may call it

A callback is C's to call while the call it was given to runs, on the thread that made it.
C calling it after that stops the program with a message.

When C keeps it, to call later (a button's click, a timer), write `keep` before
`extern f`. What it captured is then kept until the program ends, and C may call it on a
thread that gave C a callback to keep.

## Function pointers

Some C libraries hand out functions rather than export them: a table of function pointers
(ONNX Runtime's `OrtApi`, Vulkan's), or one looked up by name (`dlsym`,
`glXGetProcAddress`). Declare the pointer's type in the `extern` block, with the signature
of the function it points to, written as a C function's is:

```duckstruct nocheck
extern "c" from "calc" {
  type Session
  type Add = f(a: i32, b: i32): i32
  type Open = f(base: i32, session: out Option<Session>): i32
  type Close = f(session: take Session)
  struct CalcApi { version: u32, add: Add, open: Open, close: Option<Close> }
  f calc_get_api(version: u32): Option<Ptr<CalcApi>>
}
```

A value of it is an address only C gives: a C function's result, a field of a
[C struct](#structs-and-buffers), or what's read through a `Ptr`. It's never NULL: declare
`Option<Name>` where it can be. A program can't make one up, and can give one back to C.

Calling it is `p.call(args)`, in `unsafe`, since nothing can check that the address is
still a function of that signature. The call is otherwise a C function's call: the same
types cross the same way, an `out` comes back after the result, and a `take` takes its
handle.

```duckstruct nocheck
let api = unsafe { value.read() }
print(unsafe { api.add.call(40, 2) }) // 42
let (status, session) = unsafe { api.open.call(10) }
```

### Loading a library while running

`dlopen` and `dlsym` are C library functions, so a program declares them as any others: a
`type` for the library, and a `dlsym` for each signature it looks up, given its own name
with `= "dlsym"`. A name that isn't there is `Option::None`.

```duckstruct
extern "c" {
  type Library
  type Strlen = f(text: string): u64
  f dlopen(path: Option<Ptr<u8>>, flags: i32): Option<Library>
  f strlen_in(library: Library, name: string): Option<Strlen> = "dlsym"
  f dlclose(library: take Library): i32
}

// A NULL path is the program and what it links; 2 is `RTLD_NOW`.
match dlopen(Option::None, 2) {
  Option::Some { value } => {
    match strlen_in(value, "strlen") {
      Option::Some { value } => print(unsafe { value.call("duck") }), // 4
      Option::None => print("no strlen"),
    }
    dlclose(value)
  },
  Option::None => print("can't open the program"),
}
```

Declare one taking a path as
`f dlopen_path(path: string, flags: i32): Option<Library> = "dlopen"`. With glibc older than 2.34, `dlopen` is in `libdl`: add it as a
[library](#libraries) with `lib = "dl"`.

## Libraries

A block without `from` calls the C library and the math library, which every native
program links. To call another library, name it after `from`:

```duckstruct nocheck
extern "c" from "moofile" {
  type MooCollection
  f moo_open(name: string, err: out Option<Ptr<u8>>): Option<MooCollection>
  f moo_close(c: take MooCollection)
}
```

and say how to link it in the project's `duckstruct.toml`, with a table of its own:

```toml
# Installed on the system: -lmoofile, looked for in vendor/lib first
[libraries.moofile]
lib = "moofile"
search = ["vendor/lib"]

# Found by pkg-config, which gives its compiler and linker options
[libraries.qt]
pkg-config = "Qt6Widgets"

# Built from its sources, each in its language by its extension
[libraries.qtshim]
sources = ["shim/qt.cpp"]
include = ["shim"]
defines = ["QT_NO_DEBUG"]
uses = ["qt"]

# Prebuilt archives or objects
[libraries.foo]
objects = ["vendor/libfoo.a"]

# Different on each system: a `.linux` or `.macos` table replaces its keys there
[libraries.gl.linux]
lib = "GL"

[libraries.gl.macos]
framework = "OpenGL"
```

| Key | What it is |
|---|---|
| `lib` | A library the linker finds as `-l<lib>`: in `search`, or where the C compiler looks |
| `search` | Folders to look in for `lib` first. A shared library there is found there when the program runs, too |
| `pkg-config` | A package `pkg-config` knows, for its compiler and linker options |
| `sources` | Files to compile: C (`.c`), C++ (`.cpp`, `.cc`, `.cxx`), or Objective-C on macOS (`.m`) |
| `include` | Folders of headers its sources include |
| `defines` | `NAME` or `NAME=VALUE`, defined for its sources |
| `uses` | Other libraries of the same `duckstruct.toml` its sources include the headers of |
| `objects` | Prebuilt archives (`.a`) or objects (`.o`) |
| `framework` | A macOS framework, only in a `.macos` table |

Paths are from the folder `duckstruct.toml` is in. `include` and `defines` are the library's
own. A library that `uses` another gets that one's `include` folders and `pkg-config`
options for its sources, and comes before it in the link, as a linker needs.

A library is linked only when a file of the program, or of a module it uses, names it. A
dependency's `from` names a library of its own `duckstruct.toml`, its paths from its own
folder, so a program using it links what it needs with nothing more in the program's own.
Two packages describing a library of the same name differently is an error.

Sources are compiled the first time a program needs them, with the C compiler that links
the program, and again only when one of them, or a header it includes, changes. C++ sources
need a C++ compiler, and link the C++ standard library.

Something that can't be linked is said naming the library, before the link:

```text
error: library `gone`: `lib = "no_such"` isn't found: there's no libno_such.so or libno_such.a or where clang looks. Install it, or give the folder it's in with `search`
```

and so is a `pkg-config` package it doesn't know, or a source that doesn't compile. A
`from` naming a library `duckstruct.toml` doesn't describe is the error
`ffi::unknown_library`, at the name. A file on its own, without a project, has no
`duckstruct.toml`: it can call the C library and the math library, without `from`.

## While C runs

A call into C runs on the thread that called it. Until it returns, the other tasks on that
thread wait.

### A C library's event loop

A GUI toolkit, or any C library with its own event loop, can run it in one of two ways, and
which one decides whether the program's tasks keep running.

**Blocking**, a call that returns only when the loop ends (Qt's `QApplication::exec()`).
The toolkit's [callbacks](#callbacks) run while it's inside, but no task does: nothing the
program `await`s goes on until the loop ends. That's fine for a program that only answers
clicks.

**Pumped**, a call that handles the events waiting and returns (Qt's `processEvents()`).
Make pumping a task: it handles what's waiting, then sleeps for a frame and goes round
again.

```duckstruct nocheck
extern "c" from "toolkit" {
  f toolkit_on_event(listener: keep extern f(context, i32), data: context)
  f toolkit_process_events(): i32
  f toolkit_running(): boolean
}

f pump() = {
  while toolkit_running() {
    toolkit_process_events()
    sleep(16).await
  }
}

let pumping = pump()
// Other tasks, a request the program awaits, say, run between the pump's turns; and the
// toolkit's listeners run during them.
let res = client.get("/status").await?
```

Each `sleep` is a turn for the other tasks, and the scheduler's wait for the network or a
timer lasts no longer than the next pump. So the toolkit's events go on being handled while
the program waits for something else, and its listeners can send on a
[channel](../reference/task/#channel) a task is waiting on. The pump wakes the
program every 16 milliseconds, about 60 times a second, whether or not an event came.

## Building a library C calls

A project can be a shared library instead of a program: C, or any language that loads C
libraries, calls the functions it exports. Say so in `duckstruct.toml`, and write `export`
before each function C calls:

```toml
name = "duck"
entrypoint = "src/main.ds"

[target]
backend = "llvm"
kind = "library"
```

```duckstruct nocheck
export f duck_sum(a: i32, b: i32): i32 = a + b
export f duck_greeting(name: string): string = "hello, " + name
export f duck_find(name: string): Option<string> =
  if name == "dot" { Option::Some { value: "Dot the duck" } } else { Option::None }
```

`ds build` writes `libduck.so` (`libduck.dylib` on macOS), and `duck.h` beside it, with a
prototype for each export and the C structs and function pointer types they use:

```c
int32_t duck_sum(int32_t a, int32_t b);

/* A copy the caller frees with `free`. */
char *duck_greeting(const char *name);

/* A copy the caller frees with `free`, or NULL. */
char *duck_find(const char *name);
```

The C symbol is the function's name as it's written. A library gives C its exports alone:
its other functions, and the runtime it's built with, are its own, so two Duckstruct
libraries can be loaded in one process.

What an export is given and gives has written C types, the same ones a C function's
[have](#types-at-the-boundary), with what C gives it crossing as a
[callback's](#callbacks) does:

| An export's | Can be |
| --- | --- |
| parameter | a number with a width, `boolean`, `string` (`const char *`, copied), `Option<string>`, `Ptr<T>`, `Option<Ptr<T>>`, a C function pointer [type](#function-pointers), a C struct of an `extern` block (`const struct Point *`), an [exported type](#values-c-holds) and an `Option` of one, or [`bytes`](#bytes-across-an-export) and `Option<bytes>` |
| result, or [`out`](#out-parameters-of-an-export) | a number with a width, `boolean`, `Ptr<T>`, `Option<Ptr<T>>`, nothing (`void`, a result only), `string` and `Option<string>`, which C gets a copy of to free (NULL for `None`), an exported type and an `Option` of one, or [`bytes`](#bytes-across-an-export) and `Option<bytes>` |

Like `extern` blocks, exports need a native build: compiling one to JavaScript is
`ffi::native_only`. Exported functions are at a file's top level, in the entry file or a
[module](#a-library-in-more-than-one-file) it uses, with no type parameters.
Their names can't be `main` or start with `ds_` or `f_`, which are the program's own.

**When things run.** The top level runs once, as the library is loaded, before C calls any
export: it can set globals the exports use, but it can't await. An export that awaits
(`: Task<i32>`) runs the program's tasks until it's done, then returns: C's call waits for
it, as for any C function.

**What stops the library.** A runtime error in an export, an index out of range, say,
prints its message and ends the process, as it would a program: nothing unwinds into C.
Report errors C should handle as values: a status code, with what's made given through an
[`out`](#out-parameters-of-an-export).

**Threads.** C can call a library's exports from any thread, at the same time. One thread
at a time runs the library's code: each export, and each `_free`, holds the library's lock
until it returns, and a call from another thread waits for it. So the library's values,
its globals and its tasks need nothing of their own to be safe, and its counts stay as
cheap as a program's.

- An export can call C that calls back into the library on the same thread: the lock is
  its already.
- An export holds the lock through the C functions it calls, so a slow one holds up the
  other threads' calls. Don't make an export wait for something only another thread's
  call into the library would do: that call would wait for the lock, and neither would
  end.
- An export that awaits runs the library's tasks on the thread that called it; those it
  started without awaiting carry on in later calls that wait, from whatever thread.
- A [`thread`](../reference/thread/) the library starts doesn't take the lock: it works on
  copies, as in a program.

### Values C holds

A Duckstruct struct can be given to C to hold and give back: a database, a parser, a
session. Export the struct under the name C knows it by:

```duckstruct nocheck
struct Store { path: string, rows: [string] }

export type store_db = Store

export f store_new(path: string): Store = Store { path, rows: [] }
export f store_count(db: Store): i32 = db.rows.length()
```

C sees an incomplete type, and a function that lets go of one:

```c
typedef struct store_db store_db;
void store_db_free(store_db *value);

/* Gives one the caller frees with `store_db_free`. */
store_db *store_new(const char *path);

int32_t store_count(const store_db *db);
```

Each `store_db *` an export gives C holds the value until C gives it to `store_db_free`
(NULL does nothing, as for `free`). Given to an export, it's lent: C still holds it. An
`Option<Store>` is NULL for `None`, given or taken; a plain `Store` C gives as NULL stops
the program. Using one after it's freed is C's mistake, as with any C library: it isn't
checked.

A struct is exported by the file that defines it, once, and its name and its `_free`'s
can't be another export's. To let go of one through a function of the library's own, as
a C interface you're matching may want, see
[Letting go through the library's own functions](#letting-go-through-the-librarys-own-functions).

### Letting go through the library's own functions

A library standing behind a C interface someone else wrote, MooFile's, say, has its own
names for letting go: `moofile_close`, which can fail, and `moofile_free_string` for the
strings it gives. A parameter written `take` is how C gives an export something back to
let go of:

```duckstruct nocheck
export type MooFileCollection = Collection
export type MooFileCursor = Cursor

export f moofile_cursor_free(c: take Option<Cursor>) {}

export f moofile_close(db: take Collection, err_out: out Option<string>): i32 =
  if db.path == "busy" { (1, Option::Some { value: "still busy" }) } else { (0, Option::None) }

export f moofile_free_string(s: take Option<string>) {}
```

```c
void moofile_cursor_free(MooFileCursor *c);
int32_t moofile_close(MooFileCollection *db, char **err_out);
void moofile_free_string(char *s);
```

- **A handle taken:** the function has the value for the call, as any handle parameter,
  and once it returns, the reference C held is let go of, as `_free` would. An
  `Option<Collection>` is `None` for NULL, and lets go of nothing; NULL for a plain one
  stops the program. Using it after is C's mistake, as with any C library.
- **No `_free` for a type that's taken.** An exported type an export takes is let go of
  through that export, and the library has no `MooFileCursor_free`: what it exports is
  what the interface declares. An export can take the `_free` name itself.
- **A string taken:** C gives back a string the library gave it, as a result or an `out`,
  and it's freed after the call. NULL does nothing for `Option<string>`.
- The header's notes then name these: "Gives one the caller lets go of with
  `moofile_close`", "a copy the caller frees with `moofile_free_string`".

`take` is only for an exported type, or a `string`, and only in an export's parameters.

### `out` parameters of an export

Most C libraries give a status and set what they made through a pointer:
`int open(const char *path, T **out)`. An export does that with an `out` parameter, as an
[extern function](#out-parameters) does from the other side:

```duckstruct nocheck
export f store_open(path: string, db: out Option<Store>): i32 =
  if path.length() == 0 {
    (1, Option::None)
  } else {
    (0, Option::Some { value: Store { path, rows: [] } })
  }
```

```c
/* `db` is set to one the caller frees with `store_db_free`, or NULL. */
int32_t store_open(const char *path, store_db **db);
```

An `out` isn't the function's own parameter: the function gives a tuple of its result,
then each `out` in order (the `out` alone if it has no result and one `out`). C passes
where to write each. When it passes NULL for one it doesn't want, that's not written, and
what it would have been is let go of.

### Bytes across an export

C has no length with a pointer, so `bytes` cross an export as two C parameters: where they
are, and how many. Each way, they're copied.

```duckstruct nocheck
export f blob_sum(data: bytes): i32 = data.length()
export f blob_echo(data: bytes): bytes = data
export f blob_split(data: bytes, head: out bytes): i32 = (data.length(), data.slice(0, 1))
```

```c
int32_t blob_sum(const uint8_t *data, size_t data_len);
uint8_t *blob_echo(const uint8_t *data, size_t data_len, size_t *result_len);
int32_t blob_split(const uint8_t *data, size_t data_len, uint8_t **head, size_t *head_len);
```

| Bytes | In C | |
| --- | --- | --- |
| a parameter `data` | `const uint8_t *data, size_t data_len` | copied, so C can free them as soon as the call returns. NULL with a length of 0 is no bytes; NULL with any other length stops the program. For `Option<bytes>`, NULL is `None`. |
| the result | `uint8_t *`, and a last parameter `size_t *result_len` | a copy C frees with `free`, never NULL (even for no bytes); NULL for `None`. The length is written where `result_len` says, unless it's NULL. |
| an `out` `data` | `uint8_t **data, size_t *data_len` | a copy C frees, as a result is. NULL for `data` isn't written (and the bytes are let go of); NULL for `data_len` leaves only the length unwritten. |

A length's name can't be another parameter's: `data_len` beside `data`, or `result_len`
when bytes are the result, is `ffi::declaration`.

### A library in more than one file

A library's modules export as its entry file does: every `export f` and `export type` in
a module the library uses, however deep, is part of what C sees. Each is there whether or
not anything in Duckstruct calls it, and each module's top level runs as the library is
loaded.

```duckstruct nocheck
// src/store/db.ds
pub struct Store { path: string, rows: [string] }

export type store_db = Store

pub f open(path: string): Option<Store> =
  if path.length() == 0 { Option::None } else { Option::Some { value: Store { path, rows: [] } } }

export f store_count(db: Store): i32 = db.rows.length()
```

```duckstruct nocheck
// src/main.ds
use store::db::{ Store, open }

export f store_open(path: string, db: out Option<Store>): i32 = match open(path) {
  Option::Some { value } => (0, Option::Some { value }),
  Option::None => (1, Option::None),
}
```

A type exported by one file is a handle in any file's exports: here, `store_open` gives
C the `store_db` that `db.ds` exports. The header has the entry file's exports first, then
each module's under a comment naming its file.

C has one function or type of each name, so a name exported by two files is
`ffi::export`, at the entry file's when it's one of them (or else at the `use` of the
module), saying where else it's exported. That includes a `_free`: `store_db` takes
`store_db_free` too.

