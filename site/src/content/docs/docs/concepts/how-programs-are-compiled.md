---
title: How programs are compiled
description: The stages a Duckstruct program goes through from source text to JavaScript or a native program, what each stage decides, and which errors come from it.
---

`ds compile`, `ds run` and `ds test` all take a program through the same stages. Knowing
them tells you where an error came from, why a mistake in a module shows up at your call,
and why the same function can end up as several functions in a native program.

## The stages

| Stage | What it decides | Its errors |
| --- | --- | --- |
| Parsing | What the text means as syntax: statements, expressions, patterns. | `parse::...` |
| Loading modules | Which files and standard library modules the program uses. | `module::...`, or a file that can't be read |
| Lowering and linking | A simpler form of the program, with the parts of its modules it reaches joined in. | `module::...` |
| Type checking | The type of every expression, and the value of each one that's known already. | `type::...`, and warnings |
| Code generation | JavaScript, or a native program through LLVM. | Few: see [below](#native-programs) |

Each stage runs only if the one before it found no errors. A program with a syntax error
gets no type errors until the syntax is fixed.

## Parsing

The source is split into tokens, and the tokens are read into a syntax tree. This stage
knows nothing about names or types. It reports every syntax error it can find, then stops
the build:

```duckstruct fails
let total = (1 + 2
print(total)
```

```text
error[parse::expected]: expected one of `,` or `)`, found `print`
 --> main.ds:2:1
  |
2 | print(total)
  | ^^^^^ unexpected `print`
```

## Modules, lowering and linking

The compiler reads the program's `use` statements, loads each module they name, and the
modules those use. A standard library module is Duckstruct source too, carried inside
`ds`. An import of a name the module doesn't have, or one that isn't `pub`, is an error
here (`module::not_found`, `module::private`).

Then the syntax tree is lowered to a smaller form, the HIR (high-level intermediate
representation). Lowering takes away conveniences: a `guard` becomes an `if` around the
statements after it, and a destructuring `let` becomes a hidden variable and a read of
each part. Later stages have fewer kinds of thing to handle.

Lowering is also where a program becomes **one program**. Duckstruct doesn't compile a
module once and link the result in, the way C or Rust does. What a function accepts and
gives depends on the arguments at each call (see
[duck constraints](../duck-constraints/)), so a module's code can't be finished without
the program that calls it. Instead, the module's items are lowered into the program's own
HIR, each under its module's name, and the whole is checked and generated together. The
prelude (`Option`, `Result` and the like) is joined in the same way.

Only what the program can reach is joined in. With these two files:

```duckstruct nocheck
// shapes.ds
pub f ring(outer, inner) = square(outer) - square(inner)
f square(x) = x * x
pub f unused(x) = x + 1

// main.ds
use shapes::{ ring }
f report(a: number, b: number) { print(ring(a, b)) }
report(3, 2)
```

the JavaScript is one program, with `ring`, the private `square` it calls, and no
`unused`:

```js
function shapes$ring(outer, inner) { return shapes$square(outer) - shapes$square(inner); }
function shapes$square(x) { return x * x; }
function report(a, b) { return (() => { return console.log(shapes$ring(a, b)); })(); }
report(3, 2);
```

Reaching is worked out from names, before types are known, so it can keep more than is
called: an `impl` is kept whole when its type or trait is. Leaving code out doesn't hide
its mistakes. Each module of your project is also checked on its own, so an error in it
is reported once, against its file, whether or not anything calls the code.

## Type checking

The checker walks the linked program and gives every expression a type. It's the stage
that does most of the work, and most errors come from it. Its ideas have pages of their
own: [type inference](../type-inference/), [duck constraints](../duck-constraints/),
[compile-time evaluation](../compile-time-evaluation/) and
[unions and narrowing](../unions-and-narrowing/).

One thing matters for the stages after it. A function's body is checked where it's
defined, and again where it's called, with that call's arguments. That is why a mistake
that only happens for your arguments is reported at your call, even when the line that
failed is in [another module](../../modules-and-imports/#calls-into-modules). Every
function in your own files is checked whether or not anything calls it.

## Two backends

The checked program goes to one of two code generators, chosen by `backend` in
`duckstruct.toml`, or by `ds run --target` (see [targets](../../cli/#targets)):

- **JavaScript** is for the browser. The output is one `.js` file, with a piece of runtime
  support in front only when the program needs it.
- **LLVM** builds a native program: an object file, which `ds run`, or `link = true` in
  `duckstruct.toml`, links into an executable.

Some standard library modules need the system, such as `file`, `net` and `http`.
Compiling a program that uses one to JavaScript is an error at its `use`,
`module::native_only`.

## One version per combination of argument types

A native program has no type tags on its values, so compiled code must know what each
value is. The LLVM backend gets there by compiling a function once for each combination
of argument kinds it's called with. A kind is how a value is laid out: a number, a
string, an array of some element kind, a struct of some shape.

```duckstruct
f fib(n: number) { if n < 2 { n } else { fib(n - 1) + fib(n - 2) } }
f show(x) { print(x) }
show(fib(10))
show("duck")
```

`show` is called with a number and with a string, so the native program has two of it.
This is part of the compiler's mid-level IR for the program:

```text
fn f_show(v0 (x): number) -> number {
bb0:
  print v0
  v1: number = number 0
  ret v1
}

fn f_show__s(v0 (x): string) -> number {
bb0:
  print v0
  v1: number = number 0
  ret v1
}
```

The program's top level calls `f_show` with the number and `f_show__s` with the string. A
version whose arguments are all plain numbers keeps the function's name, and any other
has its kinds after it. A version is made the first time a call needs it, so a function
nothing calls has none, and isn't in the native program at all.

JavaScript values carry their types when the program runs, so the JavaScript backend
writes a function once, for every call. The same program's output ends:

```js
function show(x) { return (() => { return console.log(Duckstruct.Lib.Values.printed(x)); })(); }
show(55);
show('duck');
```

There's one exception. Integer arithmetic isn't what JavaScript's own operators do: an
`i32`'s `/` truncates, and its results are checked for overflow. A function called with
an integer type gets a version of its own for it. Here `half` is called with an `i32` and
with a `number`:

```duckstruct
f half(x) { x / 2 }
f report(a: i32, b: number) { print(half(a)); print(half(b)) }
report(7, 7)   // 3, then 3.5
```

The output has both of these:

```js
function half(x) { return (() => { return x / 2; })(); }
function half__n1(x) { return (() => { return Duckstruct.Lib.Values.idiv(x, 2, "i32"); })(); }
```

A call of a function that was given as a value can't say which by its name, so the function
carries its versions, and the call asks for the one it needs:

```duckstruct
f call(by: f(i32): i32, x: i32) = by(x)
f report(a: i32) { print(call(f(x) = x / 2, a)) }
report(7)   // 3
```

```js
function call(by, x) { return (by.__n1 || by)(x); }
function report(a) { return (() => { return console.log(call(Object.assign(x => x / 2, { __n1: x => Duckstruct.Lib.Values.idiv(x, 2, "i32") }), a)); })(); }
```

It has only those that some call asks for, and that do something else than the function
itself. Most functions have none.

## Native programs

The LLVM backend has stages of its own:

1. The checked program is lowered to a mid-level IR, the form shown above: one function
   per version, every intermediate value named, every value with a known kind.
2. Reference counting is added to it (see [memory management](../memory-management/)).
3. LLVM IR is written from it, and LLVM optimizes that and writes an object file.
4. For an executable, the object is linked by the system's C compiler (`clang` or `cc`)
   with the runtime code of the standard library modules the program uses.

A program runs on any processor of the architecture it was built on, so it can be copied to
another machine. On x86-64, an optimized build has some loops over arrays three times: for any
processor, and for those with AVX2 or AVX-512, which do more of it at a time. The program asks
which it's on as it runs.

The first of these can still refuse a program the checker accepted, for something the
native backend can't lay out or doesn't support. Such an error starts with
`LLVM backend:` and, unlike the checker's, has no source location.

## Profiles and reuse

How much LLVM optimizes is the build's [profile](../../cli/#profiles). `ds run` and
`ds test` use `dev`, which doesn't optimize and builds several times faster. `ds compile`
and `ds bench` use `release`. Profiles change nothing for JavaScript.

Two things are kept between builds:

- **Whole builds.** When no file the build read has changed, nor `ds` itself, nor how it
  was asked to build, the last output is kept, and `ds compile` says `(unchanged)`.
- **Compiled functions, for unoptimized native builds.** Each function version's machine
  code is kept, keyed by its LLVM IR. A later build, of this program or another, takes it
  back instead of compiling it again, which covers the standard library's functions that
  most programs share.

## What isn't done

- There's no separate compilation. A changed file means the whole program is parsed,
  linked and checked again, with the modules it uses.
- Optimized builds don't reuse compiled functions. LLVM inlines functions into each
  other, so one function's code depends on the others. Nothing is ever removed from the
  kept functions, either.
