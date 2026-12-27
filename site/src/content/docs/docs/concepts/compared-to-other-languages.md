---
title: Compared to other languages
description: Where Duckstruct is like Python, TypeScript, Rust and Go, where it differs from each, and when one of them is the better choice.
---

Duckstruct tries to be a language you write like a scripting language and ship like a
compiled one. You don't have to write types, and a function takes anything that has what
it uses, as in Python. Every use is still checked before the program runs, as in
TypeScript or Rust. A native build is one program with no garbage collector, as in Rust,
and nothing in it can be changed once it's made.

This page puts it beside four languages you may know. Each has a section of its own.

## At a glance

| | Duckstruct | Python | TypeScript | Rust | Go |
| --- | --- | --- | --- | --- | --- |
| Types are checked | When compiling | When the program runs; separate checkers read annotations | When compiling, with `any` to opt out | When compiling | When compiling |
| Annotations | Optional, except on struct fields and C declarations | Optional, and not enforced when running | Inferred for variables; parameters are usually written | Required on functions, inferred inside them | Required on functions, inferred for `:=` |
| What fits a parameter | Anything with what the body uses; structs by name when annotated | Anything, found out when running | Anything with the declared shape | The declared type, or anything with the declared trait | The declared type, or anything with the interface's methods |
| Changing values | Never | By default | By default; `const` and `readonly` opt out | Only what's marked `mut` | By default |
| Memory | Reference counting put in by the compiler; the engine's collector in a JavaScript build | Reference counting and a cycle collector (CPython) | The JavaScript engine's collector | Ownership and borrowing, no collector | A tracing collector |
| Errors | `Result` and `Option` values, passed on with `?`; no exceptions | Exceptions | Exceptions | `Result` and `Option` values, passed on with `?`; panics for bugs | `error` values returned beside results; panics for bugs |
| Doing several things | Tasks that take turns on one thread; threads in a native build | `async` tasks, threads, processes | `async` tasks on one thread; workers | Threads; `async` with a runtime from a library | Goroutines and channels |
| Compiles to | A native program through LLVM, or JavaScript for the browser | Bytecode for its interpreter | JavaScript | A native program through LLVM | A native program |

## Coming from Python

**Familiar.** No types to write. A function works on any value that has the fields and
methods it uses. Strings take values with `${...}`, as f-strings do, a `for` gives an
array the way a list comprehension does, parameters have defaults and can be given by
name, and `ds` with no arguments is a REPL.

**Different.** A value that doesn't have what a function uses is found when compiling,
at the call, instead of when that line happens to run:

```duckstruct
f describe(pet) = pet.name + " says " + pet.sound()

struct Dog { name: string }
impl Dog { f sound(self) = "woof" }

print(describe(Dog { name: "Rex" }))                              // Rex says woof
print(describe({ name: "Tin", sound: f() = "beep", wheels: 4 }))  // Tin says beep
```

Adding `print(describe({ name: "Rock" }))` as line 8 stops the compile:

```text
error[type::argument]: `describe`'s `pet` parameter needs `.sound()`
 --> main.ds:8:16
  |
8 | print(describe({ name: "Rock" }))
  |                ^^^^^^^^^^^^^^^^ the argument is missing `.sound()`

error: could not compile `main.ds` due to 1 error
```

The same function in Python raises `AttributeError` when the call runs. See
[duck constraints](../duck-constraints/) for how the requirement is gathered.

Nothing changes in place either. Where `xs.append(4)` changes the list for everyone who
holds it, `push` gives a new array:

```duckstruct
let xs = [1, 2, 3]
let ys = xs.push(4)
print(xs)   // [1, 2, 3]
print(ys)   // [1, 2, 3, 4]
```

There are no exceptions: a function that can fail gives a [`Result`](../../errors/). And
numbers have sizes: a whole number is an `i32` unless it needs more, and a result that
doesn't fit its type stops the program rather than growing.

**What you'll miss.** Classes and inheritance (there are structs, enums and
[traits](../../functions-and-traits/#traits)); lists and dictionaries you can change;
integers of any size; `try` and `except`; and above all PyPI. For data work, notebooks
and anything that leans on existing libraries, Python is the better choice.

## Coming from TypeScript

**Familiar.** Object literals and destructuring, shapes like `{ x: number }` that take
any value with those fields, [union types](../unions-and-narrowing/) narrowed by a test,
literal types, `async` work with `await`, and JavaScript as an output.

**Different.**

- Types aren't erased. The checker's types decide the code: a call with known arguments
  is replaced by its result ([compile-time evaluation](../compile-time-evaluation/)), and
  a native build has no type tags at run time.
- There's no `any` and no cast to get past the checker: `as` only converts between number
  types.
- Structs are nominal: a parameter declared `Point` takes a `Point`, not an object with
  the same fields. Shapes and unannotated parameters stay structural.
- There's no `null` or `undefined`. A value that may be missing is an `Option`, and a
  `match` on one must cover both cases.
- Numbers aren't all doubles: there are integer and float types, and they don't mix
  without `as`.
- Narrowing is written `x is T` or with `match`, not `typeof`.
- You don't mark a function `async`: one that uses `await` is.

**What you'll miss.** npm, and calling JavaScript libraries at all: Duckstruct can
declare [C functions](../../calling-c/) but not JavaScript ones. Also `let` you can
assign to, classes, and the escape hatches. For a web application built on existing
JavaScript libraries, TypeScript is the better choice.

## Coming from Rust

**Familiar.** Much of the surface: `struct`, `enum`, `trait`, `impl`, `match` that must
cover every case, `Result`, `Option` and `?`, `pub`, `use` and `::`, `as` between number
types, the same integer and float type names, bitwise operators that bind as Rust's do,
and blocks whose last expression is their value. Native programs come out of LLVM, and
there's no garbage collector.

**Different.**

- There's no ownership to satisfy: no borrow checker, lifetimes, `&` or `mut`. The
  compiler counts references itself and finds which parameters are only borrowed
  ([memory management](../memory-management/)).
- Nothing is mutable, so there's no `mut` to add. A value that nothing else holds is
  still updated in place by `push` and string `+`.
- Signatures need no types. A function without them is checked at each call against the
  arguments it's given, so it's generic without `<T>`. Generics exist for annotated
  functions.
- There's no `return` keyword. A function leaves early with `?` or a
  [guard](../../syntax/#guards).
- [Operators](../../functions-and-traits/#operators-on-your-own-types) are traits, but only for
  your own types: `2 * v` can't be given to a number. One trait, `Compare`, has all four comparisons, and `==`
  needs none.
- An integer result that doesn't fit its type stops the program in every build, and is a
  compile error when the values are known.
- You don't write `async`, and tasks need no runtime from a library.

```duckstruct
f parse(s: string): Result<number, string> = match s.to_number() {
  Option::Some { value } => Result::Ok { value },
  Option::None => Result::Err { error: "not a number: " + s },
}

f area(w, h) = parse(w)? * parse(h)?

print(area("3", "4"))      // Result::Ok { value: 12 }
print(area("3", "tall"))   // Result::Err { error: "not a number: tall" }
```

`area` has no annotations: its result is a `Result` because it uses `?`, with whatever
error `parse` gives.

**What you'll miss.** Control: over where values live, when they're copied, and what is
borrowed. Slices and references into a value, mutation in place that you can rely on,
threads that share memory, macros, and crates.io. When a program's inputs arrive at run
time, Rust's code is usually the faster in what we've measured, and its backtraces say
more: see
[comparing Duckstruct binaries with Rust](../../../blog/comparing-duckstruct-binaries-with-rust/).
For systems work, and wherever you need to decide the layout and the allocations, Rust is
the better choice.

## Coming from Go

**Familiar.** Errors are values. A value can fit a parameter by having the right
methods, without its type saying that it implements anything. Tasks talk over
[channels](../../async/#sending-values-between-tasks).
The tools come with the compiler: `ds fmt`, `ds test`, `ds run`. A dependency is a git
repository and a version tag, with no registry to publish to. A native build is one
executable.

**Different.**

- A failure is passed on with `?`, where Go writes `if err != nil { return err }`, and a
  `Result` nobody looks at is a warning.
- There's no `nil`. Missing values are `Option`s, and enums are closed: a `match` must
  cover every variant.
- A function needs no interface declared to take "anything with these methods": the
  requirement comes from its body. A parameter annotated with a trait is stricter than
  a Go interface: a struct fits only with an `impl` of the trait.
- Tasks aren't goroutines. They take turns on one thread, so one that computes for a long
  time holds up the rest. A native build can run a function on another
  [thread](../../reference/thread/), which gets copies of what it captures and shares
  only channels.
- There are no pointers and no assignment. `with let` closes what you open, where Go
  would use `defer`.
- Memory is reference counted, with no collector running beside the program.

**What you'll miss.** Goroutines spread over every core without your doing anything,
structs you can change through a pointer, and a large standard library that has been in
production for years. For a busy network service that should use all its cores, Go is
the better choice today.

## What Duckstruct doesn't have, or isn't for

- **It's young.** There's no package registry, `ds` is installed by building it from
  source, and a native build needs LLVM on the machine that compiles.
- **In-place data structures.** Nothing can be reassigned, so a value can't refer back to
  one made after it: a graph with cycles has to be held as indexes or keys. See
  [immutability](../immutability/).
- **Parallel work on shared data.** Tasks share one thread, threads share nothing but
  channels, and a JavaScript build has no threads.
- **Server-side JavaScript.** The JavaScript backend is for the browser. `file`, `net`,
  `http`, `os`, `sqlite`, `window`, `compress` and `thread` need a native build, and so does
  anything that calls C.
- **All of C.** Only the C calling convention, and no functions with a variable number of
  arguments, such as `printf`.
- **Folding everything.** Work is done at compile time only where the values are known
  then. What depends on a file, the network or the environment runs when the program
  does, at the speed of the code generated for it.
- **Full backtraces.** A native program's backtrace names functions, without files or
  lines, and a JavaScript build prints only the message.
