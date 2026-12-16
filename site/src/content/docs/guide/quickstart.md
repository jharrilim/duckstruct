---
title: Quickstart
description: Create and compile your first Duckstruct program.
---

This guide walks through creating and running a small Duckstruct program.

## 1) Create a project

Use the CLI to scaffold a new project:

```bash
ds init hello-duckstruct
cd hello-duckstruct
```

## 2) Write a small program

Put a function in `src/main.ds` and call it:

```duckstruct
f slope(coords) {
  coords.x / coords.y
}

print(slope({ x: 10, y: 2 }))
```

Duckstruct infers that `coords` must provide `x` and `y`, and checks the call
against that.

## 3) Run it

From the project directory:

```bash
ds run
```

That checks the program, compiles it and runs it. If there's a mistake, you'll see what it
is and where, and nothing runs.

A new project is compiled to JavaScript, for a web page, which [Node](https://nodejs.org) runs
here. To get the file for your page, use `ds compile .`, which writes `output/js/index.js`.

A program that reads files, serves HTTP or reads environment variables is a
native program: set the LLVM backend in `duckstruct.toml` (see
[Targets](../../docs/cli/#targets)).

## 4) Test it

Add a test to the same file:

```duckstruct
f slope(coords) {
  coords.x / coords.y
}

test "goes up by x over y" {
  assert(slope({ x: 10, y: 2 }) == 5)
}
```

```bash
ds test
```

## 5) Next steps

- Write more [tests](../../docs/testing/)
- Learn the core syntax in [Syntax Basics](../../docs/syntax/)
- Learn structural typing patterns in [Functions and Traits](../../docs/functions-and-traits/)
- Write types where you want them in [Type Annotations](../../docs/type-annotations/)
