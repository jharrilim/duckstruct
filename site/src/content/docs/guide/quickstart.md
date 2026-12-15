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

## 3) Compile (includes type checking)

From the project directory:

```bash
ds compile .
```

If compilation succeeds, Duckstruct also typechecked your program. If it fails,
you should see human-readable diagnostics in the terminal.

By default, JavaScript is emitted to `output/js/index.js` (relative to the
directory that contains `duckstruct.toml`), for a web page. You can also run it
with Node:

```bash
node output/js/index.js
```

A program that reads files, serves HTTP or reads environment variables is a
native program: set the LLVM backend in `duckstruct.toml` (see
[Targets](../../docs/cli/#targets)).

## 4) Next steps

- Learn the core syntax in [Syntax Basics](../../docs/syntax/)
- Learn structural typing patterns in [Functions and Traits](../../docs/functions-and-traits/)
- Write types where you want them in [Type Annotations](../../docs/type-annotations/)
