---
title: Quickstart
description: Install Duckstruct, then create and run your first program.
---

This guide walks through installing Duckstruct, then creating and running a small program.

## 1) Install `ds`

`ds` is the Duckstruct compiler. Cargo builds it from source, so install
[Rust](https://rustup.rs) first if you don't have it. Then:

```bash
cargo install --locked --git https://github.com/jharrilim/duckstruct duckstruct
```

This `ds` compiles to JavaScript, which is all this guide needs. `ds run` and `ds test` run
that JavaScript with [Node](https://nodejs.org), so install it too.

To update `ds` later, run the same command again.

### With native programs

Native programs, such as command-line tools and servers, need a `ds` built with LLVM 22. It
compiles to JavaScript as well.

On macOS, with [Homebrew](https://brew.sh):

```bash
brew install llvm@22
```

```bash
LLVM_SYS_221_PREFIX="$(brew --prefix llvm@22)" cargo install --locked --git https://github.com/jharrilim/duckstruct duckstruct --features llvm
```

On Debian or Ubuntu, add LLVM's own packages from [apt.llvm.org](https://apt.llvm.org), then:

```bash
sudo apt-get install clang-22 llvm-22-dev libpolly-22-dev
```

```bash
LLVM_SYS_221_PREFIX=/usr/lib/llvm-22 cargo install --locked --git https://github.com/jharrilim/duckstruct duckstruct --features llvm
```

`LLVM_SYS_221_PREFIX` says where LLVM is. If you already have `ds` without LLVM, this
replaces it.

## 2) Create a project

Use the CLI to scaffold a new project:

```bash
ds init hello-duckstruct
cd hello-duckstruct
```

## 3) Write a small program

Put a function in `src/main.ds` and call it:

```duckstruct
f slope(coords) {
  coords.x / coords.y
}

print(slope({ x: 10, y: 2 }))
```

Duckstruct infers that `coords` must provide `x` and `y`, and checks the call
against that.

## 4) Run it

From the project directory:

```bash
ds run
```

That checks the program, compiles it and runs it. If there's a mistake, you'll see what it
is and where, and nothing runs.

A new project is compiled to JavaScript, for a web page, which [Node](https://nodejs.org) runs
here. To get the file for your page, use `ds compile .`, which writes `output/js/index.js`.

A program that reads files, serves HTTP or reads environment variables is a
native program: use a `ds` [built with LLVM](#with-native-programs), and set the LLVM
backend in `duckstruct.toml` (see [Targets](../../docs/cli/#targets)).

## 5) Test it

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

## 6) Next steps

- Write more [tests](../../docs/testing/)
- Learn the core syntax in [Syntax Basics](../../docs/syntax/)
- Learn structural typing patterns in [Functions and Traits](../../docs/functions-and-traits/)
- Write types where you want them in [Type Annotations](../../docs/type-annotations/)
