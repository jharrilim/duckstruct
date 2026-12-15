# Targets: native programs, and JavaScript for the browser

Status: decided. Applies to every module and design from here on.

## The rule

duckstruct has two backends, each for one place a program runs:

- **LLVM** builds native programs: command-line tools, servers, anything that touches the
  system (files, sockets, the environment, a database).
- **JavaScript** is for the browser. Its output must run in a page.

There is no "JavaScript on the server". Node can still run the output (the tests and docs
examples do, since a program that runs in a page runs in Node too), but nothing is built
for Node and nothing may require it.

## Why

On a server, a native program does everything a Node program would, without a runtime to
install and faster. Keeping Node as a second server target meant two implementations of
every system module (`file`, `net`, `http`, `os`) to keep in agreement, with Node's
semantics leaking in where they differed (no blocking sockets, so `sync` on the network
failed there; `process.env` reading names that `getenv` doesn't). JavaScript's reason to
exist is the one place LLVM can't go: the browser.

## What it means

- A standard library module says which backends it supports (`ModuleDescriptor::backends`).
  `file`, `net`, `http` and `os` are LLVM only; `json`, `math` and the prelude are on both.
- Compiling a program that uses a native-only module to JavaScript is an error,
  `module::native_only`, at its `use` (or at its `use` of the module of its own that uses
  one). The error says to build with LLVM.
- A JavaScript-only module is allowed for what only the browser has (`fetch`, the DOM,
  timers), and is the direction the backend grows in.
- Pure computation (the prelude, string and array methods, `json`, `math`) stays on both
  backends and must agree on them, checked by `tests/programs`.

## Tests

- `tests/programs`: a program that uses a native-only module has
  `// skip-js: ... needs a native build` and runs on LLVM only (in Docker).
- `tests/docs_examples.rs`: an example that uses one is checked for LLVM, not compiled to
  JavaScript or run.

## Gap

Many language tests (`guards`, `task_types`, `interpolation`, ...) used `file` only as a
source of values the checker can't fold, or of tasks to await. They run on LLVM only
until JavaScript has its own sources of both: `Type::decode` of a literal gives values the
checker can't fold, and a browser module with a task (a timer) would give something to
await.
