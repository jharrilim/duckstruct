---
title: CLI Reference
description: Commands and configuration for the ds compiler.
---

The Duckstruct compiler is shipped as the `ds` executable (built from this
repository).

## Common commands

### `ds init [path]`

Creates a new project in the given directory (or the current directory):

- `duckstruct.toml`
- `src/main.ds`
- `.gitignore`

### `ds compile <path>`

Compiles a `.ds` file or a project directory.

- If `<path>` is inside a project (a directory containing `duckstruct.toml`),
  Duckstruct uses the manifest to choose the entrypoint and output location.
- Compilation includes type checking; failures print human-readable
  diagnostics.

Default project output locations:

- JavaScript: `output/js/index.js` (unless `output` is set in `duckstruct.toml`)
- LLVM: `output/llvm/index.ll` (when configured)

Aliases: `ds c`, `ds build`

### `ds check`

This command is intended for editor integrations: it prints **LSP-style JSON**
diagnostics and requires `--json`.

For day-to-day use, prefer `ds compile` to see human-readable errors.

### `ds ide ...`

IDE support commands used by the VS Code extension / language server.

### `ds` (no subcommand)

Running `ds` with no subcommand starts the REPL.

### `ds --eval "<source>"`

Typecheck and evaluate a small snippet, printing an inferred type string.

## Targets

The two backends are for two places a program runs:

- **LLVM** builds a native program: a command-line tool or a server. Set
  `backend = "llvm"` (and `link = true` for an executable).
- **JavaScript** (the default) is for the browser. Node runs it too.

Modules that need the system a program runs on, [`file`](../reference/file/),
[`net`](../reference/net/), [`http`](../reference/http/), [`os`](../reference/os/) and
[`sqlite`](../reference/sqlite/), need a native build. Compiling a program that uses one
to JavaScript is an error:

```duckstruct fails
use file::{ read }

print(read("notes.txt").await?)   // error: `file` can't be compiled to JavaScript
```

## `duckstruct.toml`

Common keys:

```toml
entrypoint = "src/main.ds"

# Optional: where build artifacts go (default: "output")
output = "dist"

[target]
# "js" (default) or "llvm"
backend = "js"

# LLVM-only: link an executable (optional)
link = true

# Used as the executable name when linking (optional)
name = "my-tool"
```
