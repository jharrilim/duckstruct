---
title: Modules and Imports
description: Splitting programs across files with use imports.
---

Duckstruct programs can be split across multiple `.ds` files.

## Projects and entrypoints

A typical project contains:

- `duckstruct.toml` (manifest)
- `src/main.ds` (entrypoint by convention)

`ds init` creates this layout for you.

## Import syntax

Imports use `use`:

```duckstruct nocheck
use helper::{ONE, double};
```

Imported symbols must be exported from the module with `pub`:

```duckstruct
pub let ONE = 1;
pub f double(x) { x + x }
```

## `root::` imports (project modules)

When compiling a project (a directory containing `duckstruct.toml`), you can
import modules relative to the project root using `root::`:

```duckstruct nocheck
use root::lib::util::{VAL};
```

This corresponds to a file like `lib/util.ds` at the project root.

`root::` requires a manifest; compiling a single file without a project cannot
resolve `root::` imports.

## Builtin modules

Some module names are reserved for the standard library. For example, `file` is
a builtin module, not a local `file.ds` on disk:

```duckstruct
use file::{read};
```

See the Reference section for what each builtin module has:
[`file`](../reference/file/) for reading and writing files, and
[`math`](../reference/math/) for mathematical constants.

## Tips

- Prefer `root::...` for anything that is not adjacent to the entry file.
- Keep module cycles in mind: circular imports are rejected.
