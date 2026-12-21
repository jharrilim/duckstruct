---
title: Modules and Imports
description: Splitting programs across files with use imports.
---

Duckstruct programs can be split across multiple `.ds` files. Each file is a module, and
`use` brings another module's items into a file.

## Projects and entrypoints

A typical project contains:

- `duckstruct.toml` (manifest)
- `src/main.ds` (entrypoint by convention)

`ds init` creates this layout for you.

## Import syntax

Imports use `use`, naming the module and the items to bring in:

```duckstruct nocheck
use helper::{ ONE, double }
```

A `use` goes at the top level of a file, not inside a function or other block, and
what it imports can be used anywhere in the file.

Only items declared `pub` can be imported. In `helper.ds`:

```duckstruct
pub let ONE = 1
pub f double(x) { x + x }
```

Functions, values, structs, enums and traits can all be `pub`. Importing an enum brings
its variants with it: `use shapes::{ Shape }` lets you write `Shape::Circle { r: 2 }`.

### A whole module

`use` with just the module's path brings in the module itself, and its items are written
`module::item`. A module with a longer path is called by its last part:

```duckstruct nocheck
use helper
use geometry::units

print(helper::double(helper::ONE))   // 2
print(units::inches(25.4))           // 1
let r: units::Ratio = units::Ratio { per: 2 }
```

This keeps short names apart: `base64` and `url` both have something to encode and
decode, and `base64::encode` and `url::encode` can't be mixed up. The whole path works
too (`geometry::units::inches`), and so does a path into a module that a `use` with a list
loaded. A local variable can share a module's name: after `::`, the name is the module's.

A path into a standard library module the file doesn't `use` is an error that says so:

```text
error[module::not_used]: `math` isn't `use`d here
 --> src/main.ds:1:7
  |
1 | print(math::pi)
  |       ^^^^^^^^ a path into the `math` module
  |
  = help: `math` is a module of the standard library: add `use math`
```

### Renaming

`as` gives an imported item another name in this file, for one that's taken, or one that
reads better here:

```duckstruct nocheck
use base64::{ encode as to_base64, decode as from_base64 }
use shapes::{ Shape as Figure }

print(to_base64("hi"))           // aGk=
let c = Figure::Circle { r: 2 }  // an enum's variants come with its new name
```

The item is then only known by its new name in this file.

### Private items

An item that isn't `pub` stays private to its module. Its module's own code can still
use it, so a public function can call private helpers, but another file can't import
it:

```text
error[module::private]: `square` is private to `root::lib::shapes`
 --> src/main.ds:1:1
  |
1 | use root::lib::shapes::{ square }
  | ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ `square` isn't `pub`
  |
  = help: declare it `pub` in `root::lib::shapes` to use it here
```

## Where modules are found

A module path is read from the file that writes it:

- `use helper::{ ... }` is `helper.ds`, next to the file.
- `use geometry::units::{ ... }` is `geometry/units.ds`, below the file's folder.

So two files can each have a `shapes.ds` beside them, and each means its own.

### `root::` imports (project modules)

When compiling a project (a directory containing `duckstruct.toml`), you can
import modules relative to the project root using `root::`:

```duckstruct nocheck
use root::lib::util::{ VAL }
```

This corresponds to a file like `lib/util.ds` at the project root, whichever file
the `use` is in.

`root::` requires a manifest; compiling a single file without a project cannot
resolve `root::` imports.

## Dependencies

A project can use another project's modules: one in a folder on this machine, or in a git
repository. Each is named in the `[dependencies]` of `duckstruct.toml`, and that name is
what `use` starts with:

```toml
entrypoint = "src/main.ds"

[dependencies]
shapes = { path = "../shapes" }
text = { git = "https://github.com/someone/text.git", tag = "v1.2.0" }
```

```duckstruct nocheck
use shapes::{ Circle, ring }         // the entrypoint of ../shapes
use shapes::geometry::area::{ ... }  // geometry/area.ds, beside that entrypoint
use text::{ wrap }
```

- **A dependency is a project:** a folder with a `duckstruct.toml`. `use name::{ ... }` is
  its entrypoint, and `use name::a::b::{ ... }` is `a/b.ds` beside the entrypoint, as a
  `use` finds files beside its own file. Only what's `pub` can be imported, as with any
  module.
- **A dependency's own dependencies** are named in its own `duckstruct.toml`, and only its
  files see them. In its files, `root::` is its own folder.
- **The name is the project's to choose:** `geo = { path = "../shapes" }` makes it
  `use geo::...`. It's lowercase letters, digits and `_`, and can't be a builtin module's name
  (`json`, `http`, ...) or `root`. In a file, a dependency's name means the dependency, even
  if there's a file of that name beside it.
- **A path** is relative to the folder of the `duckstruct.toml` that names it.
- **A git dependency** gives `git` (a URL, or a path to a repository), and at most one of
  `tag`, `branch` or `rev` (a commit, all of its hash or the start of it). With none, it's the
  repository's default branch. The repository must have a `duckstruct.toml` at its top.

`ds add` writes one in and fetches it:

```bash
ds add shapes --path ../shapes
```

```bash
ds add text --git https://github.com/someone/text.git --tag v1.2.0
```

### Fetching and `duckstruct.lock`

`ds run`, `ds test` and `ds compile` fetch git dependencies that aren't here yet, with the
`git` command, so they reach private repositories as `git` does (your keys and credentials).
Each commit is kept once, under the cache folder (`~/.cache/duckstruct/git` on Linux,
`~/Library/Caches/duckstruct/git` on macOS, or `$DUCKSTRUCT_CACHE/git`).

Building writes `duckstruct.lock` beside `duckstruct.toml`: the commit each git dependency's
tag, branch or `rev` came to. Keep it with the project, as builds then use the same commits
everywhere, also after a branch or a tag moves. To move on:

- `ds update` asks each repository again, and `ds update text` only for `text`.
- `ds fetch` fetches what the lockfile names without building, such as before working
  offline. `ds check` and editors never fetch: they say to run `ds fetch`.

Path dependencies aren't locked: they're whatever is in their folder.

### Two packages, one repository

When the project and a dependency (or two dependencies) use the same repository, they must
agree on its commit: a build has one copy of each repository. Version tags are the exception.
Asked for `v1.2.0` by one and `v1.4.1` by another, both get `v1.4.1`, the highest that
anyone asked for, if the major version is the same (`v1` here). Tags of different major
versions, or a tag and a branch, are an error that names both.

## Traits and their methods

A module's traits, and its `impl`s of them, work in the files that use it. To call a
trait's methods, import the trait:

```duckstruct nocheck
// lib/shapes.ds
pub enum Shape { Circle { r: number }, Square { side: number } }

pub trait Area { f area(self): number }

impl Area for Shape {
  f area(self) = match self {
    Shape::Circle { r } => square(r) * 3,
    Shape::Square { side } => square(side),
  }
}

f square(x) = x * x

pub f ring(outer, inner) = square(outer) - square(inner)
```

```duckstruct nocheck
// src/main.ds
use root::lib::shapes::{ Shape, Area, ring }

print(ring(3, 2))                          // 5
print(Shape::Circle { r: 2 }.area())       // 12
print(Shape::Square { side: 3 }.area())    // 9
```

A trait's methods can be called where the trait is in scope:

- the file's own traits;
- the [prelude](../reference/prelude/)'s traits, which give arrays methods like `find`;
- the traits the file imports.

It doesn't matter which module the `impl` is in. A trait you import counts for its
`impl`s anywhere in the program. A type's own methods, written in `impl Shape { ... }`
without a trait (see [A type's own methods and functions](../functions-and-traits/#a-types-own-methods-and-functions)),
need no import: they come with the type. Without the import, calling the method is an error,
and the message says what to import:

```text
error[type::trait_not_in_scope]: `area` comes from trait `Area`, which isn't in scope
 --> src/main.ds:3:7
  |
3 | print(Shape::Circle { r: 2 }.area())
  |       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ `Area` isn't imported here
  |
  = help: import the trait: `use root::lib::shapes::{ Area }`
```

This keeps one module's methods from changing what another file's code means. If two
traits in scope give a type a method with the same name, calling it is an error too
(`type::method_clash`): import only the one you mean.

## Calls into modules

A program is checked and compiled together with the modules it uses. A call into a
module is checked with your arguments, the same as a call to a function in your own
file. So `ring(3, 2)` above is worked out to `5` as the program is compiled.

A mistake that only happens because of what you passed is reported at your call, with
the line in the module where it went wrong:

```text
error[type::operand]: cannot multiply a `string` by a `string`
  --> src/main.ds:3:7
   |
 3 | print(ring("a", 2))
   |       ^^^^^^^^^^^^ in what this call runs
   |
  ::: lib/shapes.ds:12:15
   |
12 | f square(x) = x * x
   |               ----- `*` needs two numbers
13 |
14 | pub f ring(outer, inner) = square(outer) - square(inner)
   |                            ------------- called on the way
```

A mistake in a module's own code is reported once, against the module's file.

In the editor, hovering an imported item shows the module it's from, and go to
definition opens the module's file. On a method call, it goes to the `impl`'s method.

## Builtin modules

Some module names are reserved for the standard library. For example, `file` is
a builtin module, not a local `file.ds` on disk:

```duckstruct
use file::{ read }
use math

print(math::pi)   // 3.141592653589793
```

See the Reference section for what each builtin module has:
[`file`](../reference/file/) for reading and writing files,
[`path`](../reference/path/) for putting paths together and taking them apart,
[`json`](../reference/json/) for parsing and writing JSON,
[`log`](../reference/log/) for lines on stderr with a level and fields, chosen with `LOG`,
[`base64`](../reference/base64/) for bytes as text and back,
[`regex`](../reference/regex/) for finding, splitting and replacing text with patterns,
[`random`](../reference/random/) for random bytes, UUIDs, numbers and shuffles,
[`compress`](../reference/compress/) for gzip, zlib, DEFLATE, and zip and tar archives (native only),
[`crypto`](../reference/crypto/) for SHA-256 and SHA-512, HMACs, and hashing and checking passwords,
[`time`](../reference/time/) for what time it is, dates and times, waiting, or giving up on waiting,
[`task`](../reference/task/) for waiting for whichever of several tasks finishes first,
[`websocket`](../reference/websocket/) for connections that stay open,
[`testing`](../testing/#testing-libraries) for making tests,
[`stats`](../reference/stats/) for means, medians, quantiles, spreads, correlations and histograms,
[`plot`](../reference/plot/) for charts as SVG,
[`gfx`](../reference/gfx/) for drawing shapes and images into pixels and PNGs, and
[`math`](../reference/math/) for mathematical constants, and the `Math` trait's
number methods (`floor`, `round`, `clamp` and others).

## Tips

- Prefer `root::...` for anything that is not adjacent to the entry file.
- Keep module cycles in mind: circular imports are rejected.
