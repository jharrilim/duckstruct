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
loaded. A local variable or a function can share a module's name: after `::`, the name is the module's.

Each file needs a `use` of its own for the modules it names: one in another file of the program doesn't
count.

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

### Opaque structs

An `opaque struct` can be used anywhere, but only its own module can make one or read its
fields. Other code gets one from the module's functions and uses its methods, so the module
decides what's in it and can change that later. A struct holding a handle that only the
module knows how to use, such as a file of C's (see [Calling C](/docs/calling-c/)), is
usually opaque:

```duckstruct nocheck
// tickets.ds
pub opaque struct Ticket { id: i64, seat: string }

pub f issue(seat: string): Ticket = Ticket { id: 1, seat }

pub trait Shows { f seat(self): string }
impl Shows for Ticket { f seat(self): string = self.seat }
```

```text
error[type::opaque]: a `Ticket` can't be made here
 --> src/main.ds:2:9
  |
2 | let t = Ticket { id: 7, seat: "A1" }
  |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ `Ticket` is opaque
  |
  = help: only the `tickets` module makes one: get it from the module's functions
```

The traits its module implements for it are its methods wherever a `Ticket` goes, without a
`use` of them.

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
text = { git = "https://github.com/someone/text.git", version = "1.2" }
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
- **A git dependency** gives `git` (a URL, or a path to a repository), and at most one of:
  - `version`, such as `"1.2"`: a version tag (`v1.2.0`, or `1.2.0`) from that version up,
    below the next major version (`v2`). It's the lowest that fits, until `ds update` moves it
    to the highest. `"1"` is from `v1.0.0`, and `"1.2.3"` from `v1.2.3`.
  - `tag`: that tag.
  - `branch`: that branch, as it was when first fetched, until `ds update`.
  - `rev`: a commit, all of its hash or the start of it.

  With none, it's the repository's default branch. The package is the repository's
  top, or the folder [`dir`](#several-packages-in-one-repository) names, and has a `duckstruct.toml`.

A release is a version tag in the repository: there's no registry to publish to.

- **`artifact = "js"`**, beside any of those, is for a project that's a web page. Then the name alone
  (`use web`) is what the project is built to, for a server to send: see
  [Workspaces](../workspaces/#a-page-in-its-server).

### Scopes

Names can be grouped, such as by who publishes the packages. `acme.text` in `[dependencies]` is
`text` in the scope `acme`, and `use` writes it with `::`:

```toml
[dependencies]
acme.text = { git = "https://github.com/acme/packages.git", dir = "text", version = "1.0" }
acme.http = { git = "https://github.com/acme/packages.git", dir = "http", version = "1.0" }
```

```duckstruct nocheck
use acme::text::{ wrap }
use acme::http                       // then `http::get(...)`
use acme::text::layout::{ columns }  // layout.ds, beside the package's entrypoint
```

- The scope, like any name, is the project's to choose. It's not registered anywhere.
- A scope isn't a package: `use acme` is an error, as is a name it doesn't have.
- A name in a scope can be a builtin module's: `acme::http` and `http` are different modules.
  Using both whole (`use http` and `use acme::http`) is an error, as each would be `http`:
  import what you need of one by name.

### Several packages in one repository

`dir` says which folder of a git repository a package is in. Each such folder has a
`duckstruct.toml` of its own, and the repository needs none at its top:

```text
packages/
  core/duckstruct.toml
  core/src/lib.ds
  text/duckstruct.toml
  text/src/lib.ds
```

A package uses another of the same repository by its `path`, so both are from the same commit:

```toml
# text/duckstruct.toml
entrypoint = "src/lib.ds"

[dependencies]
acme.core = { path = "../core" }
```

A project that uses several of them gets one commit of the repository. Its version tags are
the whole repository's, so a new tag is a new release of all of its packages, and
`ds update acme::text` moves all of them.

`ds add` writes one in and fetches it:

```bash
ds add shapes --path ../shapes
```

```bash
ds add text --git https://github.com/someone/text.git --version 1.2
```

```bash
ds add acme::text --git https://github.com/acme/packages.git --dir text --version 1.0
```

### Fetching and `duckstruct.lock`

`ds run`, `ds test`, `ds bench` and `ds compile` fetch git dependencies that aren't here yet, with the
`git` command, so they reach private repositories as `git` does (your keys and credentials).
Each commit is kept once, under the cache folder (`~/.cache/duckstruct/git` on Linux,
`~/Library/Caches/duckstruct/git` on macOS, or `$DUCKSTRUCT_CACHE/git`).

Building writes `duckstruct.lock` beside `duckstruct.toml`: the commit each git dependency's
`version`, tag, branch or `rev` came to (and for a `version`, the tag). Keep it with the
project, as builds then use the same commits everywhere, also after a new release, or after a
branch or a tag moves. To move on:

- `ds update` asks each repository again: a `version` goes to the newest release of its
  major version, a branch to where it is now. `ds update text` does it only for `text`.
- `ds fetch` fetches what the lockfile names without building, such as before working
  offline. `ds check` and editors never fetch: they say to run `ds fetch`.

For CI, and anywhere a build mustn't change what it uses:

- `--locked` fails rather than change `duckstruct.lock`: a manifest changed without running
  `ds fetch` (or a build) and keeping the lockfile it wrote.
- `--offline` fetches nothing: what isn't in the cache already is an error.

Path dependencies aren't locked: they're whatever is in their folder. The projects of a
[workspace](../workspaces/) have one lockfile, at its top.

### Two packages, one repository

When the project and a dependency (or two dependencies) use the same repository, they must
agree on its commit: a build has one copy of each repository. Versions are the exception.
Asked for `version = "1.2"` by one and `"1.4"` (or `tag = "v1.4.1"`) by another, both get
the higher, if the major version is the same (`1` here). Different major versions, or a
version and a branch, are an error that names both. This is Go's minimal version selection:
a build uses the lowest versions that satisfy everyone, and nothing newer until you ask.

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
[`unicode`](../reference/unicode/) for the characters, words and direction of text as people read it,
[`regex`](../reference/regex/) for finding, splitting and replacing text with patterns,
[`random`](../reference/random/) for random bytes, UUIDs, numbers and shuffles,
[`compress`](../reference/compress/) for gzip, zlib, DEFLATE, and zip and tar archives,
[`brotli`](../reference/brotli/) for unpacking what Brotli compressed,
[`crypto`](../reference/crypto/) for SHA-256 and SHA-512, HMACs, and hashing and checking passwords,
[`time`](../reference/time/) for what time it is, dates and times, waiting, or giving up on waiting,
[`bench`](../reference/bench/) for [benchmarks](../benchmarking/), and timing your own code,
[`task`](../reference/task/) for waiting for whichever of several tasks finishes first,
[`websocket`](../reference/websocket/) for connections that stay open,
[`testing`](../testing/#testing-libraries) for making tests,
[`stats`](../reference/stats/) for means, medians, quantiles, spreads, correlations and histograms,
[`rows`](../reference/rows/) for many rows of floats, such as embeddings, and their dot products,
[`simd`](../reference/simd/) for a few numbers that a processor works with at once (native only),
[`tensor`](../reference/tensor/) for matrices and other numbers with a shape, and what's worked out with them,
[`plot`](../reference/plot/) for charts as SVG,
[`gfx`](../reference/gfx/) for drawing shapes and images into pixels and PNGs,
[`image`](../reference/image/) for reading and writing PNG and JPEG files,
[`font`](../reference/font/) for measuring text and drawing it from fonts,
[`woff`](../reference/woff/) for unpacking web fonts,
[`audio`](../reference/audio/) for playing sounds, and WAV files,
[`ui`](../reference/ui/) for buttons, choices, menus, text inputs and lists in a window,
[`complex`](../reference/complex/) for complex numbers,
[`big`](../reference/big/) for whole numbers of any size,
[`decimal`](../reference/decimal/) for exact numbers in base 10, such as money,
[`rational`](../reference/rational/) for exact fractions,
[`bigfloat`](../reference/bigfloat/) for floats with as many digits as you ask for, and
[`math`](../reference/math/) for mathematical constants, and the `Math` trait's
number methods (`floor`, `round`, `clamp` and others).

## Tips

- Prefer `root::...` for anything that is not adjacent to the entry file.
- Keep module cycles in mind: circular imports are rejected.
