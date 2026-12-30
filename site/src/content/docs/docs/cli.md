---
title: CLI Reference
description: Commands and configuration for the ds compiler.
---

The Duckstruct compiler is the `ds` command. To get it, see
[Install `ds`](../../guide/quickstart/#1-install-ds).

## Common commands

### `ds init [path]`

Creates a new project in the given directory (or the current directory):

- `duckstruct.toml`
- `src/main.ds`
- `.gitignore`

In the folder of a [workspace](../workspaces/), it's added to the workspace's `members` too.

It never overwrites a file. If the directory already has a `duckstruct.toml`, `ds init` fails
and changes nothing. Otherwise, a `src/main.ds` or `.gitignore` that's already there is left as
it is; if you have your own `.gitignore`, add `output/` to it to ignore what's compiled.

### `ds compile [path]`

Compiles a `.ds` file or a project directory; without a path, the project you're in. With
`--workspace`, every project in its [workspace](../workspaces/).

- If `<path>` is inside a project (a directory containing `duckstruct.toml`),
  Duckstruct uses the manifest to choose the entrypoint and output location.
- Compilation includes type checking; failures print human-readable
  diagnostics.

Default project output locations:

- JavaScript: `output/js/index.js` (unless `output` is set in `duckstruct.toml`), with the project's
  [workers](../reference/browser/#workers), [packages](../calling-javascript/#packages) and
  [`public` files](#in-a-page) beside it
- LLVM: `output/llvm/index.ll` (when configured)

A native program is built with the [release profile](#profiles), optimized to run fast.
`ds compile --dev` builds it with the dev profile instead, into `output/llvm-dev/`, beside
the release build.

`ds compile --target js` or `--target llvm` builds for that, whatever the project is for: a program that's native
and in a page has one of each.

`ds compile --incremental` optimizes it too, but [keeps what it can for the next
build](#incremental-builds), in `output/llvm-incremental/`.

Aliases: `ds c`, `ds build`

### `ds run [path]`

Compiles a program and runs it. `path` is a `.ds` file or a project's directory; without
one, it's the project you're in.

```bash
ds run                       # the current project
ds run hello.ds              # one file
ds run --target llvm         # as a native program, whatever the project is for
ds run . -- one two          # with arguments for the program
ds run --release             # optimized, as `ds compile` builds it
```

A project runs as what it's built for: the native program, or JavaScript, which
[Node](https://nodejs.org) runs. A file on its own is built as a native program if this `ds`
can. You see only what the program prints, and its exit status is the program's.
What follows `--` is the program's own: a native one reads it with
[`os::args`](../reference/os/#args).

A native program is built with the [dev profile](#profiles), which compiles several times
faster than `ds compile` does; `--release` builds it as `ds compile` does, and
`--release --incremental` makes [building it again](#incremental-builds) quick.

### `ds debug [path]`

Builds a native program with [debug info](#debugging) and starts gdb or lldb on it, with
the scripts loaded that show its values as `print` writes them.

```bash
ds debug                     # the current project, in gdb (lldb on macOS)
ds debug --lldb              # in lldb
ds debug . -- one two        # with arguments for the program
ds debug --release           # optimized, as `ds compile` builds it
```

It's built with the dev profile, as `ds run` does, and as a native program whatever the
project is for. Which debugger: the one asked for with `--gdb` or `--lldb`, or else lldb on
macOS and gdb elsewhere, whichever is on the `PATH`.

What it builds goes in the project's `output/run-dev` (or `output/run-release`), or the
user's cache directory for a file on its own.

`--debug` gives a native program [debug info](#debugging), as it does for `ds compile` and
`ds test`.

### `ds test [path]`

Runs tests: see [Testing](../testing/). With `--workspace`, those of every project in the
[workspace](../workspaces/).

### `ds bench [path]`

Times the project's benchmarks: see [Benchmarking](../benchmarking/). It builds native programs with the
`release` profile, whatever the project is for, so it needs a `ds` built with LLVM. `--dev` builds with `dev`, and
`--workspace` is as for `ds test`. `--save <name>` keeps them, and `--against <name>` says [what a change
did](../benchmarking/#before-and-after-a-change).

### `ds fmt [paths]`

Formats `.ds` files in place, so everyone's code is laid out the same way. With
no paths, it formats the whole project (or the current directory, outside one).
A directory means every `.ds` file in it, except in hidden directories and
`node_modules`.

```bash
ds fmt                # the whole project
ds fmt src/main.ds    # one file
ds fmt --check        # change nothing; list unformatted files and fail if any
```

Use `ds fmt --check` in CI. A file with syntax errors is reported and left as it
is, and the others are still formatted.

Formatting changes only how code looks: the result is checked to be the same
program before it's written. A few things are up to you, and stay as you wrote
them:

- A `{ ... }` stays over several lines if its first item or statement is on a
  line of its own. Start it on the same line to have it joined up when it fits.
- A chain of two or more method calls written with each on its own line stays so.
- So does an `if` written with each branch on its own line, when every line fits.

Two settings go in the `[fmt]` section of [`duckstruct.toml`](#duckstructtoml).

Editors can format text that isn't saved yet: `ds fmt -` reads stdin and writes
stdout, and `--stdin-path <file>` says which file it is, to find its project's
settings.

### `ds add <name>`

Adds a dependency to the project's `duckstruct.toml` and fetches it: `--path <folder>`, or
`--git <url>` with `--version`, `--tag`, `--branch` or `--rev`. If it can't be fetched, the manifest is
left as it was. See [Dependencies](../modules-and-imports/#dependencies).

### `ds fetch`

Fetches the git dependencies that aren't here yet, and writes `duckstruct.lock`. Building
does this too; `ds fetch` is for before working offline, or after checking a project out.

### `ds update [names]`

Moves git dependencies on, and writes the new commits to `duckstruct.lock`: a `version` to
the newest release of its major version, a branch to where it is now. All of them, or only
those named.

### `--locked` and `--offline`

For `ds run`, `ds test`, `ds bench`, `ds compile` and `ds fetch`. `--locked` fails rather than change
`duckstruct.lock`, as a CI build should when the lockfile wasn't kept with a change to the
dependencies. `--offline` fetches nothing: a dependency that isn't in the cache is an error.

### `ds skill`

Teaches a coding agent the language. `ds skill install` writes a
[skill](https://agentskills.io) to `duckstruct/SKILL.md` in a skills folder: a syntax
cheatsheet, the common commands and links to these docs.

```bash
ds skill install                      # .claude/skills, in the current directory
ds skill install --user               # ~/.claude/skills, for all your projects
ds skill install --dir .agents/skills # another agent's skills folder
ds skill show                         # print it instead
```

A skill that's there and differs, from an older `ds` or with your own edits, is left as it
is; `--force` replaces it.

### `ds check`

This command is intended for editor integrations: it prints **LSP-style JSON**
diagnostics and requires `--json`.

For day-to-day use, prefer `ds run` or `ds compile`, which show errors to read.

### `ds ide ...`

IDE support commands used by the VS Code extension / language server.

### `ds` (no subcommand)

Running `ds` with no subcommand starts the REPL.

### `ds --eval "<source>"`

Typecheck and evaluate a small snippet, printing an inferred type string.

## Profiles

A native program is built for one of two profiles, which decide how much LLVM optimizes it:

| Profile | Used by | Optimizes | |
|---|---|---|---|
| `dev` | `ds run`, `ds test`, `ds compile --dev`, `ds bench --dev` | `none` | Compiles fast: a large program in a fraction of the time |
| `release` | `ds compile`, `ds run --release`, `ds test --release`, `ds bench` | `full` | Runs fast: what you ship |

A program does the same whichever it's built with. A dev build runs slower, most of all in
code that does a lot of small steps, like reading and writing JSON (around three times
slower), and its backtraces have more in them, as nothing is folded into what calls it.

Change what a profile does in [`duckstruct.toml`](#duckstructtoml):

```toml
[profile.dev]
optimize = "full"   # "none" (the default for dev) or "full"
```

JavaScript is built the same way for both.

### Incremental builds

A large program takes a while to optimize, all over again after each edit. With `--incremental` it's
optimized in parts that are kept, and only those an edit changes are made again:

```bash
ds compile --incremental .
ds run --release --incremental
ds test --release --incremental
```

A server that takes 6.5 seconds to build whole takes about 2 after an edit. The program does
the same, but can run a little slower, 1 to 2% for the example servers, so ship what `ds compile` builds without it.

The parts are kept in the cache folder (`~/.cache/duckstruct/units` on Linux,
`~/Library/Caches/duckstruct/units` on macOS, or `$DUCKSTRUCT_CACHE/units`), and removed once
no build has used them for 30 days. A small program, a library, and one that links
[C libraries](../calling-c/) of its own are optimized whole all the same. It can't be used with `--dev` or `--debug`.

## Debugging

A native program built with `--debug` (`ds compile --debug`, `ds run --debug`,
`ds test --debug`) has debug info: DWARF that says where in the source each function and
each line of machine code is, and what its variables are. With it, a debugger or a profiler
shows a program's own names, files, lines and values:

```bash
ds compile --dev --debug
gdb output/llvm-dev/shapes
```

```text
(gdb) break shapes.ds:3
Breakpoint 1 at 0x158f4: file shapes.ds, line 3.
(gdb) run
Breakpoint 1, shapes::area (w=3, h=4) at shapes.ds:3
3	  a + 0
(gdb) info locals
a = 12
(gdb) bt
#0  shapes::area (w=3, h=4) at shapes.ds:3
#1  0x0000555555569b67 in ds_top () at main.ds:25
#2  0x00005555555699e9 in main ()
(gdb) up
(gdb) print input
$1 = {h = 4, label = 0x55555557bb98 "box", w = 3}
```

- **Functions go by their names in the source**: `area`, or `shapes::area` for a module's.
  The top level is `main`, or `ds_top` when it awaits; a closure has its compiled name.
- **Lines and columns are in characters**, as in the compiler's own messages.
- **The standard library's code has its source too.** Its modules and the prelude aren't
  files of their own, so a debug build writes them beside it, into `index-sources/`, for the
  debugger to show when you step into `json::parse`.
- **lldb, `perf` and `addr2line`** read the same info. The C runtime linked in is built with
  `-g` too.
- **Backtraces say where each frame was**, and name the functions inlined into each, when a
  program fails: it reads its own debug info then (on Linux; see
  [Where a program stopped](../errors/#where-a-program-stopped)). Debug info doesn't change
  what the program does until it fails.

### Variables

A function's parameters and `let`s, its loop's names, what a `match` binds and what a
closure captures are its variables; the top level's `let`s can be printed from anywhere.
Each is shown as the type it is in memory:

With the scripts that come with a debug build loaded (see
[Values as `print` writes them](#values-as-print-writes-them)), values show as `print`
writes them: `[1, 2.5, 3]`, `Option::Some(3)`. Without, or with gdb's `print/r`
or lldb's `frame variable --raw`, each is shown as the type it is in memory:

| A value of | Shows as | |
|---|---|---|
| `number`, `i32`, `u8`, ... | `number` (a double), `i32`, ... | `12` |
| `boolean` | `boolean` | `true` |
| `string` | `string`, a pointer to its text | `0x55... "box"` |
| `bytes` | `bytes`, a pointer to them | `0x55... "\001\002"` |
| a struct | its struct, its fields in the order they're declared | `{w = 3, h = 4, label = ...}` |
| an array | `{data, length}` | `print *xs.data@xs.length` gives `{3, 4, 3}` |
| a closure | a struct of what it captured | `{n = 3}` |
| one of several types (`Option`, `Result`) | its `tag`, and a field for each type it may be | |
| a map | a pointer to its table: `entries` holds the keys and values | `0x55...` |
| a task, a channel | a pointer to the runtime's | `0x55...` |

- **A name given twice in one function** (`let x = ...` again) is one variable, which
  shows the newest.
- **At the line a variable is set on,** it isn't set yet: like C's, its value is whatever
  was there.
- **An optimized build** keeps what it can, and the rest shows as `<optimized out>`.
- **A top-level `let` whose every use was worked out when the program was built** (it's
  only ever asked its `length()`, say) isn't in the program, so the debugger has no such
  variable.
- **Changing a variable** in the debugger doesn't change the program: what it shows is a
  copy.

`debug = "lines"` gives only lines, which is quicker to build.

### Values as `print` writes them

A build with variables (`--debug`, or `debug = "full"`) writes two scripts beside the
program, which make the debuggers show values as `print` writes them:

```text
(gdb) print colors
$1 = [Color::Red, Color::Rgb { r: 3 }]
(gdb) print counts
$2 = ["a": 3, "b": 4]
(gdb) print maybe
$3 = Option::Some(3)
```

- **gdb's is `<program>-gdb.py`**, which gdb loads with the program from a folder it
  trusts. `ds debug` trusts it for you; otherwise, add the line gdb suggests
  (`add-auto-load-safe-path ...`) to `~/.config/gdb/gdbinit`.
- **lldb's is `duckstruct_lldb.py`**, which lldb loads when told:
  `command script import output/llvm-dev/duckstruct_lldb.py`. `ds debug --lldb` does that
  for you. lldb shows a pointer's address before its value, and `NULL` for an empty map.
- **What differs from `print`:** a string's control characters are escaped (`"a\0b\n"`),
  where `print` writes them as they are. An array, a map or a string shows its first 200
  elements or characters, then `...`: gdb's `set print elements` changes how many.
- **A value that's gone** shows as it's laid out: one the program is done with may be freed
  before the end of its function, as values are as soon as nothing will read them again.

Debug info works with either profile. An optimized build folds small functions into their
callers, but the debugger still names them and their lines. A dev build with debug info
is slower, as it compiles all of its code every time, where one without reuses what it
compiled before. So it's off unless asked for. A profile can turn it on:

```toml
[profile.dev]
debug = "full"   # "none" (the default), "lines", or "full": lines and variables
```

A JavaScript build has no debug info: the browser's own tools debug it.

## Targets

The two backends are for two places a program runs:

- **LLVM** builds a native program: a command-line tool or a server. Set
  `backend = "llvm"` (and `link = true` for an executable). With `kind = "library"` it
  builds a [shared library C calls](../calling-c/#building-a-library-c-calls) instead.
- **JavaScript** (the default) is for the browser (see [In a page](#in-a-page)). Node runs it
  too.

Modules that need the system a program runs on, or a C library it's built with,
[`file`](../reference/file/), [`net`](../reference/net/), [`http`](../reference/http/),
[`hid`](../reference/hid/), [`os`](../reference/os/), [`sqlite`](../reference/sqlite/) and [`usb`](../reference/usb/), need a native build. Compiling a program that uses one
to JavaScript is an error:

```duckstruct fails
use file::{ read }

print(read("notes.txt").await?)   // error: `file` can't be compiled to JavaScript
```

[`browser`](../reference/browser/), for what a page has, is the other way round: it needs a JavaScript
build, and using it in a native one is an error.

### In a page

Load the output as a module, which keeps the program's names apart from the page's and those
of its other scripts:

```html
<script type="module" src="index.js"></script>
```

The page's HTML, CSS and images can be built with it. Name the folder they're in:

```toml
public = "public"
```

`ds compile` copies what's in `public/` beside `index.js`, folders and all, but for hidden files. So
`output/js/` is all there is to put on a server, or for [a server of your own](../workspaces/) to have
inside it.

`print` writes to the browser's console. The [`browser`](../reference/browser/) module has the page itself:
its elements and events. A program that uses the page can't be run with `ds run`, which has none. To draw a page yourself, as a game does, use
[`window`](../reference/window/#in-a-page), which is a canvas there.

A page can't be ended as a native program is. Where one would stop with a message, for an
index out of range or a `?` that fails at the top level, a page stops only the code that's
running, as an error nothing catches does in JavaScript. That's the task it's in and the ones
waiting for that, or at the top level what's left of the program. The message is in the console,
and is what `window`'s `error` and `unhandledrejection` events are given. What the code had open
in a `with let` is closed.

## `duckstruct.toml`

Common keys:

```toml
entrypoint = "src/main.ds"

# Used as the executable's name when linking, and a library's (optional)
name = "my-tool"

# Optional: where build artifacts go (default: "output")
output = "dist"

# JavaScript-only: a folder of the page's other files, copied beside its program (optional)
public = "public"

# JavaScript-only: programs built beside the page's own, each to `<name>.js` (optional)
[workers]
counter = "src/counter.ds"

# JavaScript-only: where the packages are that `extern "js" from` names (optional)
[packages]
pond = { file = "js/pond.js" }

[target]
# "js" (default) or "llvm"
backend = "js"

# LLVM-only: link an executable (optional)
link = true

# "program" (default); "library", LLVM-only: a shared library C loads, built with its header
# (see Calling C); or "modules", for other projects to use, built to nothing (see Workspaces)
kind = "program"

[fmt]
# The columns `ds fmt` fits lines in (default: 100, at least 20)
width = 100

# Whether statements end with `;` (default: false, only where one is needed)
semicolons = false

# LLVM-only: how much each profile optimizes, "none" or "full" (see Profiles), and
# what debug info it has, "none", "lines" or "full" (see Debugging)
[profile.dev]
optimize = "none"
debug = "none"

[profile.release]
optimize = "full"

# Other projects this one uses (see Modules and Imports)
[dependencies]
shapes = { path = "../shapes" }
text = { git = "https://github.com/someone/text.git", version = "1.2" }
web = { path = "web", artifact = "js" }  # what it's built to (see Workspaces)
acme.json = { git = "https://github.com/acme/packages.git", dir = "json" }  # `use acme::json`

# Projects in this one's folder that it's worked on with (see Workspaces)
[workspace]
members = ["web"]

# LLVM-only: C libraries an `extern "c" from "..."` block names (see Calling C)
[libraries.moofile]
sources = ["vendor/moofile.c"]
include = ["vendor"]
```
