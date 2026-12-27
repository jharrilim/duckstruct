# Workspaces: several projects in one repository

Status: planned. Nothing here is built yet.

## Goal

A web app is at least two programs: a page, compiled to JavaScript, and a server, compiled with
LLVM. They share types and rules, and are changed together. One `duckstruct.toml` at the top of the
repository says which projects it has:

```text
todo/
  duckstruct.toml          # the workspace
  duckstruct.lock          # one, for all of them
  web/duckstruct.toml      # js
  server/duckstruct.toml   # llvm
  shared/duckstruct.toml   # used by both
```

```toml
# duckstruct.toml
[workspace]
members = ["web", "server", "shared"]

[fmt]
width = 120
```

```toml
# server/duckstruct.toml
entrypoint = "src/main.ds"
name = "todo-server"

[target]
backend = "llvm"
link = true

[dependencies]
shared = { path = "../shared" }
```

```bash
ds test            # every project's tests
ds compile         # every program
ds run server      # one of them
```

The language doesn't change, and neither does how a project is compiled: a workspace is several
projects, each still built on its own.

## What works already

Tried on `ec7554b`, with the layout above and no `duckstruct.toml` at the top:

- **Sharing code works.** `use shared::{ Todo, label }` works in both, through a path dependency. A
  struct in `shared` is written as JSON by the server and read with `Todo::decode` in the page, so
  the two can't disagree about what's sent. (The page was run by Node. The server was only type
  checked: there was no LLVM 22 to build it with.)
- **Each project has its own backend.** `ds check` uses the nearest `duckstruct.toml`.
- **Using the wrong module is found.** If `shared` uses `os`, compiling `web` says "`os`, which
  `shared` uses, can't be compiled to JavaScript".
- **`ds run web`** takes a folder, so choosing a project needs no new flag.

What doesn't:

| | Now |
|---|---|
| A `duckstruct.toml` with only `[workspace]` | `missing field entrypoint`, from `ds run`, `ds compile`, `ds fetch` and `ds add` |
| `[workspace]` beside an `entrypoint` | Ignored without a word |
| `[fmt]` at the top | Not used in the projects: only the nearest `duckstruct.toml` is read |
| Hover and go to definition, with the top folder open in VS Code | Fail for a dependency's names once the top has a `duckstruct.toml`: the language server takes the open folder's before the nearest |
| `duckstruct.lock` | One for each project, so `web` and `server` can use different commits of one repository |
| Checking `shared` | For one backend, so a mistake for the other isn't seen until something that uses it is built |
| A git dependency on a repository that's a workspace | `missing field entrypoint` |

## Decisions

| | Chosen | Instead of |
|---|---|---|
| **The top manifest** | only a workspace | also a project, as Cargo allows |
| **Members** | a list of folders | globs; finding every `duckstruct.toml` |
| **Using a member** | a path dependency, as now | members seeing each other without saying so |
| **Choosing one** | its folder: `ds run server` | `-p server` |
| **Lockfile** | one, at the top | one for each project |
| **Output** | each project's own `output/` | one at the top |
| **Settings** | `[fmt]` and `[profile]` at the top, which a member can change key by key | only in one place |
| **Code for both backends** | `kind = "modules"` | working it out from what uses it |

- **The top is only a workspace.** `[workspace]` with an `entrypoint`, `[target]`, `[dependencies]`
  or anything else of a project's is an error. Then `ds test` at the top can only mean all of them.
  It can be allowed later; taking it away couldn't.
- **Members are listed.** The error for a folder that's gone, or has no `duckstruct.toml`, can name
  the line to change. A project inside the folder that isn't listed isn't a member, and works as it
  does now: a repository's `examples/` needn't join. A member is inside the workspace's folder, as
  it's found by looking up from the member, and isn't a workspace itself.
- **A member says what it uses.** `web` can't use `server` by accident, and a member reads the same
  outside a workspace. Projects need no unique names, as their folders tell them apart.
- **One lockfile, so one commit of each repository.** `shared` is built into both programs, and the
  two sides of a protocol should agree on the library that reads it. The cost: two members that ask
  for different major versions of a repository is an error, though they're separate programs.
- **Output stays with each project.** It's the least change, and what a build can use again is
  already in one cache for the user.

## How it works

### Reading manifests

`Manifest` keeps its `entrypoint: String`, so its 20 or so callers don't change. Beside it, in
`compile::manifest`:

```rust
pub struct Workspace { pub root: PathBuf, pub members: Vec<PathBuf>, /* fmt, profile */ }

/// What a `duckstruct.toml` is.
pub enum Kind { Project(Manifest), Workspace(Workspace) }

/// The workspace that lists the project in `project`, looking up from it.
pub fn workspace_of(project: &Path) -> Result<Option<Workspace>, String>;
```

- `load_manifest` of a workspace fails with what to do: "this is a workspace: name one of its
  projects (`web`, `server`, `shared`)".
- `find_manifest_dir` finds either. A new `find_project_dir` finds only a project, and stops at a
  workspace: a file at the top, in no member, is a file on its own. `ds fmt` keeps the first, as the
  top's `[fmt]` applies there. The rest move to the second.
- `workspace_of` stops at the first workspace above, whether or not it lists the project.
- `fmt_settings`, `opt_level` and `debug_info` start from the workspace's sections, and the member's
  keys go over them.

### The lockfile

This is the part that can go wrong. `write_lock` writes exactly what was walked, and the walk starts
from one project. With the lockfile only moved, building `web` would drop the server's entries, and
building `server` the page's. So:

1. The walk starts from **every member**. (`walk` has a queue already: it starts with more in it.)
   `ds fetch`, `ds update` and `--locked` always do this, from the top or from any member.
2. A build of one member first walks **that member alone** against the lockfile, without fetching.
   If all it needs is locked and here, that's the graph, and nothing is written. A build of `web`
   then doesn't read the server's dependencies, or fail for a mistake in them.
3. Otherwise it does 1, writes the lockfile, and does 2 again.

`ds check` only does 2's walk, and never fetches, as now. A lockfile in a member's own folder isn't
read; `ds fetch` says it can be deleted.

### Reusing builds

A stamp (`fingerprint.rs`) has the workspace's `duckstruct.toml` and lockfile in what was read, and
the workspace's folder in the key, so joining or leaving one is another build. The settings that
matter are in the key already.

### Commands

| | At the top | In a member, or given its folder |
|---|---|---|
| `ds compile` | every program, in the order listed; its path becomes optional, as `ds run`'s is | that one |
| `ds test` | every member's tests, and one count | its tests |
| `ds run`, `ds debug` | an error that lists the programs | runs it |
| `ds fmt` | every `.ds` file in the folder, as now | its files |
| `ds fetch`, `ds update` | the workspace's dependencies | the same |
| `ds add` | an error: say it in a member | adds to that member |
| `ds init web` | makes `web`, and adds it to `members` | |

`ds init --workspace` makes a new one. When one member doesn't compile, the others are still built,
and the status is 1.

### Code for both backends

`shared` isn't a program, so `ds compile` has nothing to write for it, and one `backend` is wrong
for it. `kind = "library"` is taken: that's a shared library for C.

```toml
# shared/duckstruct.toml
entrypoint = "src/lib.ds"

[target]
kind = "modules"
```

- It's for other projects to use. `ds compile` checks it and writes nothing, and `ds run` is an
  error.
- It's for both backends, unless it gives a `backend`. `ds check`, and so the editor, reports what's
  wrong for either, once when it's wrong for both.
- `ds test` runs its tests on both, and says so if this `ds` was built without LLVM. Pure code must
  agree on the two ([targets.md](targets.md)), and this is where a project finds out.

It's useful outside a workspace too, for a package others use from git.

## The page and its server

The steps above give a workspace, but not one command to work on an app with. The server can send
the page's output today, by reading `web/output/js/index.js`. Two things are missing:

1. **Building the page first.** `ds run server` should build `web` when it has changed:
   ```toml
   # server/duckstruct.toml
   needs = ["../web"]
   ```
   These are built before this one, as `ds compile` builds them, and if one fails this one isn't
   built. An unchanged one costs a look at its stamp. The JavaScript is the same for both profiles,
   so it doesn't matter which the server is built with.
2. **Finding it.** A path is from where the server was started, so it works from the top and not
   from `server/`, and a deployed server needs the files beside it. Putting them in the program
   fixes both, and keeps a server one file. That's a feature of its own (what names a file, what
   type it has, how it works in JavaScript), and gets its own design.

Rebuilding on save, and reloading the page, come after both.

## Steps

Each can be merged on its own.

1. **The editor finds the nearest project.** In `dscode/server/src/server.ts`,
   `duckstructProjectRootForFile` drops its first loop. It's wrong now for any project inside
   another, so it needn't wait.
2. **`[workspace]` is read.** `manifest.rs`, and the commands in `crates/cli/src/commands/`: every
   member built and tested from the top, `[fmt]` and `[profile]` shared, and the errors above.
3. **One lockfile.** `deps.rs`, `fetch` and `add`, and the stamps in `lib.rs`. Steps 2 and 3 are
   released together, or projects get lockfiles that are then ignored.
4. **`kind = "modules"`.** `manifest.rs`, `check.rs`, `test.rs`, `compile.rs`.
5. **`ds init`** in a workspace, and `--workspace`. `examples/todo-app`: a page, a server and what
   they share. (`tests/examples.rs` looks for `"llvm"` in an example's own manifest to know when to
   skip it, so it has to look in the members'.) The CLI and Modules and Imports pages, and a guide.
6. **`needs`.**
7. **A folder of a git repository** as a dependency (`dir = "shared"`), already in
   [dependencies.md](dependencies.md)'s "Later": a workspace's packages are of no use to other
   repositories without it. Until then, the error for one says it's a workspace.

### Tests

`tests/cli_workspace.rs`, with repositories made in it as `cli_deps.rs` does. What's most likely to
break:

- Building `web` keeps the server's entries in the lockfile, and the other way around.
- A member whose dependencies are locked and here builds while another member's manifest is broken.
- `--locked` fails when any member's dependencies changed.
- Changing `[profile.dev]` at the top, or adding a member to the list, builds that member again.
- A project inside the folder that isn't listed uses its own lockfile and settings.
- A file at the top, in no member, runs on its own.
- `ds test` at the top fails if one member fails, and runs the others.
- `use os` in a `kind = "modules"` project is an error in `ds check`, and not with
  `backend = "llvm"`.

## Later

- **`[workspace.dependencies]`**, so a git dependency's version is written once:
  `text = { workspace = true }`. The lockfile already keeps members on one commit, so this only
  saves typing.
- **Globs** in `members`.
- **Building members at the same time.**

## To decide

1. **Is the top only a workspace?** Allowing a project there too suits a server with a `web/` folder
   inside it, but `ds run`, `ds test` and `ds compile` at the top then each need a rule for which
   they mean.
2. **`needs`, or putting files in the program first?** `needs` is small. Files in the program may
   turn out to include it: a program that has a page's output in it has to build the page.
3. **The word `modules`.** `kind = "library"` would be the natural one, and is taken by libraries
   for C.
