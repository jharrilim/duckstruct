# Workspaces: several projects in one repository

Status: planned. Nothing here is built yet.

## Goal

A web app is at least two programs: a page, compiled to JavaScript, and a server, compiled with
LLVM. They share types and rules, are changed together, and the server sends the page. As in Rust,
the project at the top can list others inside it, and depend on them:

```text
todo/
  duckstruct.toml          # the server, and the workspace
  duckstruct.lock          # one, for all of them
  src/main.ds
  web/duckstruct.toml      # the page
  web/src/main.ds
  shared/duckstruct.toml   # used by both
  shared/src/lib.ds
```

```toml
# duckstruct.toml
entrypoint = "src/main.ds"
name = "todo"

[target]
backend = "llvm"
link = true

[workspace]
members = ["web", "shared"]

[dependencies]
shared = { path = "shared" }
web = { path = "web", artifact = "js" }
```

```duckstruct nocheck
// src/main.ds
use shared::{ Todo }
use web
use http::{ Server, Request, json, send, text }

f page(req: Request) = match web::file(req.param("file")) {
  Option::Some { value } => send(200, value.body, value.kind),
  Option::None => text(404, "not found"),
}

Server {}
  .get("/api/todo", f(req: Request) = json(200, Todo { id: 1, text: "milk" }))
  .get("/:file", page)
  .listen("127.0.0.1:8080").await?
```

```bash
ds run               # builds the page, then the server with it inside, and runs it
ds test --workspace  # every project's tests
```

What `ds compile` makes is one file to deploy, with the page in it.

## What works already

Tried on `ec7554b` and `59991c9`. This machine had no LLVM 22, so native programs were only type
checked; pages were run by Node.

- **Sharing code.** `use shared::{ Todo, label }` works in both programs, through a path dependency.
  A struct in `shared` is written as JSON by the server and read with `Todo::decode` in the page, so
  the two can't disagree about what's sent.
- **Each project has its own backend.** `ds check` uses the nearest `duckstruct.toml`.
- **A page's modules in a server.** `use web::list::{ Item }` gives a native program what's in
  `web/src/list.ds`, compiled for it, if that uses nothing of the browser's.
- **`ds run web`** takes a folder, so choosing a project needs no new flag.

What doesn't:

| | Now |
|---|---|
| `[workspace]` | Ignored without a word |
| `use web`, the page's entry file | An error in a native program if it uses `browser`. If it doesn't, its statements run: the page starts in the server |
| `[fmt]` at the top | Not used in the projects inside: only the nearest `duckstruct.toml` is read |
| Hover and go to definition, with the top folder open in VS Code | Fail in a project inside for its dependencies' names: the language server takes the open folder's `duckstruct.toml` before the nearest |
| `duckstruct.lock` | One for each project, so two can use different commits of one repository |
| Checking `shared` | For one backend, so a mistake for the other isn't seen until something that uses it is built |

## Decisions

| | Chosen | Instead of |
|---|---|---|
| **The top** | a project, with `[workspace]` in its manifest | a manifest of another kind, only for a workspace |
| **Members** | a list of folders | globs; finding every `duckstruct.toml` |
| **Using a member** | `[dependencies]`, as now | members seeing each other without saying so |
| **Using what a member builds** | a dependency with `artifact = "js"`, then `use web` | a step before the build, and reading files when the server runs |
| **Commands at the top** | the top project; `--workspace` for all | all of them |
| **Choosing one** | its folder: `ds run web` | `-p web` |
| **Lockfile** | one, at the top | one for each project |
| **Settings** | `[fmt]` and `[profile]` at the top, which a member can change key by key | only in one place |
| **Code for both backends** | `kind = "modules"` | working it out from what uses it |

- **The top is a project.** There's one kind of `duckstruct.toml`, and `entrypoint` stays required.
  `[workspace]` is one more optional section, so nothing that reads a manifest has to ask which kind
  it has. Commands mean what they do in Cargo when there's a package at the top.
- **Members are listed.** The error for a folder that's gone, or has no `duckstruct.toml`, can name
  the line to change. A project inside the folder that isn't listed isn't a member, and works as it
  does now: a repository's `examples/` needn't join. A member is inside the top's folder, as the
  workspace is found by looking up from it, and has no `[workspace]` of its own.
- **A member says what it uses.** Being a member gives no names. A project reads the same outside a
  workspace, and needs no unique name, as its folder tells it apart.
- **One lockfile, so one commit of each repository.** `shared` is built into both programs, and the
  two sides of a protocol should agree on the library that reads it. The cost: two members that ask
  for different major versions of a repository is an error, though they're separate programs.
- **Output stays with each project,** in its own `output/`. What a build can use again is already in
  one cache for the user.

## Importing what another project builds

Rust has two kinds of this. A dependency is a library, compiled into the program. An
[artifact dependency](https://doc.rust-lang.org/cargo/reference/unstable.html#artifact-dependencies)
(`artifact = "bin"`, with a `target` of its own) is built first, as a program for its own target, and
the program that depends on it gets the file. A page in a server is the second:

```toml
web = { path = "web", artifact = "js" }
```

| | Without `artifact` | With `artifact = "js"` |
|---|---|---|
| `use web` | its entry file, compiled into this program | **what `web` builds to** |
| `use web::list::{ Item }` | `web/src/list.ds`, compiled into this program | the same |

So the server can use the page's own types too. Nothing is lost by taking the name `web`: a page's
entry file is a program, and importing it would run it.

**It's written in the manifest**, rather than worked out from `web` having another backend. Then what
`use web` means is said in the project that uses it, and doesn't change with a line in another's.

### What `use web` gives

A module the compiler makes, the same for every artifact:

```duckstruct nocheck
/// One of the files a project builds to.
pub struct File { path: string, kind: string, body: bytes }

pub f files(): [File]
pub f file(path: string): Option<File>
```

`path` is from the folder it's built to (`index.js`), and `kind` is its media type, as
`mime::type_of` says it. The files are all that `ds compile web` writes there: `index.js`, its
[workers](browser.md), and its `[packages]` that are files.

The bytes are in the program, so where it's started from doesn't matter. `examples/todo-page` is
110 KB of JavaScript.

**The checker mustn't know the bytes.** A module like this was written by hand, as a byte literal of
`examples/todo-page`'s output. A program using it gave the same bytes back (by SHA-256), and one with
a 1 MB literal was checked in 0.05 s. But the checker works values out: it warned that
`Option::None` can't happen for `web::file("index.js")`, and for an empty file, `body()[0]` was an
error. Whether a server compiles would depend on what its page last came to. So the module's
functions get the list from a built-in with a type and no known value, as the standard library's do.

That also means **`ds check` and the editor never build the page**. They need the module's types,
which are always the same.

### The page's other files

A page is HTML and CSS too, and `examples/todo-page/index.html` isn't in its output. `web` says which
folder has them:

```toml
# web/duckstruct.toml
public = "public"
```

`ds compile` copies what's in it beside `index.js`, so it's all in one folder to deploy as it is, and
all in `web::files()`. Two files of one name are an error.

### How it's built

1. `ds` builds each artifact the program uses, before looking at whether the program's own last build
   can be used again. The artifact's last build is, if nothing in it has changed.
2. It's built into the using project's output (`output/artifacts/web/`), not `web/output`: `web` may
   be a git dependency, whose checkout is shared and not to be written in.
3. Its files are among what the server's build read, so a change to the page is another build of the
   server.
4. `web`'s own dependencies come from the using project's graph and lockfile. (`parse_modules` asks
   `deps::graph` for the project it's compiling: it's given one instead.)
5. Mistakes in the page are shown as the page's, with its paths, and the server isn't built.

A project that comes to need its own artifact is an error that names the projects on the way around.
Only `"js"` is allowed at first, for a dependency whose `backend` is `js`. A native program inside
another has no use yet.

## How the workspace works

### Reading manifests

`Manifest` gets `workspace: Option<toml::Value>`, read when it's needed as `[dependencies]` is. The
20 or so callers of `load_manifest` and `find_manifest_dir` don't change: the nearest manifest is
still the project. A new `compile::workspace` has:

```rust
/// The folder of the project whose `[workspace]` the project in `project` is in: itself, or one
/// above that lists it.
pub fn root_of(project: &Path) -> Result<Option<PathBuf>, String>;
/// The folders of the projects in it, the top one first.
pub fn projects(root: &Path) -> Result<Vec<PathBuf>, String>;
```

`root_of` stops at the first `[workspace]` above, whether or not it lists the project. `fmt_settings`,
`opt_level` and `debug_info` start from the top's sections, and the member's keys go over them.

### The lockfile

This is the part that can go wrong. `write_lock` writes exactly what was walked, and the walk starts
from one project. With the lockfile only moved, building `web` would drop the server's entries, and
building the server would drop those of any member it doesn't use. So:

1. The walk starts from **every project** in the workspace. (`walk` has a queue already: it starts
   with more in it.) `ds fetch`, `ds update` and `--locked` always do this, from any of them.
2. A build of one project first walks **that project alone** against the lockfile, without fetching.
   If all it needs is locked and here, that's the graph, and nothing is written. The build then
   doesn't read other members' dependencies, or fail for a mistake in them.
3. Otherwise it does 1, writes the lockfile, and does 2 again.

`ds check` only does 2's walk, and never fetches, as now. A lockfile in a member's own folder isn't
read; `ds fetch` says it can be deleted.

### Reusing builds

A stamp (`fingerprint.rs`) has the top's `duckstruct.toml` and lockfile in what was read, and the
workspace's folder in the key, so joining or leaving one is another build. The settings that matter
are in the key already.

### Commands

| | In the top project | With `--workspace` |
|---|---|---|
| `ds compile` | the top project; its path becomes optional, as `ds run`'s is | every program, in the order listed |
| `ds test` | the top project's tests | every project's, and one count |
| `ds run`, `ds debug` | runs the top project | |
| `ds fmt` | every `.ds` file in the folder, as now | |
| `ds fetch`, `ds update` | the whole workspace's dependencies | |
| `ds add` | adds to the top project | |
| `ds init web` | makes `web`, and adds it to `members` | |

In a member, or given its folder, each is about that member. `--workspace` works from any of them.
When one doesn't compile, the others are still built, and the status is 1.

`ds test` changes: it looks through the whole folder now, so it finds members' tests too. It will
leave listed members out without `--workspace`. Projects that aren't listed are still found, so
nothing changes for a repository without a `[workspace]`.

### Code for both backends

`shared` isn't a program, so `ds compile` has nothing to write for it, and one `backend` is wrong for
it. `kind = "library"` is taken: that's a shared library for C.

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

## Steps

Each can be merged on its own. Steps 2 and 3 are released together, or projects get lockfiles that
are then ignored. Artifacts don't need a workspace, so 5 can come before 2.

1. **The editor finds the nearest project.** In `dscode/server/src/server.ts`,
   `duckstructProjectRootForFile` drops its first loop. It's wrong now for any project inside
   another.
2. **`[workspace]` is read.** `workspace.rs`, `manifest.rs`, and `--workspace` in
   `crates/cli/src/commands/`. `[fmt]` and `[profile]` are shared.
3. **One lockfile.** `deps.rs`, and the stamps in `lib.rs`.
4. **`kind = "modules"`.** `manifest.rs`, `check.rs`, `test.rs`, `compile.rs`.
5. **`artifact = "js"`.** `deps.rs` reads it and keeps it in the graph, `modules.rs` gives the made
   module for the dependency's name, `lib.rs` builds artifacts first, and both backends get the
   built-in that has the bytes.
6. **`public`.** `manifest.rs`, `lib.rs`.
7. **`ds init`** in a workspace. `examples/todo-app`, as at the top of this page. (`tests/examples.rs`
   looks for `"llvm"` in an example's manifest to know when to skip it, which works, as the top is
   the server.) The CLI and Modules and Imports pages, and a guide.

### Tests

`tests/cli_workspace.rs`, with repositories made in it as `cli_deps.rs` does, and
`tests/cli_artifacts.rs`. What's most likely to break:

- Building `web` keeps the server's entries in the lockfile, and the other way around.
- A member whose dependencies are locked and here builds while another member's manifest is broken.
- `--locked` fails when any member's dependencies changed.
- Changing `[profile.dev]` at the top, or adding a member to the list, builds that member again.
- A project inside the folder that isn't listed uses its own lockfile and settings.
- `ds test --workspace` fails if one member fails, and runs the others.
- `use os` in a `kind = "modules"` project is an error in `ds check`, and not with
  `backend = "llvm"`.
- Editing the page, or a module of `shared` that only the page uses, builds the server again. With
  nothing changed, neither is built.
- `web::file("index.js")` is byte for byte what `ds compile web` writes, with bytes of every value in
  a file of `public`.
- `ds check` of the server works, with no warning, when the page was never built, and when it doesn't
  compile.
- An artifact that's a git dependency leaves its checkout as it was.

## Later

- **Building again on save**, and reloading the page.
- **`[workspace.dependencies]`**, so a git dependency's version is written once:
  `text = { workspace = true }`. The lockfile already keeps members on one commit, so this only
  saves typing.
- **A folder of a git repository** as a dependency (`dir = "shared"`), already in
  [dependencies.md](dependencies.md)'s "Later". Until then others can depend only on the project at
  the top.
- **A top that isn't a project**, as Cargo's virtual workspaces, for a repository with no main one.
- **Globs** in `members`, and building members at the same time.
- **Smaller JavaScript**, and compressed copies for a server to send.

## To decide

1. **`artifact = "js"`, or `use web` meaning the build whenever `web` is for the browser and this
   program isn't?** The second is a word less to write, and the first says what happens.
2. **`public`, the name and whether it's first.** Without it a server has to hold the page's HTML
   itself, with `html(200, "...")`.
