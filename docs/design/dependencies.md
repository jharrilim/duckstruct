# Dependencies

Status: path and git dependencies built
([jharrilim/duckstruct#52](https://github.com/jharrilim/duckstruct/issues/52)). A registry
and publishing come later. The Modules and Imports page describes it for users.

## Goal

A program can use code someone else wrote, without it being in the standard library:

```toml
[dependencies]
shapes = { path = "../shapes" }
text = { git = "https://github.com/someone/text.git", tag = "v1.2.0" }
```

```duckstruct nocheck
use text::{ wrap }
```

No change to the language: only the loader knows where `text` is.

## Decisions

| | Chosen | Instead of |
|---|---|---|
| **First sources** | a folder (`path`), a git repository (`git`, with `tag`, `branch` or `rev`) | a registry first |
| **Fetching** | the `git` command | a git library in `ds` (gix, git2) |
| **Versions** | Go's minimal version selection, for version tags | Cargo's semver resolver |
| **Lockfile** | `duckstruct.lock`, commits of git dependencies | none; or path dependencies too |
| **Names** | the depending project's key in `[dependencies]` | the dependency's own `name` |
| **A name beside a file** | the dependency | the file; an error |
| **When to fetch** | `ds run`, `ds test`, `ds compile`, `ds fetch`, `ds update`, `ds add` | also `ds check` |

- **Git before a registry.** A git repository is something every library already has, and
  tags are versions. A registry needs hosting, names that someone owns, and `ds publish`:
  it can be a git repository of tarballs and an index later, and resolve to the same thing
  (a folder with a `duckstruct.toml`) for the loader.
- **The `git` command** uses the user's own credentials, SSH keys and proxies, so private
  repositories work with nothing new. A library would make those `ds`'s problem, and is a
  large dependency. The cost: `git` must be installed to fetch (not to build what's fetched).
- **Minimal version selection.** When two packages ask for one repository, they get one
  commit: the same reference, or for version tags (`v1.2.3`) of one major version, the
  highest asked for. It's simple and predictable: the same with or without a lockfile, no
  solver, nothing newer than someone asked for. Different major versions, or a tag and a
  branch, are an error that names both packages. (Cargo allows several majors at once; that
  can come if it's needed, as each package's names are already its own.)
- **The lockfile** pins what can move: a tag, a branch, a default branch. It's written by
  builds, and `ds update` moves it on. A tag raised by another package is locked as the higher
  tag, and found for the lower one's request, so a fresh checkout builds the same. Path
  dependencies aren't locked: they're whatever is in their folder.
- **Names are the depending project's.** Two projects can call one dependency by different
  names, and nothing in a dependency's own manifest has to be unique. A name can't be a
  builtin module's, or `root`.
- **A dependency's name always means the dependency.** An error for a file of the same name
  beside the file that uses it was tried, but a build that's reused (nothing it read changed)
  can't see a file appear that it didn't read. One rule that never depends on other files
  can't go wrong that way.
- **Only builds fetch.** `ds check` is run by editors on every change, and shouldn't reach
  the network: it says to `ds fetch`.

## How it works

- `compile::deps` reads `[dependencies]`, and builds the **graph**: for each package's
  folder (the project's, and each dependency's, checked out or not), its entrypoint and the
  folders of the packages it names. It starts from the project and goes on through each
  dependency's manifest. A tag raised partway starts it again with the higher one.
- A git dependency is checked out once per commit, at
  `<cache>/git/<repository>-<hash of its URL>/<commit>`, without `.git`. It's fetched into
  a folder of its own, then renamed, so two `ds` at once never see half of one. A commit is
  fetched alone (`git fetch --depth 1 <url> <commit>`) where the server allows that, else
  with all its branches and tags.
- The loader (`compile::modules`) finds a file's package (the deepest package folder holding
  it), then `use name::...` in that package's dependencies, else beside the file as before.
  `root::` is the package's folder. A problem with the dependencies is an error on the first
  `use` that isn't a file beside the program, so a project whose dependencies are broken
  still checks the rest.
- A reused build ([run-and-test.md](run-and-test.md)) also checks every package's
  `duckstruct.toml` and the lockfile, as they decide which files its modules are.

## Later

- **A registry** and `ds publish`: names owned once, versions as tarballs, `text = "1.2"` in
  `[dependencies]`. Minimal version selection carries over.
- **Several major versions** of one package in a build, if it's needed.
- **`ds add` for a registry**, and `ds remove`.
- **Offline builds** that refuse to fetch (`--offline`), and a check that the lockfile is
  current (`--locked`) for CI.
- **Subfolders** of a repository as a dependency (`dir = "..."`), for repositories with
  several packages.
