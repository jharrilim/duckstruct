# Dependencies

Status: built, with path and git dependencies, versions, and `--locked` and `--offline`
([jharrilim/duckstruct#52](https://github.com/jharrilim/duckstruct/issues/52)). No registry:
see "No registry". The Modules and Imports page describes it for users.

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
| **Sources** | a folder (`path`), a git repository (`git`, with `version`, `tag`, `branch` or `rev`) | a registry |
| **Fetching** | the `git` command | a git library in `ds` (gix, git2) |
| **Versions** | Go's minimal version selection, for version tags | Cargo's semver resolver |
| **Lockfile** | `duckstruct.lock`, commits of git dependencies | none; or path dependencies too |
| **Names** | the depending project's key in `[dependencies]` | the dependency's own `name` |
| **Scopes** | a table in `[dependencies]` (`acme.text`), used as `acme::text` | `@acme/text`; no scopes |
| **Several packages in a repository** | `dir`, one commit and one set of version tags for all | tags of each folder's own, as Go has |
| **A name beside a file** | the dependency | the file; an error |
| **When to fetch** | `ds run`, `ds test`, `ds compile`, `ds fetch`, `ds update`, `ds add` | also `ds check` |

- **Git, not a registry.** See "No registry" below.
- **The `git` command** uses the user's own credentials, SSH keys and proxies, so private
  repositories work with nothing new. A library would make those `ds`'s problem, and is a
  large dependency. The cost: `git` must be installed to fetch (not to build what's fetched).
- **Versions are version tags.** `version = "1.2"` is the lowest tag from `v1.2.0` below
  `v2.0.0` when it's first fetched, and `ds update` moves it to the highest. The lowest, not
  the newest: a build doesn't change because someone released something. The lockfile keeps
  the tag it came to.
- **Minimal version selection.** When two packages ask for one repository, they get one
  commit: the same reference, or for versions and version tags (`v1.2.3`) of one major
  version, the highest asked for. It's simple and predictable: the same with or without a lockfile, no
  solver, nothing newer than someone asked for. Different major versions, or a tag and a
  branch, are an error that names both packages. (Cargo allows several majors at once; that
  can come if it's needed, as each package's names are already its own.)
- **The lockfile** pins what can move: a tag, a branch, a default branch. It's written by
  builds, and `ds update` moves it on. A tag raised by another package is locked as the higher
  tag, and found for the lower one's request, so a fresh checkout builds the same. Path
  dependencies aren't locked: they're whatever is in their folder.
- **`::` for scopes,** as module paths already have it, so the language needs nothing new.
  `/` would also clash with the linker's separator. A scope's name is only a scope: what isn't
  in it is an error, rather than a file, by the rule below. Names in a scope can be builtin
  modules', which the scope tells apart.
- **One commit for a repository,** also with several packages in it, so a package's `path` to
  its neighbour means the code it was released with. The cost: a tag releases all of them.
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

- **`--locked`** fails a build that would change `duckstruct.lock`, for CI. **`--offline`**
  fetches nothing. Both are global flags, for the commands that build and `ds fetch`.

## No registry

Decided after building git dependencies: git hosting is the registry, as it is for Go. A
repository's URL is a name nobody else can have, its tags are its versions, the lockfile pins
commits by hash, and the user's own `git` reaches private repositories. With minimal version
selection, a build never needs to ask what the newest version is, which is what registries
make quick.

What a registry would add, and what to do instead if it's ever needed:

| A registry gives | Instead |
|---|---|
| Copies that stay when a repository is deleted, renamed, or a tag is moved | A caching proxy that `ds` fetches through, as Go's module proxy, if it becomes a problem |
| Short names (`text = "1.2"`) | Names are the project's own keys already. Owning global names means disputes, squatting and moderation: the costliest part of running one |
| Searching for packages | A site that indexes repositories with a `duckstruct.toml`, as pkg.go.dev does, without hosting them |
| Quicker downloads | Not needed at this size: one `ls-remote` and a shallow fetch per commit, once |

## Later

- **A caching proxy**, if dependencies disappearing becomes a problem.
- **Several major versions** of one package in a build, if it's needed.
- **`ds remove`.**
- **Versions of a package's own** in a repository with several (tags such as `text/v1.2.0`),
  if releasing them together gets in the way.
