# Paths and the platform: `path`, and the rest of `os` and `file`

Status: implemented.

Asked for in [jharrilim/duckstruct#67](https://github.com/jharrilim/duckstruct/issues/67): the dull
operating-system helpers every tool ends up writing for itself, with Python's `os`, `os.path`,
`tempfile` and `platform` as the yardstick. Duckstruct already has `os::{ args, exit, env, cwd,
chdir, run, spawn }`, stdio, signals and `file`'s operations. Missing: path handling, where a
user's files go, which system the program is on, finding a program, temporary files, wildcards,
and limits on a program `run` starts.

## The API

### `path`: on both backends

Pure string work on `/`-separated paths, so it runs in the browser as well. Native programs run
on Linux and macOS, which both use `/`.

| Function | Gives |
| --- | --- |
| `join(base, rest)` | `rest` after `base`, with one `/` between; `rest` itself when it's absolute |
| `parent(p)` | `p` without its last part: `"a/b/c"` gives `"a/b"`, `"a"` gives `""`, `"/"` gives `"/"` |
| `filename(p)` | the last part: `"a/b.txt"` gives `"b.txt"`, `"/"` gives `""` |
| `stem(p)`, `extension(p)` | the filename before and after its last `.`: `"a.tar.gz"` gives `"a.tar"` and `"gz"` |
| `is_absolute(p)` | whether it starts with `/` |
| `normalize(p)` | without `.` parts, doubled `/`s, a `/` at the end, or a `..` after a name it can take off |
| `matches(name, pattern)` | whether `name` fits the wildcard `pattern` |

### `os`: native

| Function | Gives |
| --- | --- |
| `home()` | `Option<string>`: `$HOME`, or the user's home from the system's user records |
| `config_dir()`, `cache_dir()`, `data_dir()` | `Option<string>`: where apps keep each, for this user |
| `temp_dir()` | `$TMPDIR`, or `/tmp` |
| `username()` | `Option<string>`: who the program runs as |
| `pid()` | the program's process ID |
| `platform()` | `"linux"` or `"macos"` |
| `arch()` | `"x86_64"` or `"aarch64"` |
| `hostname()` | the machine's name |
| `which(program)` | `Option<string>`: the executable `run` would start, found on `$PATH` |
| `absolute(p)` | `Result<string, FileError>`: `p` normalized, after the current folder when it's relative |
| `shell_quote(s)` | `s` quoted for `sh`, so it's one word whatever it holds |
| `run(..., limit)`, `spawn(..., limit)` | the program started with at most `limit`'s CPU time and memory |

### `file`: native

| Function | Gives |
| --- | --- |
| `glob(pattern)` | `Task<[string]>`: the paths that fit, sorted |
| `temp_file(prefix = "")` | `Task<Result<TempFile, FileError>>`: a new, empty file with a name no other has, open to read and write |
| `temp_folder(prefix = "")` | `Task<Result<TempFolder, FileError>>`: a new, empty folder with a name no other has |

A `TempFile` has its `path` and its `file` (a `File`). Closing it, which `with let` does, closes
the file and removes it. A `TempFolder` has its `path`, and closing it removes it and everything
in it.

## Decisions

- **`/` only.** Duckstruct builds native programs for Linux and macOS, and the browser's paths
  (URLs) use `/` too, so there's no separator to choose and no `separator()`. Windows would be its
  own design.
- **`path` is pure, on both backends; what needs the system isn't in it.** `absolute` needs the
  current folder, so it's in `os` beside `cwd`. `glob` reads folders, so it's in `file` beside
  `list`, and `path::matches` is its pure part.
- **`join` is Python's:** an absolute `rest` replaces `base` (`join("a", "/etc")` is `"/etc"`),
  as joining a user's path onto a default should. `join` doesn't normalize; `normalize` does.
- **A path's parts, as Rust names them:** a trailing `/` doesn't make another part
  (`filename("a/b/")` is `"b"`); a name that starts with `.` and has no other `.` has no
  extension (`stem(".bashrc")` is `".bashrc"`); a name that ends with `.` has the extension `""`.
  `parent` of a lone name is `""`, and of `"/"` is `"/"`. Like Python's `dirname`, `parent`
  takes off the last part as written: `parent("./a/./b")` is `"./a/."`, and `normalize` first
  gives `"a"`.
- **`normalize` works on the text, not the disk:** `a/../b` is `b` even if `a` is a link.
  `..` at the start of a relative path stays (`../a`), and `/..` is `/`. An empty path is `.`.
- **Wildcards:** `*` is any run of characters but `/`, `**` as a whole part is any number of parts
  (`src/**/*.ds`), `?` is one character but `/`, and `[abc]`, `[a-z]` and `[!abc]` are one of
  (or none of) a set. A name starting with `.` fits only a pattern part that starts with `.`, as
  shells do. A `\` before one of these makes it plain.
- **`glob`** lists from the longest part of the pattern without wildcards, going into folders only
  as far as the pattern needs, and gives the paths as the pattern writes them (relative to the
  current folder when it's relative). It doesn't follow links to folders for `**`, so a loop of
  links can't make it run forever, and `**` doesn't go into hidden folders. A folder that can't be
  read is passed over, as shells do, so `glob` gives no errors: it's a `Task<[string]>`.
- **Where apps keep things, per platform:**
  - On Linux, the XDG variables, when set to an absolute path: `$XDG_CONFIG_HOME`,
    `$XDG_CACHE_HOME`, `$XDG_DATA_HOME`. Otherwise `~/.config`, `~/.cache` and `~/.local/share`.
  - On macOS, `~/Library/Application Support`, `~/Library/Caches` and
    `~/Library/Application Support`.

  They're `None` only without a home. They're the folders that hold every app's, so a program
  adds its own name: `path::join(os::config_dir()?, "mytool")`. Nothing is made.
- **`platform` and `arch` are the build's.** `system.c` is compiled for the target, so they're
  what it was built for: one built for `aarch64-apple-darwin` says `"macos"` and `"aarch64"`.
- **`which`** looks in each folder of `$PATH`, in order, for a file of that name that the program
  may execute (`access(X_OK)`), as `run` would. A name with a `/` in it isn't looked up: it's
  given back if it may be executed. An empty part of `$PATH` means the current folder.
- **`shell_quote`** is Python's `shlex.quote`: a string of only letters, digits and `@%+=:,./-_`
  is left as it is, `""` is `''`, and anything else is put in `'...'`, each `'` in it written
  `'"'"'`.
- **Temporary files** are made in `temp_dir()` by `mkstemp` and `mkdtemp`, with
  `prefix` then six random characters, so no two programs can get the same one. A temp file is
  made only for its owner to read and write (`0600`), and a folder only for its owner (`0700`).
- **Limits:** `run` and `spawn` take `limit: Limit = Limit {}`, where
  `struct Limit { cpu: number = 0, memory: number = 0 }` is in seconds of CPU time (rounded up)
  and bytes, and 0 is none: no limit of 0 is any use, and `Limit { cpu: 2 }` reads better than an
  `Option`. One below 0 is `EINVAL`. The hard CPU limit is a second past the soft one, so a
  program that catches `SIGXCPU` is killed then. `posix_spawn` can't set a child's limits, so with any, the child is started with `fork`,
  sets them with `setrlimit` (`RLIMIT_CPU`; `RLIMIT_AS` for memory), and then `exec`s; without, it's
  started as now. A program that uses up its CPU time is ended by `SIGXCPU`, its `Exit` a signal.
  One over its memory finds allocating fails, however it then handles that. macOS doesn't enforce
  `RLIMIT_AS`, so there the memory limit is set but may not hold: the docs say so.

## Tests

- `path`: a program on both backends with each function's edge cases (`""`, `"/"`, trailing
  `/`, dotfiles, `..` past the start), inputs read when the program runs; and the checker working
  out each on known paths.
- `os`: a native program checking what it can on any machine: `home` with `$HOME` set and unset,
  the XDG variables, `platform` and `arch` against the target, `which("sh")`, `which` of a name
  not on `$PATH`, `pid` against `/proc/self` or a child's view of its parent, `shell_quote`
  through `sh -c 'printf %s ...'`.
- `file`: `glob` over a folder the test makes (`*`, `**`, `?`, sets, dotfiles, no match), and a
  temp file and folder that are gone after their `with let`.
- Limits: a child that spins until a 1-second CPU limit ends it, one that catches `SIGXCPU` and is
  killed a second later, and what `ulimit` says in a child given both limits. (How a program
  handles an allocation failing is its own: `dash` crashes, so that isn't tested.)

## Steps

1. The `path` module.
2. `os`: home and the app folders, `temp_dir`, `username`, `pid`, `platform`, `arch`, `hostname`,
   `which`, `absolute`, `shell_quote`.
3. `file`: `glob`, `temp_file` and `temp_folder`.
4. Limits on `run` and `spawn`.
5. Docs: a `path` reference page, and the `os` and `file` pages.
