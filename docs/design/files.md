# Folders and paths: `list`, `info`, `make_folder`, `remove`, `rename` and `set_mode` in `file`

Status: built.

Asked for in [jharrilim/duckstruct#7](https://github.com/jharrilim/duckstruct/issues/7). Before
this, `file` could only read and write a file. A command-line tool also needs to walk a folder,
make its config folder before the first write, check what's at a path, save without leaving half
a file, and write a file only its user may read. Each of those took `os::run` of `ls`, `mkdir`,
`mv`, `rm` or `chmod`.

## The API

| Function | Gives |
|---|---|
| `list(path)` | `[string]`: the names in a folder, but `.` and `..`, in byte order |
| `info(path)` | `Info { kind, size, modified, mode }`, following links |
| `exists(path)` | `boolean`: whether `info` would find anything |
| `make_folder(path, parents = true)` | `boolean`: whether it was made |
| `remove(path)` | a file, a link or an empty folder |
| `remove_all(path)` | a folder and all that's in it, without following links |
| `rename(from, to)` | moves it, replacing what's at `to` |
| `set_mode(path, mode)` | sets permissions: `"600"` |
| `write(path, text, mode = "")`, `write_bytes(...)` | with a mode, the file has it before anything is written |

All are async. All but `exists` give `Result<_, FileError>`. Those that only do something give
`true`, as `Child::close_write` does.

## Decisions

1. **Plain names,** as the rest of the standard library has them (`run`, not `exec`), and
   "folder", as the docs and `ProcessError::NoFolder` say: `make_folder` rather than `mkdir`.
2. **`list` gives names, as `ls -a` does,** without `.` and `..`, and nothing else. What each one
   is, a program asks `info`. Hidden names are there: skipping `.git` is the program's choice,
   and `.config` is often what it wants. In byte order, so output and tests don't depend on the
   file system.
3. **`info` follows links,** as a program usually wants what a path leads to. Its `kind` is
   then never a link. `modified` is whole milliseconds since 1970, as `time::now()` gives, and
   `mode` octal digits, as `set_mode` takes them.
4. **`make_folder` makes the folders on the way, unless told not to,** and a folder that's there
   is fine then: making a config folder before writing into it is the usual case. With
   `parents=false` it's `mkdir`, for a program that wants to know it was there (`Exists`).
5. **`remove` is C's `remove()`**: a file, a link or an empty folder. **`remove_all`** is
   `rm -r`, and never follows a link out of the folder.
6. **`rename` replaces what's at `to`, in one step,** which is what makes writing beside a file
   and renaming over it a safe save. Across file systems it fails (`EXDEV`): copying isn't
   one step.
7. **A mode is a string of octal digits** (`"600"`, `"0755"`): there's no octal literal, and
   `384` says nothing. Anything else is `Failed` with `EINVAL`.
8. **`write` with a mode sets it before writing,** on a new file or one that's there, so a secret
   is never readable by others, as it would be between a `write` and a `set_mode`.
9. **`FileError` gains what a program would act on:** `Exists`, `NotEmpty`, `NotFolder` and
   `IsFolder`. Anything else is `Failed`, which gains `code`, the system's name for it, as
   `ProcessError::Failed` has. A pattern can leave a field out, so `Failed { path }` still
   matches, but a `match` of every `FileError` has new cases to cover.

## How it works

`read` and `write` without a mode are as before: LLVM implements them itself, on the file helper
thread of `io.rs`. The rest are compiled from the module's source, over one leaf:

```duckstruct nocheck
__fs(what: number, path: string, arg: string, data: bytes)   // net's { ok, n, data, text }
```

`files.c` does each call on a helper thread of its own, as the system's calls on files block
and can't be waited for with `poll()`. When one is done, it writes a byte to a pipe that
`net.c`'s `ds_net_wait` watches, as `process.c` does for children, and hands the result to
`net.c`, which finishes the task. A `within` that gives up on one makes it fail at once; the
call itself can't be stopped, and is forgotten when it's done.

- `list` gives the names with a `/` between each two, the one byte no name can have. (A NUL
  would end a native string there.)
- `info` gives `<kind> <size> <modified> <mode>` as text.
- An error is the system's name for it (`ENOENT`), which the module turns into a `FileError`.
- `__append_bytes(path, data)`, not public, adds to the end of a file (`O_APPEND`), making it
  if it isn't there: `http`'s `download` writes a body with it a piece at a time.

A program that uses these is linked with `net.c` and `files.c` (`DS_FILES`). One that only reads
and writes isn't.

## Later

- A recursive walk, and temporary files.
- Copying, and links: making one, and `info` about a link itself.
