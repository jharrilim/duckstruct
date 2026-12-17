---
title: file
description: Reading and writing files, and listing, making, removing and renaming files and folders.
---

```duckstruct nocheck
use file::{ read, write, read_bytes, write_bytes, list, info, exists, make_folder, remove, remove_all, rename, set_mode, FileKind, Info }
```

`file` is a builtin module: `use file::...` means this one, not a `file.ds` of your own.
It needs a native build: see [Targets](../../cli/#targets).

| Function | Gives |
|---|---|
| `read(path: string)` | a `Task<Result<string, FileError>>`: the file's contents, as text |
| `write(path: string, contents: string, mode: string = "")` | a `Task<Result<number, FileError>>`: the number of bytes written |
| `read_bytes(path: string)` | a `Task<Result<bytes, FileError>>`: the file's contents, as [bytes](../bytes/) |
| `write_bytes(path: string, data: bytes, mode: string = "")` | a `Task<Result<number, FileError>>`: the number of bytes written |
| `list(path: string)` | a `Task<Result<[string], FileError>>`: the names in a folder |
| `info(path: string)` | a `Task<Result<Info, FileError>>`: what's at a path |
| `exists(path: string)` | a `Task<boolean>`: whether there's anything at a path |
| `make_folder(path: string, parents: boolean = true)` | a `Task<Result<boolean, FileError>>`: whether it was made |
| `remove(path: string)` | a `Task<Result<boolean, FileError>>`: removes a file, a link or an empty folder |
| `remove_all(path: string)` | a `Task<Result<boolean, FileError>>`: removes a folder and all that's in it |
| `rename(from: string, to: string)` | a `Task<Result<boolean, FileError>>`: moves a file or folder |
| `set_mode(path: string, mode: string)` | a `Task<Result<boolean, FileError>>`: sets permissions |

Text is read and written as UTF-8. A file that isn't UTF-8 can't be read as text, but
can be read as bytes.

All of them are async: `await` them, or run them to completion with `sync` (see
[Async](../../async/)). Most give `Result`s, which `?` takes apart (see
[Errors](../../errors/)).

```duckstruct
use file::{ read, write, read_bytes, write_bytes }

write("note.txt", "  remember the milk  ").await?
print(read("note.txt").await?.trim())

write_bytes("data.bin", [0, 1, 255].to_bytes()).await?
print(read_bytes("data.bin").await?.to_hex())   // 0001ff
```

A path is used as it's written, from the folder the program is in
([`os::cwd()`](../os/#the-folder-its-in), which `os::chdir` changes). `~` isn't your home
folder: that's [`os::env("HOME")`](../os/#environment-variables).

## Folders

`list(path)` gives the names in a folder, as `ls -a` does without `.` and `..`: hidden ones
too, in order of their bytes (so `Zed` comes before `apple`). They're names, not paths:
join them to the folder's path to use them. A name that isn't UTF-8 has what isn't replaced
with `�`.

`make_folder(path)` makes a folder, and the folders it's in that aren't there yet. A folder
that's there already is fine, so it's safe to call before writing into it. It gives `true` if
it made the folder, and `false` if it was there. With `parents=false`, it makes only the
folder itself, as `mkdir` does: one that's there already is `FileError::Exists`, and a
missing folder on the way is `FileError::NotFound`.

```duckstruct
use file::{ list, make_folder, write }

make_folder("notes/2026").await?
write("notes/2026/june.txt", "sunny").await?
write("notes/.draft", "").await?
print(list("notes").await?)   // [".draft", "2026"]
```

`list` gives names alone. To tell files from folders, ask [`info`](#whats-at-a-path) about
each:

```duckstruct
use file::{ list, info, make_folder, write, FileKind }

make_folder("project/src").await?
write("project/README.md", "").await?
for name in list("project").await? {
  let kind = match info("project/" + name).await?.kind {
    FileKind::Folder => "folder",
    FileKind::File => "file",
    FileKind::Other => "other",
  }
  print(name + ": " + kind)   // README.md: file, then src: folder
}
```

## What's at a path

`info(path)` gives an `Info`, following links to what they point at:

```duckstruct nocheck
struct Info {
  kind: FileKind,     // File, Folder or Other (a device, a socket, ...)
  size: number,       // in bytes
  modified: number,   // when it last changed: milliseconds since 1970, as `time::now()` gives
  mode: string,       // its permissions, as octal digits: "644"
}
enum FileKind { File, Folder, Other }
```

`exists(path)` is whether `info` would find anything there: a link to nothing isn't
anything.

```duckstruct
use file::{ info, exists, write }

write("hello.txt", "hello").await?
let about = info("hello.txt").await?
print(about.size)                      // 5
print(exists("goodbye.txt").await)     // false
```

## Removing and renaming

`remove(path)` removes a file, an empty folder, or a link (not what it links to).
`remove_all(path)` removes a folder and everything in it, as `rm -r` does. It doesn't follow
links, so a link in the folder to another one leaves that one alone. Removing what isn't
there is `FileError::NotFound`.

`rename(from, to)` moves a file or folder, replacing whatever is at `to`, in one step: anything
that reads `to` finds the old one or the new one, never neither. Writing a new version beside
the file and renaming it over the old one is how to save without ever leaving half a file:

```duckstruct
use file::{ read, write, rename }

write("chats.json", "[]").await?
write("chats.json.tmp", "[\"hi\"]").await?
rename("chats.json.tmp", "chats.json").await?
print(read("chats.json").await?)   // ["hi"]
```

Both must be on the same file system: a move to another is `FileError::Failed` with `EXDEV`.
A folder can only replace an empty one.

## Permissions

`set_mode(path, mode)` sets permissions as `chmod` does, written as octal digits: `"600"` is
read and write for you alone, `"755"` is what a program usually has. Anything else, such as
`"rw"` or `"9"`, is `FileError::Failed` with `EINVAL`.

To write a file only you may read, give `write` or `write_bytes` the mode. A new file is made
with it, and a file that's there is given it before anything is written, so there's no moment
when someone else could read what you write:

```duckstruct
use file::{ write, info }

write("askpass.sh", "#!/bin/sh\necho secret\n", mode="700").await?
print(info("askpass.sh").await?.mode)   // 700
```

## `FileError`

When a file can't be used, the `Result` is an `Err` holding a `FileError`:

```duckstruct nocheck
enum FileError {
  NotFound { path: string },   // it isn't there (or a folder on the way isn't)
  Denied { path: string },     // not allowed
  Exists { path: string },     // `make_folder` with `parents=false`, of what's there
  NotEmpty { path: string },   // `remove` of a folder with something in it
  NotFolder { path: string },  // a folder was needed: `list` of a file, say
  IsFolder { path: string },   // a file was needed, and it's a folder
  Failed { path: string, code: string },  // anything else, with the system's name for it
  NotText { path: string, at: number },   // `read` of a file that isn't UTF-8, from byte `at`
}
```

`code` is the system's name for what went wrong, such as `EXDEV` or `ENOSPC`, or `""` when it
isn't known (from `read` and `write` without a mode). An error from `rename` is about `from`,
except `NotEmpty`, `Exists` and `IsFolder`, which are about `to`.

A program that uses `file` has `FileError` without importing it. It implements
[`Error`](../prelude/#error), so `?` at the top level stops the program with a message
such as `file not found: config.txt`:

```duckstruct
use file::{ read }

match read("settings.txt").await {
  Result::Ok { value } => print(value),
  Result::Err { error } => print("using defaults (" + error.message() + ")"),
}
```

On the LLVM backend, the work happens on helper threads, so other tasks run meanwhile.
