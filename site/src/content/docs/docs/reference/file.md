---
title: file
description: Reading and writing files, whole or a part at a time, and listing, making, removing and renaming files and folders.
---

```duckstruct nocheck
use file::{ read, write, read_bytes, write_bytes, list, info, exists, make_folder, remove, remove_all, rename, set_mode, FileKind, Info }
use file::{ open, File, OpenMode, SeekFrom }
use file::{ glob, temp_file, temp_folder, TempFile, TempFolder }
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
| `open(path: string, mode: OpenMode = OpenMode::Read, permissions: string = "")` | a `Task<Result<File, FileError>>`: a file to read and write [a part at a time](#open-files) |
| `glob(pattern: string)` | a `Task<[string]>`: the paths that fit a [wildcard pattern](#wildcards), sorted |
| `temp_file(prefix: string = "")` | a `Task<Result<TempFile, FileError>>`: a new, empty [file of the program's own](#temporary-files), open |
| `temp_folder(prefix: string = "")` | a `Task<Result<TempFolder, FileError>>`: a new, empty folder of the program's own |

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

## Wildcards

`glob(pattern)` finds the paths that fit `pattern`, with the wildcards
[`path::matches`](../path/#wildcards) has: `*`, `?`, sets such as `[a-z]`, and `**` for any
number of folders. They're sorted, and written as the pattern writes them, so a relative
pattern gives paths from the folder the program is in:

```duckstruct
use file::{ glob, make_folder, write }

make_folder("src/parse").await?
write("src/main.ds", "").await?
write("src/parse/lexer.ds", "").await?
write("src/notes.txt", "").await?
print(glob("src/*.ds").await)      // ["src/main.ds"]
print(glob("src/**/*.ds").await)   // ["src/main.ds", "src/parse/lexer.ds"]
```

It reads folders only as far as the pattern needs: `src/*.ds` lists `src` alone. As in a
shell, `*` doesn't fit a name that starts with `.`, and `**` doesn't go into hidden folders
or follow links to folders, so a link back up can't make it go on forever. A pattern with no
wildcards gives itself if there's something there. A folder that can't be read is passed
over, so `glob` has no errors: nothing fits a pattern in a folder that isn't there.

## Temporary files

`temp_file(prefix)` makes a new, empty file in the temporary folder (`$TMPDIR`, or `/tmp`),
named `prefix` and six characters no other file there has, which only you can read and
write. It's a `TempFile`, with its `path` and its `file`, a [`File`](#open-files) open to read
and write. `temp_folder(prefix)` makes a folder the same way, which only you can use: a
`TempFolder`, with its `path`.

Closing one removes it: a folder with everything in it. `with let` closes it at the end of
its block, whatever happens in it:

```duckstruct
use file::{ temp_file, temp_folder, write, read, exists }

let used = with let scratch = temp_file("notes-").await? {
  scratch.file.write_text("draft").await?
  print(read(scratch.path).await?)   // draft
  scratch.path
}
print(exists(used).await)   // false

with let work = temp_folder().await? {
  write(work.path + "/out.txt", "built").await?
}
```

A prefix with a `/` in it is `FileError::Failed` with `EINVAL`: to make one somewhere else,
make a folder there.

## Open files

`read` and `write` take a whole file at once. To read one a line at a time, append to it,
or read and write parts of it in place, `open` it:

```duckstruct
use file::{ open, OpenMode }

with let log = open("app.log", mode=OpenMode::Append).await? {
  log.write_text("started\n").await?
  log.write_text("stopped\n").await?
}
with let log = open("app.log").await? {
  while true {
    match log.read_line().await? {
      Option::Some { value } => print(value),   // started, then stopped
      Option::None => break,
    }
  }
}
```

Open one in a [`with let`](../../syntax/#closing-what-you-open-with-let), which closes it when the
block ends, however it ends, or call `close()`.

```duckstruct nocheck
enum OpenMode {
  Read,     // to read; it must be there
  Write,    // to write; made if it isn't there, and emptied if it is
  Append,   // to write at its end; made if it isn't there
  Update,   // to read and write; made if it isn't there, and never emptied
  New,      // to read and write a file that isn't there yet: `FileError::Exists` if it is
}
```

`permissions`, as octal digits, gives a file it can make those permissions, as `write`'s
`mode` does, whether or not it made it. It doesn't apply to one opened with `Read`.

| Method | Gives |
|---|---|
| `read(max = 65536)` | `Task<Result<Option<bytes>, FileError>>`: up to `max` bytes after the cursor, or `None` at the end |
| `read_line()` | `Task<Result<Option<string>, FileError>>`: the next line, without its `\n` or `\r\n`, or `None` at the end |
| `read_to_end()` | `Task<Result<bytes, FileError>>`: all that's after the cursor |
| `write(data)`, `write_text(text)` | `Task<Result<number, FileError>>`: writes at the cursor; how many bytes |
| `read_at(offset, n)` | `Task<Result<bytes, FileError>>`: `n` bytes from `offset`, fewer only at the end, without moving the cursor |
| `write_at(offset, data)` | `Task<Result<number, FileError>>`: writes at `offset`, without moving the cursor |
| `seek(offset, from = SeekFrom::Start)` | `Task<Result<number, FileError>>`: moves the cursor; where it is then |
| `position()` | `Task<Result<number, FileError>>`: where the cursor is |
| `size()` | `Task<Result<number, FileError>>`: how many bytes the file has |
| `truncate(length)` | `Task<Result<boolean, FileError>>`: cuts it to `length` bytes, or adds zeros up to it |
| `sync_to_disk()` | `Task<Result<boolean, FileError>>`: waits until what's been written is on the disk |
| `lock(shared = false)` | `Task<Result<boolean, FileError>>`: waits until the file is locked for this `File` |
| `try_lock(shared = false)` | `Task<Result<boolean, FileError>>`: locks it if nobody else has; whether it did |
| `unlock()` | `Task<Result<boolean, FileError>>`: lets go of the lock |
| `close()` | `boolean`: closes it; `false` if it was closed already |

`SeekFrom` is `Start`, `Current` or `End`: `seek(-5, SeekFrom::End)` is 5 bytes before the end.
Positions, offsets and lengths count bytes, from 0.

### In order

What's done with one `File` happens in the order it was asked for, even when nothing waits in
between. Two records written one after the other land one after the other:

```duckstruct
use file::{ open, read, OpenMode }

with let out = open("records.txt", mode=OpenMode::Write).await? {
  let first = out.write_text("one;")
  let second = out.write_text("two;")
  let _ = await [first, second]
}
print(read("records.txt").await?)   // one;two;
```

Where several tasks share a file, `read_at` and `write_at` say where each one reads or writes,
so none depends on where another left the cursor.

### Appending

A file opened with `Append` is written only at its end, even when another program appends to
it too: each write lands whole, after everything before it. `write_at` on one is an error.

### Reaching the disk

When `write`'s task is done, the bytes are with the system: another program reading the file
sees them, and they survive your program ending. They reach the disk a little later. When
they must survive a crash of the whole machine, as a database's must, await `sync_to_disk()`
after writing. (On macOS it's `F_FULLFSYNC`, as a plain `fsync` there can leave them in the
drive's cache.) It's slow, so call it for what matters, not after every line.

There's no `flush()`, as nothing is kept back: each `write` goes to the system.

### Cutting a file short

`truncate(length)` makes the file `length` bytes long: what's after is gone, and a file shorter
than that gets zeros. The cursor doesn't move. To drop a half-written record at the end of a
file after a crash, where each record is 3 bytes:

```duckstruct
use file::{ open, write, OpenMode }

write("store.bin", "ok;ok;o").await?
with let store = open("store.bin", mode=OpenMode::Update).await? {
  let size = store.size().await?
  store.truncate(size - size % 3).await?
  print(store.size().await?)   // 6
}
```

### Locks

A lock keeps two programs, or two parts of one, from writing the same file at once. `lock()`
waits until it's this `File`'s alone, and `lock(shared=true)` until no `File` has it alone:
several can share it, to read. `try_lock()` doesn't wait, and gives `false` when another has
it. Closing a `File` lets go of its lock, as does the program ending.

```duckstruct
use file::{ open, OpenMode }
use time::{ within }

with let lockfile = open("store.lock", mode=OpenMode::Update).await? {
  match within(2000, lockfile.lock()).await {
    Result::Ok { value } => print("ours"),   // ours
    Result::Err { error } => print("another program is using the store"),
  }
}
```

Locks are advisory: they keep out only those that ask for one, not a program that just
writes. They belong to a `File`: two `File`s of one path don't share one, even in one
program. A `lock()` that has to wait asks again every few milliseconds, up to 50, so one
freed by another program is taken soon after, and a `within` around it can give up.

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
  Closed { path: string },                // a `File` used after `close()`
}
```

`code` is the system's name for what went wrong, such as `EXDEV` or `ENOSPC`, or `""` when it
isn't known (from `read` and `write` without a mode). A `File` written to when it was opened
only to read, or read when it was opened only to write, is `Failed` with `EBADF`; and an
offset or length that isn't a whole number, or a cursor moved before the start, `EINVAL`. An error from `rename` is about `from`,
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
