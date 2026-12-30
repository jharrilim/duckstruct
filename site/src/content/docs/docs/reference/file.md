---
title: file
description: Reading and writing files, whole or a part at a time, and listing, making, removing and renaming files, folders and links.
tableOfContents:
  maxHeadingLevel: 4
---

Reading and writing files, whole or a part at a time, and listing, making, removing and
renaming files, folders and links.

```duckstruct nocheck
use file::{ read, write, read_bytes, write_bytes, list, list_bytes, info, infos, exists, make_folder, remove, remove_all, rename, set_mode, default_mode, FileKind, Info }
use file::{ make_link, read_link, read_link_bytes }
use file::{ open, File, OpenMode, SeekFrom }
use file::{ glob, temp_file, temp_folder, TempFile, TempFolder }
```

**Backends:** native only. See [Targets](../../cli/#targets). `file` is a builtin module:
`use file::...` means this one, not a `file.ds` of your own.

All of its functions are async: `await` them, or run them to completion with `sync` (see
[Async](../../async/)). Most return `Result`s, which `?` takes apart (see
[Errors](../../errors/)). Paths are used [as they're written](#paths), and text is read and
written [as UTF-8](#text).

```duckstruct
use file::{ read, write, read_bytes, write_bytes }

write("note.txt", "  remember the milk  ").await?
print(read("note.txt").await?.trim())

write_bytes("data.bin", [0, 1, 255].to_bytes()).await?
print(read_bytes("data.bin").await?.to_hex())   // 0001ff
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`default_mode`](#default_mode) | Returns the permissions a new file gets when it's made asking for `mode`. |
| [`entries`](#entries) | Returns what's in each of the folders at `paths`, with what each thing is, listing them all in one go. |
| [`exists`](#exists) | Returns whether there's anything at `path`. |
| [`glob`](#glob) | Returns the paths that fit a wildcard pattern, sorted. |
| [`info`](#info) | Returns what's at `path`. |
| [`infos`](#infos) | Returns what's at each of `paths`, asking about them all in one go. |
| [`list`](#list) | Returns the names in a folder. |
| [`list_bytes`](#list_bytes) | Returns the names in a folder as bytes, whether or not they're UTF-8. |
| [`make_folder`](#make_folder) | Makes a folder, and the folders it's in that aren't there yet. |
| [`make_link`](#make_link) | Makes a symbolic link at `path` that points to `target`. |
| [`map`](#map) | Returns the bytes of a file, or a part of it, without reading them until they're used. |
| [`open`](#open) | Opens a file to read and write a part at a time. |
| [`read`](#read) | Reads a whole file as text. |
| [`read_bytes`](#read_bytes) | Reads a whole file as bytes. |
| [`read_link`](#read_link) | Returns where the symbolic link at `path` points. |
| [`read_link_bytes`](#read_link_bytes) | Returns where the symbolic link at `path` points, as bytes. |
| [`remove`](#remove) | Removes a file, an empty folder, or a link (not what it links to). |
| [`remove_all`](#remove_all) | Removes a folder and everything in it, as `rm -r` does. |
| [`rename`](#rename) | Moves a file or folder, replacing whatever is at `to`, in one step. |
| [`set_mode`](#set_mode) | Sets a path's permissions, as `chmod` does. |
| [`temp_file`](#temp_file) | Makes a new, empty file in the temporary folder, which only you can read and write. |
| [`temp_folder`](#temp_folder) | Makes a new, empty folder in the temporary folder, which only you can use. |
| [`write`](#write) | Writes text to a file, as the whole of it. |
| [`write_bytes`](#write_bytes) | Writes bytes to a file, as the whole of it. |

### Types

| Name | Description |
| --- | --- |
| [`File`](#file) | A file that's open, to read and write a part at a time. |
| [`FileError`](#fileerror) | Why a file couldn't be used. |
| [`FileKind`](#filekind) | What's at a path: a file, a folder, a symbolic link, or something else. |
| [`Info`](#info-type) | What [`info`](#info) says about a path. |
| [`Listed`](#listed) | Something in a folder, as [`entries`](#entries) returns it. |
| [`OpenMode`](#openmode) | How [`open`](#open) opens a file. |
| [`SeekFrom`](#seekfrom) | Where [`File.seek`](#fileseek) counts from. |
| [`TempFile`](#tempfile) | A file made for the program alone, by [`temp_file`](#temp_file). |
| [`TempFolder`](#tempfolder) | A folder made for the program alone, by [`temp_folder`](#temp_folder). |

## Functions

### `default_mode`

```duckstruct nocheck
f default_mode(mode: string = "666"): Task<string>
```

Returns the permissions a new file gets when it's made asking for `mode`.

That's `mode` less what the user keeps from the files they make: their umask, which is usually
`022`. [`write`](#write) with a `mode` gives a file exactly those permissions, so this is for one
that should have what the user lets a program have, as a compiler's or git's does:

```duckstruct
use file::{ write, info, default_mode }

write("run.sh", "echo quack\n", mode = default_mode("777").await).await?
print(info("run.sh").await?.mode)   // e.g. 755
```

**Stops the program** when `mode` isn't one to four octal digits.

### `entries`

```duckstruct nocheck
f entries(paths: [string | bytes]): Task<[Result<[Listed], FileError>]>
```

Returns what's in each of the folders at `paths`, with what each thing is, listing them all in one go.

They're in the order of `paths`, and what's in each folder is in the order of its names' bytes, as
[`list`](#list) returns them. The system says what a thing is as it lists a folder, so this is far quicker than
a `list` and then an [`info`](#info) of each name. A long list of folders is shared among several threads.

**Errors:** each folder has its own `Result`, so one that can't be listed doesn't keep the others from it.

```duckstruct
use file::{ entries, make_folder, write, FileKind }

make_folder("project/src").await?
write("project/README.md", "# Project").await?
write("project/src/main.ds", "print(1)").await?
// Everything under a folder, a level at a time.
f walk(folders: [string]): Task<number> = {
  let below = for (i, listed) in entries(folders).await.enumerate() |[]| |found| {
    let here = match listed { Result::Ok(all) => all, Result::Err(_) => [] }
    for one in here |found| |found| {
      let path = folders[i] + "/" + one.name.to_text_lossy()
      if one.kind == FileKind::Folder { found.push(path) } else { print(path); found }
    }
  }
  if below.length() == 0 { 1 } else { 1 + walk(below).await }
}
print(walk(["project"]).await)   // project/README.md, project/src/main.ds, then 2
```

### `exists`

```duckstruct nocheck
f exists(path: string | bytes): Task<boolean>
```

Returns whether there's anything at `path`.

It's whether [`info`](#info) would find anything there, so it follows links: a link to
nothing isn't anything.

```duckstruct
use file::{ exists }

print(exists("goodbye.txt").await)     // false
```

### `glob`

```duckstruct nocheck
f glob(pattern: string): Task<[string]>
```

Returns the paths that fit a wildcard pattern, sorted.

The wildcards are those [`path::matches`](../path/#matches) has: `*`, `?`, sets such as
`[a-z]`, and `**` for any number of folders. The paths are written as the pattern writes them,
so a relative pattern returns paths from the folder the program is in.

It reads folders only as far as the pattern needs: `src/*.ds` lists `src` alone. As in a
shell, `*` doesn't fit a name that starts with `.`, and `**` doesn't go into hidden folders
or follow links to folders, so a link back up can't make it go on forever. A pattern with no
wildcards returns itself if there's something there. A folder that can't be read is passed
over, so `glob` has no errors: nothing fits a pattern in a folder that isn't there.

```duckstruct
use file::{ glob, make_folder, write }

make_folder("src/parse").await?
write("src/main.ds", "").await?
write("src/parse/lexer.ds", "").await?
write("src/notes.txt", "").await?
print(glob("src/*.ds").await)      // ["src/main.ds"]
print(glob("src/**/*.ds").await)   // ["src/main.ds", "src/parse/lexer.ds"]
```

### `info`

```duckstruct nocheck
f info(path: string | bytes, follow_links: boolean = true): Task<Result<Info, FileError>>
```

Returns what's at `path`.

It's an [`Info`](#info-type), with its kind, size, when it last changed, its permissions and more.
A symbolic link is followed to what it points at, unless `follow_links` is `false`: then it's the
link itself, whose kind is `FileKind::Link`. To ask about many paths, use [`infos`](#infos).

**Errors:** `FileError::NotFound` when there's nothing there, or when a link that's followed leads
to nothing.

```duckstruct
use file::{ info, write }

write("hello.txt", "hello").await?
let about = info("hello.txt").await?
print(about.size)                      // 5
```

### `infos`

```duckstruct nocheck
f infos(paths: [string | bytes], follow_links: boolean = true): Task<[Result<Info, FileError>]>
```

Returns what's at each of `paths`, asking about them all in one go.

They're in the order of `paths`, each as [`info`](#info) returns it. While other tasks are
waiting, each `info` is work handed to [another thread](#threads) and back, which takes some 30 microseconds;
here that's once for all of them, and a long list is shared among several threads. So 100,000 paths take about 50 milliseconds, rather than 3 seconds.

```duckstruct
use file::{ infos, write }

write("one.txt", "1").await?
let [one, two] = infos(["one.txt", "two.txt"]).await
print(one?.size)                       // 1
print(two is Result::Err)              // true
```

### `list`

```duckstruct nocheck
f list(path: string | bytes): Task<Result<[string], FileError>>
```

Returns the names in a folder.

They're listed as `ls -a` does without `.` and `..`: hidden ones too, in order of their bytes
(so `Zed` comes before `apple`). They're names, not paths: join them to the folder's path to
use them. A name that isn't UTF-8 has what isn't replaced with `�`, so it won't open the file:
[`list_bytes`](#list_bytes) returns names that will.

**Errors:** `FileError::NotFolder` when `path` is a file, and `FileError::NotFound` when
there's nothing there.

```duckstruct
use file::{ list, make_folder, write }

make_folder("notes/2026").await?
write("notes/2026/june.txt", "sunny").await?
write("notes/.draft", "").await?
print(list("notes").await?)   // [".draft", "2026"]
```

`list` returns names alone. To tell files from folders, ask [`info`](#info) about each, or
[`infos`](#infos) about all of them when there are many:

```duckstruct
use file::{ list, info, make_folder, write, FileKind }

make_folder("project/src").await?
write("project/README.md", "").await?
for name in list("project").await? {
  let kind = match info("project/" + name).await?.kind {
    FileKind::Folder => "folder",
    FileKind::File => "file",
    FileKind::Link | FileKind::Other => "other",
  }
  print(name + ": " + kind)   // README.md: file, then src: folder
}
```

### `list_bytes`

```duckstruct nocheck
f list_bytes(path: string | bytes): Task<Result<[bytes], FileError>>
```

Returns the names in a folder as bytes, whether or not they're UTF-8.

Otherwise it's as [`list`](#list). A path given as bytes opens the file each names: see
[Paths](#paths).

```duckstruct
use file::{ list_bytes, read, make_folder, write }

make_folder("old").await?
write(b"old/caf\xe9", "in Latin-1").await?
for name in list_bytes("old").await? {
  print(read(b"old/" + name).await?)   // in Latin-1
}
```

### `make_folder`

```duckstruct nocheck
f make_folder(path: string | bytes, parents: boolean = true): Task<Result<boolean, FileError>>
```

Makes a folder, and the folders it's in that aren't there yet.

A folder that's there already is fine, so it's safe to call before writing into it. It
returns `true` if it made the folder, and `false` if it was there. With `parents=false`, it
makes only the folder itself, as `mkdir` does.

**Errors:** with `parents=false`, a folder that's there already is `FileError::Exists`, and a
missing folder on the way is `FileError::NotFound`.

```duckstruct
use file::{ make_folder }

print(make_folder("notes/2026").await?)   // true
print(make_folder("notes/2026").await?)   // false
```

### `make_link`

```duckstruct nocheck
f make_link(target: string | bytes, path: string | bytes): Task<Result<boolean, FileError>>
```

Makes a symbolic link at `path` that points to `target`.

`target` is written into the link as it is. Unless it starts with `/`, it's taken from the folder
the link is in, not the one the program is in. Nothing needs to be there.

**Errors:** `FileError::Exists` when there's something at `path`.

```duckstruct
use file::{ make_link, read_link, read, write, make_folder }

make_folder("releases").await?
write("releases/v2.txt", "quack").await?
make_link("v2.txt", "releases/latest.txt").await?
print(read("releases/latest.txt").await?)        // quack
print(read_link("releases/latest.txt").await?)   // v2.txt
```

### `map`

```duckstruct nocheck
f map(path: string | bytes, from: number = 0, length: number = -1): Task<Result<bytes, FileError>>
```

Returns the bytes of a file, or a part of it, without reading them until they're used.

They're `bytes` as any others, from `from` on: `length` of them, or up to the end of the file if that's below
0 or more than there are. The system reads each part of the file (a few KiB) when it's first looked at, and can
take the memory back when it needs it. So it suits a large file that's read here and there, such as an
index: a file of 1 GB takes some 15 microseconds to map, where [`read_bytes`](#read_bytes) takes a third of a
second and as much memory. To go through all of a file once, `read_bytes` and [`File.read`](#fileread) are as good.

Nothing that's done with the bytes changes the file. A part of up to 64 KiB is read at once, as is one whose
`from` isn't a multiple of 8.

**The file mustn't be changed while its bytes are in use.** The system **stops the program**, with no message of
Duckstruct's, if it looks at a part that's no longer there because the file was shortened, and bytes that aren't
supposed to change do if something writes to it. Replacing a file with [`rename`](#rename), or removing it, is fine:
the bytes are those of the file that was there. So map files that are only ever replaced.

**Errors:** as [`read_bytes`](#read_bytes), and `Failed` for a device or a pipe (`ENODEV`), and for a `from` or
`length` that isn't a whole number, or a `from` below 0 (`EINVAL`).

```duckstruct
use file::{ map, write_bytes }

// A million numbers, 4 bytes each.
write_bytes("squares", (for i in 0..1000000 { (i % 1000 * (i % 1000)) as u32 }).to_le_bytes()).await?
let squares = map("squares").await?
print(squares.length())               // 4000000
print(squares.read_u32_le(4 * 777))   // 603729
```

### `open`

```duckstruct nocheck
f open(path: string | bytes, mode: OpenMode = OpenMode::Read, permissions: string = ""): Task<Result<File, FileError>>
```

Opens a file to read and write a part at a time.

[`read`](#read) and [`write`](#write) take a whole file at once. To read one a line at a time,
append to it, or read and write parts of it in place, open it, and use the
[`File`](#file)'s methods. `mode` says how: to read, to write, to append, and so on (see
[`OpenMode`](#openmode)).

With `permissions`, as [octal digits](#permissions), a file it can make is given those
permissions, as `write`'s `mode` does, whether or not it made it. It doesn't apply to one opened with
`Read`.

Open one in a [`with let`](../../syntax/#closing-what-you-open-with-let), which closes it when
the block ends, however it ends, or call [`close()`](#fileclose).

**Errors:** with `Read`, a file that isn't there is `FileError::NotFound`; with `New`, a file
that is there is `FileError::Exists`.

```duckstruct
use file::{ open, OpenMode }

with let log = open("app.log", mode=OpenMode::Append).await? {
  log.write_text("started\n").await?
  log.write_text("stopped\n").await?
}
with let log = open("app.log").await? {
  while true {
    match log.read_line().await? {
      Option::Some(value) => print(value),   // started, then stopped
      Option::None => break,
    }
  }
}
```

### `read`

```duckstruct nocheck
f read(path: string | bytes): Task<Result<string, FileError>>
```

Reads a whole file as text.

**Errors:** `FileError::NotText` when the file isn't UTF-8, with the byte where it stops being
text. Read such a file with [`read_bytes`](#read_bytes).

```duckstruct
use file::{ read, write }

write("note.txt", "  remember the milk  ").await?
print(read("note.txt").await?.trim())   // remember the milk
```

### `read_bytes`

```duckstruct nocheck
f read_bytes(path: string | bytes): Task<Result<bytes, FileError>>
```

Reads a whole file as bytes. See [bytes](../bytes/).

```duckstruct
use file::{ read_bytes, write_bytes }

write_bytes("data.bin", [0, 1, 255].to_bytes()).await?
print(read_bytes("data.bin").await?.to_hex())   // 0001ff
```

### `read_link`

```duckstruct nocheck
f read_link(path: string | bytes): Task<Result<string, FileError>>
```

Returns where the symbolic link at `path` points.

It's what [`make_link`](#make_link) was given as `target`, whether or not anything is there.

**Errors:** `FileError::Failed` with the code `EINVAL` when `path` isn't a link, and
`FileError::NotText` when where it points isn't UTF-8.

### `read_link_bytes`

```duckstruct nocheck
f read_link_bytes(path: string | bytes): Task<Result<bytes, FileError>>
```

Returns where the symbolic link at `path` points, as bytes. It's [`read_link`](#read_link) for one that
may not be UTF-8.

### `remove`

```duckstruct nocheck
f remove(path: string | bytes): Task<Result<boolean, FileError>>
```

Removes a file, an empty folder, or a link (not what it links to).

**Errors:** `FileError::NotFound` when there's nothing there, and `FileError::NotEmpty` for a
folder with something in it, which [`remove_all`](#remove_all) removes.

### `remove_all`

```duckstruct nocheck
f remove_all(path: string | bytes): Task<Result<boolean, FileError>>
```

Removes a folder and everything in it, as `rm -r` does.

It removes a file or a link too. It doesn't follow links, so a link in the folder to another
one leaves that one alone.

**Errors:** `FileError::NotFound` when there's nothing there.

### `rename`

```duckstruct nocheck
f rename(from: string | bytes, to: string | bytes): Task<Result<boolean, FileError>>
```

Moves a file or folder, replacing whatever is at `to`, in one step.

Anything that reads `to` finds the old one or the new one, never neither. Writing a new
version beside the file and renaming it over the old one is how to save without ever leaving
half a file. A folder can only replace an empty one.

**Errors:** both must be on the same file system: a move to another is `FileError::Failed`
with `EXDEV`. An error is about `from`, except `NotEmpty`, `Exists` and `IsFolder`, which are
about `to`.

```duckstruct
use file::{ read, write, rename }

write("chats.json", "[]").await?
write("chats.json.tmp", "[\"hi\"]").await?
rename("chats.json.tmp", "chats.json").await?
print(read("chats.json").await?)   // ["hi"]
```

### `set_mode`

```duckstruct nocheck
f set_mode(path: string | bytes, mode: string): Task<Result<boolean, FileError>>
```

Sets a path's permissions, as `chmod` does.

They're written as [octal digits](#permissions): `"600"` is read and write for you alone,
`"755"` is what a program usually has.

**Errors:** a mode that isn't octal digits, such as `"rw"` or `"9"`, is `FileError::Failed`
with `EINVAL`.

### `temp_file`

```duckstruct nocheck
f temp_file(prefix: string = ""): Task<Result<TempFile, FileError>>
```

Makes a new, empty file in the temporary folder, which only you can read and write.

The temporary folder is `$TMPDIR`, or `/tmp`. The file is named `prefix` and six characters
no other file there has. It's a [`TempFile`](#tempfile), with its `path` and its `file`, a
[`File`](#file) open to read and write.

Closing it removes it. `with let` closes it at the end of its block, whatever happens in it.

**Errors:** a prefix with a `/` in it is `FileError::Failed` with `EINVAL`: to make one
somewhere else, make a folder there.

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

### `temp_folder`

```duckstruct nocheck
f temp_folder(prefix: string = ""): Task<Result<TempFolder, FileError>>
```

Makes a new, empty folder in the temporary folder, which only you can use.

It's made and named as [`temp_file`](#temp_file) makes and names files: a
[`TempFolder`](#tempfolder), with its `path`. Closing it removes it, with everything in it.

**Errors:** a prefix with a `/` in it is `FileError::Failed` with `EINVAL`.

### `write`

```duckstruct nocheck
f write(path: string | bytes, content: string, mode: string = ""): Task<Result<number, FileError>>
```

Writes text to a file, as the whole of it.

The file is made if it isn't there, and what was in it is replaced if it is. It returns the
number of bytes written.

With a `mode`, as [octal digits](#permissions), a new file is made with it, and a file that's
there is given it before anything is written, so there's no moment when someone else could
read what you write. That's how to write a file only you may read.

```duckstruct
use file::{ write, info }

write("askpass.sh", "#!/bin/sh\necho secret\n", mode="700").await?
print(info("askpass.sh").await?.mode)   // 700
```

### `write_bytes`

```duckstruct nocheck
f write_bytes(path: string | bytes, data: bytes, mode: string = ""): Task<Result<number, FileError>>
```

Writes bytes to a file, as the whole of it.

It's as [`write`](#write) is for text, `mode` too.

## Types

### `File`

```duckstruct nocheck
pub opaque struct File
```

A file that's open, to read and write a part at a time. [`open`](#open) returns one.

It has a cursor, where reading and writing happen, which moves past what's read or written.
[Positions](#positions), offsets and lengths count bytes. What's done with one `File` happens
[in the order it was asked for](#in-order).

Open one in a [`with let`](../../syntax/#closing-what-you-open-with-let), which closes it
when the block ends, however it ends, or call [`close()`](#fileclose).

**Errors:** a `File` written to when it was opened only to read, or read when it was opened
only to write, is `FileError::Failed` with `EBADF`; an offset or length that isn't a whole
number, or a cursor moved before the start, `EINVAL`. One used after `close()` is
`FileError::Closed`.

#### `File.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the file, after what was asked of it before, and lets go of its [lock](#locks).

It returns `false` if it was closed already.

#### `File.fd`

```duckstruct nocheck
f fd(self): Task<Result<Fd, FileError>>
```

Returns a copy of the file's descriptor, at its cursor, to send to another program over a
Unix socket with [`Connection.write_with_fds`](../net/#connectionwrite_with_fds).

The copy is an [`Fd`](../net/#fd), the program's to close; the file stays open. The two share
the cursor, as does the other program's when it's sent.

#### `File::from_fd`

```duckstruct nocheck
f from_fd(fd: Fd, path: string = ""): Task<Result<File, FileError>>
```

Returns the open file of `fd`, which it takes over: one received with
[`Connection.take_fds`](../net/#connectiontake_fds), say.

It can be read or written as the other program opened it. `path` is only what its errors
name; without it they name `fd` and the descriptor's number.

**Errors:** `FileError::Failed` with `EBADF` when `fd` isn't open, and `FileError::IsFolder`
for a folder.

#### `File.lock`

```duckstruct nocheck
f lock(self, shared: boolean = false): Task<Result<boolean, FileError>>
```

Waits until the file is locked for this `File`.

With `shared=true`, it waits until no `File` has it alone: several can share it, to read. See
[Locks](#locks).

```duckstruct
use file::{ open, OpenMode }
use time::{ within }

with let lockfile = open("store.lock", mode=OpenMode::Update).await? {
  match within(2000, lockfile.lock()).await {
    Result::Ok(value) => print("ours"),   // ours
    Result::Err(error) => print("another program is using the store"),
  }
}
```

#### `File.position`

```duckstruct nocheck
f position(self): Task<Result<number, FileError>>
```

Returns where the cursor is, from the start.

#### `File.read`

```duckstruct nocheck
f read(self, max: number = 65536): Task<Result<Option<bytes>, FileError>>
```

Reads up to `max` bytes after the cursor, or `None` at the end.

#### `File.read_at`

```duckstruct nocheck
f read_at(self, offset: number, n: number): Task<Result<bytes, FileError>>
```

Reads `n` bytes from `offset`, without moving the cursor.

It returns fewer only at the end of the file.

#### `File.read_line`

```duckstruct nocheck
f read_line(self): Task<Result<Option<string>, FileError>>
```

Reads the next line, without its `\n` or `\r\n`, or `None` at the end.

**Errors:** `FileError::NotText` for a line that isn't UTF-8.

#### `File.read_to_end`

```duckstruct nocheck
f read_to_end(self): Task<Result<bytes, FileError>>
```

Reads all that's after the cursor.

#### `File.seek`

```duckstruct nocheck
f seek(self, offset: number, from: SeekFrom = SeekFrom::Start): Task<Result<number, FileError>>
```

Moves the cursor, and returns where it is then, from the start.

`offset` counts from where [`from`](#seekfrom) says: `seek(-5, SeekFrom::End)` is 5 bytes
before the end.

#### `File.size`

```duckstruct nocheck
f size(self): Task<Result<number, FileError>>
```

Returns how many bytes the file has.

#### `File.sync_to_disk`

```duckstruct nocheck
f sync_to_disk(self): Task<Result<boolean, FileError>>
```

Waits until what's been written is on the disk.

It's slow, so call it for what matters, not after every line. See
[Reaching the disk](#reaching-the-disk).

#### `File.truncate`

```duckstruct nocheck
f truncate(self, length: number): Task<Result<boolean, FileError>>
```

Cuts the file to `length` bytes, or adds zeros up to it.

What's after `length` is gone, and a file shorter than that gets zeros. The cursor doesn't
move. To drop a half-written record at the end of a file after a crash, where each record is
3 bytes:

```duckstruct
use file::{ open, write, OpenMode }

write("store.bin", "ok;ok;o").await?
with let store = open("store.bin", mode=OpenMode::Update).await? {
  let size = store.size().await?
  store.truncate(size - size % 3).await?
  print(store.size().await?)   // 6
}
```

#### `File.try_lock`

```duckstruct nocheck
f try_lock(self, shared: boolean = false): Task<Result<boolean, FileError>>
```

Locks the file if nobody else has, and returns whether it did.

It doesn't wait: it returns `false` when another has it. See [Locks](#locks).

#### `File.unlock`

```duckstruct nocheck
f unlock(self): Task<Result<boolean, FileError>>
```

Lets go of the lock.

#### `File.write`

```duckstruct nocheck
f write(self, data: bytes): Task<Result<number, FileError>>
```

Writes bytes at the cursor, and returns how many.

A file opened with `Append` is written at its end (see [Appending](#appending)). There's no
`flush()`, as nothing is kept back: each write goes to the system (see
[Reaching the disk](#reaching-the-disk)).

#### `File.write_at`

```duckstruct nocheck
f write_at(self, offset: number, data: bytes): Task<Result<number, FileError>>
```

Writes bytes at `offset`, without moving the cursor, and returns how many.

**Errors:** on a file opened with `Append`, which is written only at its end.

#### `File.write_text`

```duckstruct nocheck
f write_text(self, text: string): Task<Result<number, FileError>>
```

Writes text at the cursor, as UTF-8, and returns how many bytes.

### `FileError`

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

Why a file couldn't be used. When one can't be, the `Result` is an `Err` holding a
`FileError`.

`code` is the system's name for what went wrong, such as `EXDEV` or `ENOSPC`. A `File`
written to when it was opened only to read, or read when it was opened only to write, is
`Failed` with `EBADF`; and an offset or length that isn't a whole number, or a cursor moved before the start, `EINVAL`. An
error from [`rename`](#rename) is about `from`, except `NotEmpty`, `Exists` and `IsFolder`,
which are about `to`.

A program that uses `file` has `FileError` without importing it. It implements
[`Error`](../prelude/#error), so `?` at the top level stops the program with a message such
as `file not found: config.txt`. Its `message()`s are:

| Variant | `message()` |
| --- | --- |
| `NotFound` | `file not found: ` and the path |
| `Denied` | `permission denied: ` and the path |
| `Exists` | `already exists: ` and the path |
| `NotEmpty` | `folder isn't empty: ` and the path |
| `NotFolder` | `not a folder: ` and the path |
| `IsFolder` | `is a folder: ` and the path |
| `Failed` | `couldn't use file: ` and the path, then the code in brackets if there is one |
| `NotText` | `not UTF-8 text: ` and the path, then `, from byte ` and `at` |
| `Closed` | `the file is closed: ` and the path |

```duckstruct
use file::{ read }

match read("settings.txt").await {
  Result::Ok(value) => print(value),
  Result::Err(error) => print("using defaults (" + error.message() + ")"),
}
```

### `FileKind`

```duckstruct nocheck
pub enum FileKind { File, Folder, Link, Other }
```

What's at a path: a file, a folder, a symbolic link, or something else. Something else is a
device, a socket, and so on. It's an [`Info`](#info-type)'s `kind`, and it's `Link` only when
[`info`](#info) was told not to follow links.

### `Info` (type)

```duckstruct nocheck
pub struct Info {
  kind: FileKind,     // File, Folder, Link or Other (a device, a socket, ...)
  size: number,       // in bytes
  modified: number,   // when it was last written: milliseconds since 1970, as `time::now()` returns
  mode: string,       // its permissions, as octal digits: "644"
  modified_ns: i64,   // `modified`, in nanoseconds
  changed_ns: i64,    // when it, or its permissions, owner or names last changed, in nanoseconds
  inode: u64,         // which file it is on its device
  device: u64,        // which device it's on
  user: u32,          // the number of the user it belongs to
  group: u32,         // the number of the group it belongs to
}
```

What [`info`](#info) and [`infos`](#infos) say about a path. `mode` is written as
[`set_mode`](#set_mode) takes it. Two paths with the same `inode` and `device` are the same file. A
file that has been written since it was last looked at nearly always differs in one of these, so a
program can keep them to tell which files it needn't read again, as git and make do. How fine the
times are is up to the file system: some keep whole seconds, or steps of a few milliseconds.

### `Listed`

```duckstruct nocheck
pub struct Listed {
  name: bytes,      // without the folder it's in
  kind: FileKind,   // File, Folder, Link or Other (a device, a socket, ...)
}
```

Something in a folder, as [`entries`](#entries) returns it. The name is bytes, as it may not be UTF-8:
[`to_text_lossy`](../bytes/#to_text_lossy) makes it text. A symbolic link is a `Link`, whatever it links to.

### `OpenMode`

```duckstruct nocheck
pub enum OpenMode {
  Read,     // to read; it must be there
  Write,    // to write; made if it isn't there, and emptied if it is
  Append,   // to write at its end; made if it isn't there
  Update,   // to read and write; made if it isn't there, and never emptied
  New,      // to read and write a file that isn't there yet: `FileError::Exists` if it is
}
```

How [`open`](#open) opens a file. A file opened with `Append` is written only at its end, even
when another program appends to it too: see [Appending](#appending).

### `SeekFrom`

```duckstruct nocheck
pub enum SeekFrom { Start, Current, End }
```

Where [`File.seek`](#fileseek) counts from. It's the start of the file, where the cursor is,
or the end.

### `TempFile`

```duckstruct nocheck
pub struct TempFile {
  path: string,
  file: File,   // open to read and write
}
```

A file made for the program alone, by [`temp_file`](#temp_file).

#### `TempFile.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the file, and removes it after what was asked of it before.

It returns whether the file was open. Closing it again does nothing. A `with let` calls it at
the end of its block.

### `TempFolder`

```duckstruct nocheck
pub struct TempFolder {
  path: string,
}
```

A folder made for the program alone, by [`temp_folder`](#temp_folder).

#### `TempFolder.close`

```duckstruct nocheck
f close(self): boolean
```

Removes the folder, and everything in it, after what was asked before.

A `with let` calls it at the end of its block.

## Notes

### Paths

A path is used as it's written, from the folder the program is in
([`os::cwd()`](../os/#cwd), which [`os::chdir`](../os/#chdir) changes). `~` isn't your home
folder: that's [`os::env("HOME")`](../os/#env).

A path is a `string` or `bytes`. On Linux a name can be any bytes but `/` and 0, and one that isn't
UTF-8 can't be a string without being changed. So a program that must work with whatever names there
are, as a backup must, lists them with [`list_bytes`](#list_bytes) and uses them as bytes. An error
names such a path with what isn't UTF-8 replaced with `�`. macOS has only names that are UTF-8.

A path with a 0 in it is an error, `FileError::Failed` with the code `EINVAL`, as the system
would take what's before the 0 for the whole path.

### Text

Text is read and written as UTF-8. A file that isn't UTF-8 can't be read as text, with
[`read`](#read) or [`File.read_line`](#fileread_line), but can be read as bytes.

### Permissions

Permissions are written as octal digits, as `chmod` takes them: `"600"` is read and write for
you alone, `"755"` is what a program usually has. [`set_mode`](#set_mode) sets them,
[`write`](#write) and [`write_bytes`](#write_bytes) take them as `mode`, and set
exactly those whatever the umask (see [`default_mode`](#default_mode)), [`open`](#open) as
`permissions`, and [`Info`](#info-type) has them as `mode`.

### Positions

Positions, offsets and lengths in a [`File`](#file) count bytes, from 0.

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

Where several tasks share a file, [`read_at`](#fileread_at) and [`write_at`](#filewrite_at)
say where each one reads or writes, so none depends on where another left the cursor.

### Appending

A file opened with `Append` is written only at its end, even when another program appends to
it too: each write lands whole, after everything before it. [`write_at`](#filewrite_at) on
one is an error.

### Reaching the disk

When a write's task is done, the bytes are with the system: another program reading the file
sees them, and they survive your program ending. They reach the disk a little later. When
they must survive a crash of the whole machine, as a database's must, await
[`sync_to_disk()`](#filesync_to_disk) after writing. (On macOS it's `F_FULLFSYNC`, as a plain
`fsync` there can leave them in the drive's cache.) It's slow, so call it for what matters,
not after every line.

There's no `flush()`, as nothing is kept back: each `write` goes to the system.

### Locks

A lock keeps two programs, or two parts of one, from writing the same file at once.
[`lock()`](#filelock) waits until it's this `File`'s alone, and `lock(shared=true)` until no
`File` has it alone: several can share it, to read. [`try_lock()`](#filetry_lock) doesn't
wait, and returns `false` when another has it. [`unlock()`](#fileunlock) lets go of it, and so
does closing the `File`, or the program ending.

Locks are advisory: they keep out only those that ask for one, not a program that just
writes. They belong to a `File`: two `File`s of one path don't share one, even in one
program. A `lock()` that has to wait asks again every few milliseconds, up to 50, so one
freed by another program is taken soon after, and a [`within`](../time/#within) around it can
give up.

### Threads

The work happens on helper threads, so other tasks run meanwhile. When no other task is waiting, what's
quickly done (reading or writing up to 64 KiB, or asking about a path) happens at once instead, which saves
the time it takes to hand it over: some 25 microseconds.

## See also

- [`os`](../os/): the folder the program is in, environment variables, and the temporary
  folder.
- [`path`](../path/): joining and taking apart paths, and the wildcards `glob` uses.
- [`bytes`](../bytes/): what `read_bytes` returns.
- [Async](../../async/) and [Errors](../../errors/): awaiting tasks and taking `Result`s apart.
- [Building a JSON API](../../../guide/json-api/): a service that keeps its data in a file.
