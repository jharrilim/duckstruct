# Open files: `open`, and reading and writing a part at a time

Status: built.

Asked for in [jharrilim/duckstruct#20](https://github.com/jharrilim/duckstruct/issues/20), for an
embedded document store: an append-only file of length-prefixed records, scanned from record
boundaries, cut back after a crash, made durable with `fsync`, and guarded by a lock so two
programs don't write it at once. Before this, `file` read and wrote whole files, and `write`
emptied the file first. The user docs are the "Open files" section of
`site/src/content/docs/docs/reference/file.md`.

## The API

```duckstruct nocheck
use file::{ open, File, OpenMode, SeekFrom }

open(path, mode = OpenMode::Read, permissions = ""): Task<Result<File, FileError>>
enum OpenMode { Read, Write, Append, Update, New }
enum SeekFrom { Start, Current, End }
```

`File`'s methods are async and give `Result<_, FileError>`, but `close()`:

| | |
|---|---|
| `read(max)`, `read_line()`, `read_to_end()` | at the cursor, as `Connection`'s and `Child`'s are |
| `write(data)`, `write_text(text)` | at the cursor |
| `read_at(offset, n)`, `write_at(offset, data)` | at an offset, the cursor where it was (`pread`, `pwrite`) |
| `seek(offset, from)`, `position()`, `size()` | |
| `truncate(length)` | `ftruncate` |
| `sync_to_disk()` | `fsync`, or `F_FULLFSYNC` on macOS |
| `lock(shared)`, `try_lock(shared)`, `unlock()` | `flock` |
| `close()` | `boolean`, as every `close` is |

## Decisions

1. **Modes, not flags.** Five cover what's done, each a sentence long. `Update` is read and
   write, made if missing, never emptied: what a store opens its file with. `New` fails with
   `Exists` if the file is there (`O_EXCL`), which is how a lock file or a file only this
   program may make is made. Flags (`read=`, `write=`, `create=`, `truncate=`) can say things
   that make no sense, such as emptying a file opened to read.
2. **No `flush()`.** A `File` keeps nothing back: each `write` is a `write(2)`, so when its task
   is done the system has the bytes. A buffer in the program would be a second place to lose
   them, and a second call to forget. Reaching the disk is `sync_to_disk()`. (`sync` is a
   keyword.) On macOS that's `F_FULLFSYNC`, as plain `fsync` there leaves data in the drive's
   cache, as Rust's `sync_all` and SQLite do.
3. **What's done with a `File` happens in the order it was asked for.** Every job goes to
   `files.c`'s one helper thread, which takes them in order, so two writes asked for without
   an `await` between them can't swap. `read_at` and `write_at` are for tasks that share a file
   without sharing a cursor.
4. **`read_line` reads ahead,** in 64 KiB pieces, and gives back what it didn't use before
   anything else is done at the cursor (`lseek` back over it), so reading lines and then
   writing, seeking or asking `position()` sees the cursor where the program thinks it is.
   A line drops its `\n` or `\r\n`, as `Connection`'s does, and one that isn't UTF-8 is
   `NotText` (`at` counts from the line's start).
5. **`write_at` on an `Append` file is an error** (`EBADF`): on Linux `pwrite` to one appends
   whatever the offset says, so the call would quietly write somewhere else.
6. **`flock`, not `fcntl` locks.** A `fcntl` lock is the process's, and goes when *any* of its
   descriptors for that file is closed, so opening the file to read it elsewhere in the
   program would let go of the lock. A `flock` lock belongs to the open file, so two `File`s of
   one path don't share one, even in one program, and closing a `File` lets go of its lock.
   Descriptors are close-on-exec, so a child never holds one.
7. **A `lock()` that has to wait asks again,** starting at 1 ms and doubling up to 50 ms
   (`try_lock` and `time::sleep`, in the module's code). The design first had it block on a
   thread of its own. But a thread blocked in `flock` can't be stopped, so a `within` that gave
   up would leave it waiting, holding the file open, to take a lock nobody wants. A `File`
   closed meanwhile would be worse. Asking again costs a call every 50 ms while waiting, and
   up to 50 ms after the lock is freed, which suits a lock held for a program's lifetime.
8. **`permissions` apply whenever the mode can make the file,** whether it made it or not, as
   `write`'s `mode` does, so a file meant to be private is private. Not with `Read`.
9. **A folder can't be opened** (`IsFolder`), though `open(2)` allows it to read.
10. **Offsets and lengths are `number`s,** exact up to 2^53 bytes. One that isn't a whole
    number is `EINVAL`, not cut short.
11. **`FileError` gains `Closed { path }`,** for a `File` used after `close()`. As with #7's
    new cases, a `match` of every `FileError` has one more to cover.

## How it works

`open` is one more `__fs` job (9), whose `n` is the open file's number. The rest is a second
leaf:

```duckstruct nocheck
__fh(what, file, a, b, data)   // net's { ok, n, data, text }; `what` from 100
__fh_close(file)               // 1, or 0 if it was closed already
```

- The numbers are the program's, under a lock (`handles` in `files.c`). One is given when an
  `OPEN` job is done and forgotten at `close()`, and numbers aren't given twice, so a job for a
  closed one fails at once (`ECLOSED`, which the module makes `Closed`).
- A job carries its file's `handle`, which only the helper thread touches, or whoever has the helper
  (`ds_loop_claim`, in [files.md](files.md)). A pipe or a device has a helper of its own. It holds the descriptor, and
  what `read_line` read ahead. `close()` doesn't wait: it forgets the number and hands a close
  job to the helper thread, after what came before. If the program ends first, the system
  closes it.
- An `open` given up on (by `within`) is closed when it's done, as nobody has its number.

## Later

- **Reading at the end of a growing file** (`tail -f`): waiting for more rather than ending.
- **Memory-mapped files,** for a store that reads at random. **Fixed after:** `file::map`, in
  [files.md](files.md).
- **`lock` across machines:** `flock` on NFS is unreliable; that's the file system's to fix.
