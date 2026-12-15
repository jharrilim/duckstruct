---
title: file
description: Reading and writing files.
---

```duckstruct nocheck
use file::{ read, write, read_bytes, write_bytes }
```

`file` is a builtin module: `use file::...` means this one, not a `file.ds` of your own.
It needs a native build: see [Targets](../../cli/#targets).

| Function | Gives |
|---|---|
| `read(path: string)` | a `Task<Result<string, FileError>>`: the file's contents, as text |
| `write(path: string, contents: string)` | a `Task<Result<number, FileError>>`: the number of bytes written |
| `read_bytes(path: string)` | a `Task<Result<bytes, FileError>>`: the file's contents, as [bytes](../bytes/) |
| `write_bytes(path: string, data: bytes)` | a `Task<Result<number, FileError>>`: the number of bytes written |

Text is read and written as UTF-8. A file that isn't UTF-8 can't be read as text, but
can be read as bytes.

All four are async: `await` them, or run them to completion with `sync` (see
[Async](../../async/)). Their values are `Result`s, which `?` takes apart (see
[Errors](../../errors/)).

```duckstruct
use file::{ read, write, read_bytes, write_bytes }

write("note.txt", "  remember the milk  ").await?
print(read("note.txt").await?.trim())

write_bytes("data.bin", [0, 1, 255].to_bytes()).await?
print(read_bytes("data.bin").await?.to_hex())   // 0001ff
```

## `FileError`

When a file can't be read or written, the `Result` is an `Err` holding a `FileError`:

```duckstruct nocheck
enum FileError {
  NotFound { path: string },  // it isn't there (or a folder on the way isn't)
  Denied { path: string },    // not allowed
  Failed { path: string },    // anything else
  NotText { path: string, at: number },  // `read` of a file that isn't UTF-8, from byte `at`
}
```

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

On the LLVM backend, the reading and writing happens on a helper thread, so other tasks
run meanwhile.
