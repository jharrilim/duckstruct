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
| `list_bytes(path)` | `[bytes]`: the same, each as its bytes |
| `info(path, follow_links = true)` | `Info { kind, size, modified, mode, modified_ns, changed_ns, inode, device, user, group }` |
| `infos(paths, follow_links = true)` | `[Result<Info, FileError>]`: `info` of each, as one job |
| `make_link(target, path)` | makes a symbolic link |
| `read_link(path)`, `read_link_bytes(path)` | where one points |
| `default_mode(mode = "666")` | `mode` less the umask |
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
3. **`info` follows links,** as a program usually wants what a path leads to, unless
   `follow_links` is false. Its `kind` is a `Link` only then. (`Link` came later, for programs that
   keep track of files, as git does; a `match` of every `FileKind` had a case to add.) `modified` is whole milliseconds since 1970, as `time::now()` gives, and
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

10. **A path is `string | bytes`,** not a type of its own or a second set of functions: every
    function takes one that isn't UTF-8 as it takes any other, and a program that never meets one
    sees no difference. Only what gives names or targets has two (`list` and `list_bytes`), as
    `read` and `read_bytes` are two. A `FileError`'s `path` is still text, for its message.
11. **`infos` is one job for many paths.** Each job is a hand over to the helper thread and back,
    28 µs measured, which for the 100,000 files of a large repository is 2.8 s. As one job they take
    46 ms (110 ms for paths that aren't there), of which the system's `lstat` is most.
12. **A NUL in a path is `EINVAL`.** The system takes a path to its first NUL, so `"a.txt\0.png"`
    was `a.txt`: a check of the ending said one thing and the system did another.
13. **`mode` stays exact, and the umask is asked for.** `write(..., mode="777")` under a umask of 077
    makes a file with 777, and programs may count on that. Rather than give the umask and leave each
    program to take it from octal digits, `default_mode("777")` gives what's left. On Linux it's read
    from `/proc/self/status`, as `umask()` can only be read by setting another, which files made on
    another thread at that moment would get.
14. **What takes no time is done at once,** on the thread that asks, when nothing else is waiting there. Handing a
    call to the helper thread and back takes 24 µs, and most calls take less than one: the hand over
    keeps other tasks going, and there are none. Before and after, each on Linux:

    | | Before | After |
    |---|--:|--:|
    | `read_bytes` of 6 bytes | 24.5 µs | 1.6 µs |
    | `exists` | 25 µs | 0.5 µs |
    | `read_bytes` of a file that isn't there | 50 µs | 0.45 µs |
    | `File.read_at` of 100 bytes | 27 µs | 0.45 µs |
    | `read_bytes` of 6 bytes, 20,000 asked for at once | 4.5 µs | 1.7 µs |

    What's more than 64 KiB, and what the system takes its time over (`remove_all`, `sync`), still goes to the
    helper, as a task that's ready to go on would wait for it.
15. **What can block for good has a helper of its own.** Opening or reading a named pipe waits until something's
    written to it. On the helper everything shares, the write came after it, and the program stopped for good.

16. **`entries` lists many folders in one job, and says what each thing is.** Walking a large tree was a `list` of
    each folder and an `info` of every name, though the system says both as it lists (`d_type`). It gives the kind
    of a link itself, as `info` does only when it's asked to: following one takes a call for each.
17. **A large batch is shared among threads.** `infos` of more than 512 paths and `entries` of more than 32 folders
    have up to 8 threads, or as many as there are processors. They start for the job and end with it, which takes
    some 50 µs each, so that none wait for the next one.
    The folder that all the paths are in is opened first, for 16 or more, and they're looked up from there. The
    system would go through each folder of each path again, which was half the time for files nine folders deep: `infos`
    of 200 took 206 µs, and takes 96. A path that isn't in it, as `a//b` isn't in `a/`, goes the usual way.

18. **`map` gives plain `bytes`,** not a type of its own, so all that takes bytes takes them. The file is mapped with a
    counted block's header right before it, and a tag that has `ds_free` unmap it (`MAPPED` in `runtime.rs`). The mapping
    is private: writing the header, or changing bytes in place that nothing else has, copies that page of it and leaves
    the file alone. The header has to be at a multiple of 8, so a part that starts elsewhere is read.
    - **The file changing** is the program's to avoid, as it is in every language: a shortened one is a `SIGBUS`. Going
      on after one would mean checking each read, or giving bytes that change as they're read.
    - **Small ones are read,** as asking the system for a page costs more than reading 64 KiB does.
    - Under AddressSanitizer blocks have no tags, so all are read.

## How it works

`read` and `write` without a mode, of more than 64 KiB, are as before: LLVM implements them itself, on the file
helper thread of `io.rs`, without a copy that `files.c` would make. The rest are compiled from the module's
source, over one leaf:

```duckstruct nocheck
__fs(what: number, path: bytes, arg: bytes, data: bytes)   // net's { ok, n, data, text }
```

`files.c` does each call at once if it's `quick` and nothing else is waiting (`ds_loop_alone`), and otherwise on a helper thread of its own, as the system's calls on files block
and can't be waited for with `poll()`. When one is done, it goes to the inbox of the
loop that asked (`ds_loop_help` in `net.c`), and its result to `net.c`, which finishes the task. A `within` that gives up on one makes it fail at once; the
call itself can't be stopped, and is forgotten when it's done.

- `list` gives the names with a `/` between each two, the one byte no name can have. (A NUL
  would end a native string there.)
- `info` gives 88 bytes: the name of what went wrong or zeros, the mode as text, and numbers.
  `infos` gives that for each of the paths, which it takes with a NUL between each two.
- An error is the system's name for it (`ENOENT`), which the module turns into a `FileError`.

- Reading a small file is one job (`READ_SMALL`), which asks what's there first. So a file that isn't there
  takes one call of the system's, rather than the four that guessing at why it couldn't be read took. It says so
  if the file isn't small, or isn't a file, and `io.rs` reads it then.
- What's done at once with an open file comes after what the helper was given before: only if the helper has
  nothing to do is it done here, and the helper starts nothing until it is (`ds_loop_claim`).

A program that uses these is linked with `net.c` and `files.c` (`DS_FILES`).

## Later

- A recursive walk, and temporary files.
- **Reading and writing a part of a file.** **Fixed after:** `open` and `File`, in
  [open-files.md](open-files.md).
- Copying.
- Links: making one, and `info` about a link itself. **Fixed after:** `make_link`, `read_link` and
  `follow_links`, above.
