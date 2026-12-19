# Errors: `Result`, `?` and `.await`

Status: built (steps 1–4 below).

## Goal

Let a function that can fail say so in its type, make callers deal with the failure,
and make passing a failure up to the caller one character. Today a failed `file::read`
gives `""`, which can't be told apart from an empty file.

## Decisions

- **Errors are values, not exceptions.** A failure is returned like any other value, and
  `match` makes the caller handle each case.
- **`Result<T, E>` and `Option<T>` are ordinary generic enums** in the standard library:

  ```duckstruct
  enum Result<T, E> { Ok { value: T }, Err { error: E } }
  enum Option<T> { Some { value: T }, None }
  ```

  Wrapping the success value (rather than returning a union like `string | FileError`)
  keeps "an error you asked for" apart from "an error that happened", and keeps
  `Option<Option<T>>` two levels deep. Unions of the bare value and the error were
  considered and set aside for these reasons; they would also have needed `?` to decide
  by type which members are failures.
- **Error types are enums**, one per area, with a message:

  ```duckstruct
  enum FileError {
    NotFound { path: string },
    Denied { path: string },
  }
  impl Error for FileError {
    f message(self) = match self { ... }
  }
  ```

- **Postfix `?`** on a `Result` gives the `Ok` value, or returns the `Err` from the
  function; on an `Option`, the `Some` value or returns `None`. It works on any type
  implementing a trait for it (the `Try` idea from Rust), so other types can opt in. The
  function's result type is inferred to include what `?` may return.
- **Postfix `?` chains**: `read(p).await?.trim()`. Prefix `try` was considered; brackets
  pile up in chains (`(try (try a()).b).c`), so `?` is postfix as in Rust.
- **`await` has a postfix form, `x.await`**, alongside the prefix `await x`, so a chain
  reads left to right: `read(p).await?.trim()`. They mean the same thing. `await` is a
  keyword, so `x.await` can't be a field. Making prefix `await` apply wherever the task
  is in a chain was rejected as unpredictable; postfix `!` was considered and rejected
  (it collides with `!=`, reads as "unwrap" in other languages, and is easy to miss for a
  point where the code pauses).
- **`?` at the top level** of a program prints the error's `message()` and exits with
  status 1, so short scripts can use `?` freely and still fail cleanly.
- **Bugs still stop the program**: a missing array element, a failed `match` fallback.
  Those are mistakes in the program, not failures to handle.

## The standard library

`file::read` gives `Task<Result<string, FileError>>`; `file::write` gives
`Task<Result<number, FileError>>`, the number of bytes written. Existing code that used
their results directly now needs `?` or a `match`.

## Decided since

- **An ignored `Result` warns** (`type::unused_result`): a statement whose value is a
  `Result`, or a `Task` of one (fire-and-forget work whose error nobody would see).
  `let _ = ...` says it's meant, and silences it.
- **A successful `write` gives the number of bytes written**: `Result<number,
  FileError>`. A unit type (Rust's `()`) would be cleaner but is a new concept for one
  function; `write` can switch if one comes along.
- **`?` makes a function's result a `Result`**, inferred like `await` makes it a `Task`:
  a function containing `?` gives `Result<T, E>`, its normal result wrapped in `Ok`, where
  `E` is the union of what its `?`s can return (`Result<string, FileError | ParseError>`).
  It always wraps, even a result that's already a `Result` (pass one on with `other()?`),
  so it's never a guess. `?` on an `Option` likewise gives `Option<T>`, wrapping in `Some`;
  mixing the two in one function is an error. A result annotation states what callers get
  (`f load(p): Result<string, FileError>`, or `Task<Result<...>>` when async).

## As built (step 3)

- **The prelude** (`crates/hir/ds/prelude/core.ds`, loaded by `crates/hir/src/prelude.rs`): `Result`, `Option` and `Error` are
  written in duckstruct and added to every program that doesn't define the name itself.
  Unused, they cost nothing in the output. A program's own item of one of
  these names used to take the prelude's place for the prelude's and the modules' code
  too, so a different `Error` didn't compile at all, and a different `Option` broke
  `json`. Now it hides the prelude's from the program's code only (`hir::prelude`'s
  `Redefined`): the rest mean the prelude's, under another name (`__ds_prelude/Option`, as
  a module's item would have). One declared just as the prelude's is takes its place. The
  compiler asks what `Result`, `Option` and `FileError` are called (`prelude_name`, or
  `compilers_enum` for `?` and `for ... ||`, which in the program's code work with its own
  if that has the same variants). A module's own names are treated the same way, in its own
  code (`redefined_in`), so it means the same used from another file as checked by itself.
- **`?` is built in for `Result` and `Option`.** Opening it to other types through a
  trait (the `Try` idea above) is left until a type needs it.
- **An `impl` for an enum** is one for each variant, and a method call on a value that
  may be any of them is decided when the program runs.
- **`let _ = value`** is an expression statement (so any number of them is fine), not a
  variable.
- On JavaScript, a `?` that fails throws a small marker object that the function's body
  catches and returns, since blocks and `match`es are functions there. On LLVM it is a
  `ret` from the failing branch; for an unannotated function the result kind is joined
  from its value and every failure's kind once the body is lowered.
- A program test can expect a failure: `name.err` holds its stderr, with status 1.

## As built (step 4)

- **`FileError`** has three variants, each with the `path`: `NotFound` (it, or a folder
  on the way, isn't there), `Denied` and `Failed` (anything else). Its `Error` impl gives
  messages like `file not found: a.txt`. It's part of the prelude of a program that uses
  `file` (and of the module itself), so `FileError::NotFound` needs no import.
- **JavaScript:** the module's `read` and `write` are duckstruct, building the `Result`
  from what the built-in leaves give, `{ ok, text | bytes, code }`, where `code` is Node's
  `ENOENT`, `EACCES`, ...
- **LLVM:** `f_read` gives a null string on failure and `f_write` -1 (else the bytes
  written); `access()` then tells a missing file from a forbidden one. An async call is a
  small generated coroutine that awaits the helper thread's job and builds the `Result`.
- Two fixes found on the way: a module's private functions are now emitted in its
  JavaScript (they were left out), and a call is async because its function is, not
  because an argument awaits (`show(read(p).await)` was typed as a task).
- Since then, a part of a pattern can name a type (`Result::Err { error:
  FileError::NotFound { path } }`), and the checker counts such cases toward covering
  the value: a `match` of `Ok` and each `FileError` variant needs no other case.

## Steps

1. Postfix `.await` (independent of generics).
2. Generics (`docs/design/generics.md`, to be written).
3. `Result`, `Option`, the `?` trait and `?`, `Error` and the top-level exit.
4. `FileError`, and `file::read`/`file::write` returning `Result`s; examples, docs and
   tests updated.
