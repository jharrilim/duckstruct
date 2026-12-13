# Errors: `Result`, `?` and `.await`

Status: being built. Steps 1–3 are done; `FileError` and the file functions are next.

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
`Task<Result<number, FileError>>` (or a unit-like success value, once decided). Existing
code that uses their results directly will need `?` or a `match`: the examples, the docs
and the async test programs.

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

- **The prelude** (`crates/hir/src/prelude.rs`): `Result`, `Option` and `Error` are
  written in duckstruct and added to every program that doesn't define the name itself.
  Unused, they cost nothing in the output.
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

## Steps

1. Postfix `.await` (independent of generics).
2. Generics (`docs/design/generics.md`, to be written).
3. `Result`, `Option`, the `?` trait and `?`, `Error` and the top-level exit.
4. `FileError`, and `file::read`/`file::write` returning `Result`s; examples, docs and
   tests updated.
