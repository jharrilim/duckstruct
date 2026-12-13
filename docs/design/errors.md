# Errors: `Result`, `?` and `.await`

Status: design, waiting on generics. The shape below is decided; `Result<T, E>` and
`Option<T>` need generic types, so error handling is built once generics land. Postfix
`.await` doesn't depend on them and can be built any time.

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

## Open questions

- Whether to warn when a `Result` is ignored (Rust's `#[must_use]`), including the result
  of a fire-and-forget task.
- What a successful `write` gives.
- What `?` does in a function whose other returns aren't a `Result` (Rust requires the
  function to return one; inference could make it one).

## Steps

1. Postfix `.await` (independent of generics).
2. Generics (`docs/design/generics.md`, to be written).
3. `Result`, `Option`, the `?` trait and `?`, `Error` and the top-level exit.
4. `FileError`, and `file::read`/`file::write` returning `Result`s; examples, docs and
   tests updated.
