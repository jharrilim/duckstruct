---
title: Prelude
description: What every program has without a use.
---

Every program has these without a `use`.

## `print`

`print(x)` writes a value on its own line. Numbers are written the way JavaScript
writes them (`3.5`, `120`, `0.30000000000000004`), with either backend. It gives no
value, so its result can't be used.

```duckstruct
print("hello")   // hello
print(1 + 2)     // 3
```

## `Option`

```duckstruct nocheck
enum Option<T> { Some { value: T }, None }
```

A value that may not be there, such as what [`xs.get(i)`](../arrays/#taking-elements-out)
and [`xs.find(keep)`](../arrays/#searching) give. See
[Errors](../../errors/) for taking one apart.

## `Result`

```duckstruct nocheck
enum Result<T, E> { Ok { value: T }, Err { error: E } }
```

The value of something that can fail: `Ok` with its value, or `Err` with what went
wrong, such as [`read`](../file/) gives. `?` passes an `Err` on; see
[Errors](../../errors/).

## `Error`

```duckstruct nocheck
trait Error { f message(self): string }
```

An error that can describe itself. When `?` at the top level of a program meets an
`Err` whose error implements `Error`, the program stops with its message;
[`FileError`](../file/#fileerror), [`NetError`](../net/#neterror),
[`HttpError`](../http/#httperror) and [`SqliteError`](../sqlite/#sqliteerror) are.

## `TextError`

```duckstruct nocheck
struct TextError { at: number, byte: number }
```

Why bytes aren't UTF-8 text: what [`b.to_text()`](../bytes/#text) gives when they
aren't. It implements `Error`.

## Methods

Strings, bytes and arrays have methods without a `use`: see [Strings](../strings/),
[Bytes](../bytes/) and [Arrays](../arrays/).

## Using your own

The prelude's `Option`, `Result`, `Error`, `TextError` and its traits for arrays,
strings and bytes are written in
Duckstruct, and a program can define its own instead. A program that defines its own
`Option`, say, keeps its own, and then the prelude items that use `Option`, such as
`xs.get(i)`, `xs.find(keep)` and `s.to_number()`, aren't there.

Your own `Error`, whatever it is, only hides the prelude's. `TextError`, `JsonError` and
the others still implement the prelude's, so their `message()` is there. Two things need
the prelude's `Error`, and so don't work with your own:

- `?` at the top level of a program can't report your own error types, as they can't
  implement the prelude's `Error`.
- A parameter of your `Error` type doesn't take a `JsonError`, say.

A trait with just `f message(self): string` is the same as the prelude's, and takes its
place in both.
