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

## `from_code`

`from_code(n)` gives the character with code point `n`, the other way from a string's
[`code()`](../strings/#from_code): `from_code(233)` is `"é"`.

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
[`HttpError`](../http/#httperror), [`WebSocketError`](../websocket/#websocketerror) and [`SqliteError`](../sqlite/#sqliteerror) are.

## `TextError`

```duckstruct nocheck
struct TextError { at: number, byte: number }
```

Why bytes aren't UTF-8 text: what [`b.to_text()`](../bytes/#text) gives when they
aren't. It implements `Error`.

## `Set`

```duckstruct nocheck
struct Set<T> { ... }
```

Values each held once: see [Sets](../sets/). `xs.to_set()` or `Set::of(xs)` makes one from
an array, and `Set::empty()` an empty one.

## Methods

Strings, bytes, arrays and maps have methods without a `use`: see [Strings](../strings/),
[Bytes](../bytes/), [Arrays](../arrays/), [Maps](../maps/) and [Sets](../sets/). Numbers have `to_fixed` and
`to_hex`: see [Methods on numbers](../strings/#methods-on-numbers). They have `to_le_bytes` and
`to_be_bytes`: see [Numbers in bytes](../bytes/#numbers-in-bytes), with bytes' `read_u32_le`
and the rest. They have `to_bits`, and `f64::from_bits` and `f32::from_bits` turn bits back into a float: see
[Number types](../../core-types/#number-types).

## Using your own

You can use any of the prelude's names for something of your own: a `struct Result` with
the score of a game, or an `Error` that isn't a trait. In that file the name means yours.
The prelude and the modules you use go on meaning the prelude's, so `json`, `file` and
the rest work as before. `NetError` and the other names a module adds are the same.

What the file can't do is name the prelude's:

- **With your own `Option`,** the methods that give the prelude's aren't there, as you
  couldn't take what they give apart: `xs.get(i)`, `xs.find(keep)`, `xs.position(keep)`
  and the other methods of their traits (`any`, `all`), `xs.first()`, `xs.last()`,
  `xs.min_by(key)`, `xs.max_by(key)`, `s.to_number()`,
  `s.strip_prefix(t)`, `s.strip_suffix(t)`, and a map's `m.get(k)`. With your own
  `Result`, `b.to_text()` isn't.
- **With your own `Result`,** `match` can't take apart what `parse(text)` gives, say, but
  `?` works on it.
- **With your own `Error`,** `?` at the top level of a program can't report your own error
  types, as they can't implement the prelude's `Error`.

`?`, and a `for` loop that starts from its first element, also work with your own `Result`
or `Option` in that file if it has the prelude's variants and fields, such as
`enum Option { Some { value: number }, None }`.

An `Option`, `Result`, `TextError` or `Error` declared just as the prelude's is the same
as the prelude's, and changes nothing.
