---
title: toml
description: TOML configuration files read into a Json, and a Json written as TOML.
tableOfContents:
  maxHeadingLevel: 4
---

[TOML 1.0](https://toml.io/en/v1.0.0) text, as configuration files are written, read into a
`Json`, and a `Json` written back as TOML. A program reads its own settings with
[`Type::from_json`](../json/#typefrom_json), as it does JSON.

```duckstruct nocheck
use toml::{ parse, stringify, TomlError }
```

**Backends:** both. `toml` is a builtin module: `use toml::...` means this one, not a
`toml.ds` of your own.

```duckstruct
use toml::{ parse }

struct Server { host: string, port: i32 }
struct Config { name: string, server: Server }

let text = "name = \"duck\"\n\n[server]\nhost = \"localhost\"\nport = 8080\n"
match parse(text) {
  Result::Ok { value } => match Config::from_json(value) {
    Result::Ok { value } => print(value.server.port),   // 8080
    Result::Err { error } => print(error.message()),
  },
  Result::Err { error } => print(error.message()),
}
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`parse`](#parse) | Returns the value TOML `text` holds, as a `Json` object. |
| [`stringify`](#stringify) | Returns `value` as TOML text. |

### Types

| Name | Description |
| --- | --- |
| [`TomlError`](#tomlerror) | What's wrong with TOML text, and on which line and column, or with a value to write. |

## Functions

### `parse`

```duckstruct nocheck
f parse(text: string): Result<Json, TomlError>
```

Returns the value TOML `text` holds, as a `Json` object. It reads all of TOML 1.0; see
[Values](#values) for what each kind of value becomes.

- A table (`[a.b]`, a dotted key, an inline table `{ x = 1 }`) is a `Json::Object`, with
  its keys in the order the text first gives them.
- An array of tables (`[[a]]`) is a `Json::Array` of objects.

**Errors:** a [`TomlError`](#tomlerror), with the line and column. These include:
- a key or table defined twice, or a table defined after a dotted key made it;
- a bad escape, or a string that's never closed;
- an integer too big to hold exactly, or a date that doesn't exist;
- a value without quotes that isn't a number, a boolean or a date (`name = duck`).

```duckstruct
use toml::{ parse }

print(parse("[owner]\nname = \"Tom\"\n\n[[point]]\nx = 1\n\n[[point]]\nx = 2\n"))
// Result::Ok { value: Json::Object { fields: [Field { key: "owner", ... }, Field { key: "point", ... }] } }

match parse("a = 1\na = 2\n") {
  Result::Ok { value } => print(value),
  Result::Err { error } => print(error.message()),   // `a` is defined twice at line 2, column 1
}
```

### `stringify`

```duckstruct nocheck
f stringify(value: Json): Result<string, TomlError>
```

Returns `value` as TOML text, which [`parse`](#parse) reads back as the same value, though a
table's keys can come back in another order.
- An object in it is written as a `[table]`, and an array of objects as an
  `[[array of tables]]`.
- In a table, its other values come first, one `key = value` to a line, then its tables.
- Keys are written bare when they're letters, digits, `_` and `-`, and in quotes otherwise.

TOML has no null, so a field whose value is `Json::Null` is left out. `Type::from_json`
reads a missing field as `Option::None`, so a struct written with
[`to_json`](../json/#typeto_json) and this comes back the same.

**Errors:** a [`TomlError`](#tomlerror) whose line and column are 0: a top level that isn't
an object (TOML's top level is a table), or a null in an array.

```duckstruct
use toml::{ stringify }
use json::{ Json, Field }

let doc = Json::Object { fields: [
  Field { key: "name", value: Json::String { value: "duck" } },
  Field { key: "server", value: Json::Object { fields: [Field { key: "port", value: Json::Number { value: 8080 } }] } },
] }
match stringify(doc) {
  Result::Ok { value } => print(value),
  // name = "duck"
  //
  // [server]
  // port = 8080
  Result::Err { error } => print(error.message()),
}
```

## Types

### `TomlError`

```duckstruct nocheck
pub struct TomlError {
  reason: string,
  line: i32,       // counted from 1; 0 for an error writing
  column: i32,     // which character of the line, counted from 1
}
```

What's wrong with TOML text, and on which line and column, or with a value to write. It
implements `Error`: its `message()` is `reason`, then ` at line `, the line, `, column ` and
the column, when there's a line.

## Notes

### Values

| TOML | `Json` |
| --- | --- |
| `"basic"`, `'literal'`, and the `"""` and `'''` strings of many lines | `Json::String` |
| `42`, `0xff`, `0o755`, `0b101`, `1_000` | `Json::Number` |
| `3.14`, `5e+22`, `inf`, `-inf`, `nan` | `Json::Number` |
| `true`, `false` | `Json::Bool` |
| `1979-05-27T07:32:00Z`, `1979-05-27`, `07:32:00` | `Json::String`, as RFC 3339 writes it |
| `[1, "two"]` | `Json::Array` |
| `[table]`, `{ inline = "table" }`, dotted keys | `Json::Object` |
| `[[array of tables]]` | `Json::Array` of `Json::Object`s |

- **Integers** must fit in a `Json::Number` exactly: up to 2<sup>53</sup> - 1 either side of
  0. A bigger one is an error, rather than read as a number close to it.
- **Dates and times** are checked (no 30 February, no hour 24) and kept as text: `T` and `Z`
  in capitals, and a space between the date and time written as `T`. A date or time is the
  value of a `string` field when it's read into a struct.
- **An integer and a float** are both a `Json::Number`, so `1.0` reads as `1`. `stringify`
  writes a whole number as an integer, and `inf` and `nan` as TOML writes them.
- A byte order mark at the very start isn't part of the text, and lines end with `\n` or
  `\r\n`.

## See also

- [`json`](../json/) for `Json` and `Type::from_json`.
- [`file`](../file/) for reading and writing files.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/data-formats.md).
