---
title: yaml
description: YAML documents - CI, compose and Kubernetes config - read into a Json, and a Json written as YAML.
tableOfContents:
  maxHeadingLevel: 4
---

[YAML 1.2](https://yaml.org/spec/1.2.2/) text, as CI, compose and Kubernetes files are
written, read into a `Json`, and a `Json` written back as YAML. A program reads its own
settings with [`Type::from_json`](../json/#typefrom_json), as it does JSON.

```duckstruct nocheck
use yaml::{ parse, parse_all, stringify, YamlError }
```

**Backends:** both. `yaml` is a builtin module: `use yaml::...` means this one, not a
`yaml.ds` of your own.

```duckstruct
use yaml::{ parse }

struct Server { host: string, port: i32 }
struct Config { name: string, servers: [Server] }

let text = "name: duck\nservers:\n- host: localhost\n  port: 8080\n"
match parse(text) {
  Result::Ok { value } => match Config::from_json(value) {
    Result::Ok { value } => print(value.servers[0].port),   // 8080
    Result::Err { error } => print(error.message()),
  },
  Result::Err { error } => print(error.message()),
}
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`parse`](#parse) | Returns the value a YAML document holds, as a `Json`. |
| [`parse_all`](#parse_all) | Returns the value of each document in YAML text, as `---` separates them. |
| [`stringify`](#stringify) | Returns `value` as a YAML document. |

### Types

| Name | Description |
| --- | --- |
| [`YamlError`](#yamlerror) | What's wrong with YAML text, and on which line and column. |

## Functions

### `parse`

```duckstruct nocheck
f parse(text: string): Result<Json, YamlError>
```

Returns the value a YAML document holds, as a `Json`.
- A mapping is a `Json::Object`, with its keys in order.
- A sequence is a `Json::Array`.
- A scalar is what YAML 1.2's core schema makes it: see [Scalars](#scalars).

Block and flow style, every kind of scalar, anchors and aliases, and merge keys (`<<`) are
read. Text with no document in it is `Json::Null`.

**Errors:** a [`YamlError`](#yamlerror), with the line and column. These include:
- a key given twice;
- indentation that doesn't line up, or a tab in it;
- a bad escape, or a quote or bracket that's never closed;
- an alias with no anchor before it;
- an integer too big to hold exactly;
- text of more than one document: read it with [`parse_all`](#parse_all).

What `Json` can't hold is an error too: a complex key (`? `), a key that's a collection, and a
tag other than YAML's own (see [Tags](#tags)).

```duckstruct
use yaml::{ parse }

print(parse("ports: [80, 443]\nnorway: NO\n"))
// Result::Ok { value: Json::Object { fields: [Field { key: "ports", value: Json::Array { ... } }, Field { key: "norway", value: Json::String { value: "NO" } }] } }

match parse("a: 1\na: 2\n") {
  Result::Ok { value } => print(value),
  Result::Err { error } => print(error.message()),   // `a` is defined twice at line 2, column 1
}
```

### `parse_all`

```duckstruct nocheck
f parse_all(text: string): Result<[Json], YamlError>
```

Returns the value of each document in YAML text, as `---` separates them (and `...` may end
them). A document with nothing in it is `Json::Null`, and for text with no document it returns
`[]`. Each document has its own anchors. A `%YAML` directive is skipped.

**Errors:** what [`parse`](#parse) returns, at the place in the document it's in.

```duckstruct
use yaml::{ parse_all }

match parse_all("---\nname: a\n---\nname: b\n") {
  Result::Ok { value } => print(value.length()),   // 2
  Result::Err { error } => print(error.message()),
}
```

### `stringify`

```duckstruct nocheck
f stringify(value: Json): string
```

Returns `value` as a YAML document, which [`parse`](#parse) reads back as the same value.
- Mappings and sequences are written in block style, nested by two spaces; empty ones are
  `{}` and `[]`.
- A string is plain when it would be read back as the same string, and in double quotes
  otherwise. That includes those YAML 1.1 readers would take for something else, like
  `"yes"` and `"010"`.
- A string of more than one line is a literal block scalar (`|`).

```duckstruct
use yaml::{ stringify }
use json::{ Json, Field }

let doc = Json::Object { fields: [
  Field { key: "name", value: Json::String { value: "duck" } },
  Field { key: "answer", value: Json::String { value: "yes" } },
  Field { key: "ports", value: Json::Array { items: [Json::Number { value: 80 }] } },
] }
print(stringify(doc))
// name: duck
// answer: "yes"
// ports:
//   - 80
```

## Types

### `YamlError`

```duckstruct nocheck
pub struct YamlError {
  reason: string,
  line: i32,       // counted from 1
  column: i32,     // which character of the line, counted from 1
}
```

What's wrong with YAML text, and on which line and column. It implements `Error`: its
`message()` is `reason`, then ` at line `, the line, `, column ` and the column.

## Notes

### Scalars

A plain scalar (one without quotes) is read by YAML 1.2's core schema:

| Written | `Json` |
| --- | --- |
| `null`, `Null`, `NULL`, `~`, nothing | `Json::Null` |
| `true`, `True`, `TRUE`, `false`, `False`, `FALSE` | `Json::Bool` |
| `42`, `-17`, `0o14`, `0xC` | `Json::Number` |
| `1.5`, `6.02e+23`, `.inf`, `-.inf`, `.nan` | `Json::Number` |
| anything else | `Json::String` |

- **YAML 1.1's other words are strings.** `yes`, `no`, `on` and `off` aren't booleans, so
  `country: NO` is `"NO"`. `010` isn't octal and `1:30` isn't a number, so both stay strings
  as written.
- **Dates and times are strings**, as written.
- **Integers** must fit in a `Json::Number` exactly, up to 2<sup>53</sup> - 1 either side
  of 0. A bigger one is an error, rather than read as a number close to it.
- A quoted scalar is always a string.

Block scalars keep (`|`) or fold (`>`) their line breaks. `-` after the indicator drops the
line breaks at the end, `+` keeps them all, and a digit says how far the content is
indented.

### Tags

YAML's own tags say what a node is: `!!str`, `!!int`, `!!float`, `!!bool`, `!!null`,
`!!map` and `!!seq`, and `!` for a string. A scalar that isn't what its tag says is an
error (`!!int 1.5`). Other tags (`!Ref`, `!!binary`) are errors, as the `Json` can't say
what they mean.

### Keys

- Keys are strings: a scalar key is its text, so `1: one` has the key `"1"`.
- A key given twice in a mapping is an error.
- A merge key, `<<: *base` or `<<: [*a, *b]`, adds the keys of those mappings the mapping
  doesn't have itself, where the `<<` is. Of several, the first one's win.

## See also

- [`json`](../json/) for `Json` and `Type::from_json`.
- [`toml`](../toml/) for TOML.
- [`file`](../file/) for reading and writing files.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/data-formats.md).
