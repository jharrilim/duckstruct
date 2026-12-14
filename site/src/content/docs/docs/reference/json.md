---
title: json
description: Parsing JSON text into Json values, reading their parts, and writing them back.
---

```duckstruct nocheck
use json::{ parse, stringify, pretty, Json, Field, JsonError, Access }
```

`json` is a builtin module: `use json::...` means this one, not a `json.ds` of your own.

## Values

A JSON value is a `Json`, an enum with a variant for each kind of value:

```duckstruct nocheck
enum Json {
  Null,
  Bool { value: boolean },
  Number { value: number },
  String { value: string },
  Array { items: [Json] },
  Object { fields: [Field] },
}
struct Field { key: string, value: Json }
```

An object keeps its fields in the order the text gives them, and keeps a key the text
repeats.

## Parsing

`parse(text)` gives a `Result<Json, JsonError>`: the value the text holds, or what's
wrong with it. A `JsonError` implements `Error`, so `error.message()` says what went
wrong and at which character, counted from 0:

```duckstruct
use json::{ parse, stringify }

match parse("{\"name\": \"duck\", \"legs\": 2}") {
  Result::Ok { value } => print(stringify(value)),   // {"name":"duck","legs":2}
  Result::Err { error } => print(error.message()),
}
match parse("[1, 2,]") {
  Result::Ok { value } => print(stringify(value)),
  Result::Err { error } => print(error.message()),   // expected a value, found `]` at character 6
}
```

The text must be exactly one value, as [RFC 8259](https://www.rfc-editor.org/rfc/rfc8259)
writes it, with whitespace around it allowed. That rules out what JavaScript's own
`JSON.parse` also rejects (trailing commas, single quotes, comments, numbers like `01`
or `1.`), and one thing it allows: a `\u` escape of half a surrogate pair with no other
half, which is no character, so no string can hold it everywhere.

An object keeps its fields in the order the text gives them, a key that comes twice
included (`get` finds the last).

Compiled to JavaScript, `parse` calls the engine's own `JSON.parse`, which is far
faster, and turns what it gives into `Json` values. Where `JSON.parse` would read the
text differently (text that isn't JSON, a repeated key, a key that's a whole number,
which it moves first, or a lone half of a surrogate pair), `parse` reads it itself, so
it gives the same values and errors on every backend.

## Reading values

Importing the `Access` trait gives `Json` values these methods. Each gives
`Option::None` when the value isn't of the kind it reads:

| Method | Gives |
|---|---|
| `v.get(key)` | An object's field named `key` (the last, if the key is repeated) |
| `v.at(index)` | An array's item at `index` |
| `v.as_number()`, `v.as_string()`, `v.as_bool()` | A number's, string's or boolean's value |
| `v.as_array()` | An array's items, a `[Json]` |
| `v.as_object()` | An object's fields, a `[Field]` |
| `v.is_null()` | Whether `v` is `null` (a `boolean`, not an `Option`) |

```duckstruct
use json::{ parse, Json, Access }

f name_of(text: string): string = match parse(text) {
  Result::Ok { value } => match value.get("name") {
    Option::Some { value } => match value.as_string() {
      Option::Some { value } => value,
      Option::None => "a name that isn't a string",
    },
    Option::None => "no name",
  },
  Result::Err { error } => error.message(),
}
print(name_of("{\"name\": \"duck\"}"))   // duck
print(name_of("{\"name\": 7}"))          // a name that isn't a string
```

A `match` on the value itself reads any kind:

```duckstruct
use json::{ parse, Json }

f describe(v: Json): string = match v {
  Json::Null => "nothing",
  Json::Bool { value } => if value { "yes" } else { "no" },
  Json::Number { value } => "the number ${value}",
  Json::String { value } => "the text " + value,
  Json::Array { items } => "${items.length()} items",
  Json::Object { fields } => "${fields.length()} fields",
}
match parse("[1, 2, 3]") {
  Result::Ok { value } => print(describe(value)),   // 3 items
  Result::Err { error } => print(error.message()),
}
```

## Writing

`stringify(value)` writes a value as compact JSON text, and `pretty(value)` with each
item and field on a line of its own, indented by two spaces:

```duckstruct
use json::{ stringify, pretty, Json, Field }

let point = Json::Object { fields: [
  Field { key: "x", value: Json::Number { value: 1.5 } },
  Field { key: "tags", value: Json::Array { items: [Json::String { value: "a\tb" }] } },
] }
print(stringify(point))   // {"x":1.5,"tags":["a\tb"]}
print(pretty(point))
// {
//   "x": 1.5,
//   "tags": [
//     "a\tb"
//   ]
// }
```

Numbers are written as `print` writes them. A number that isn't finite (`nan`, or an
infinity) has no JSON form, so it's written as `null`, as JavaScript's `JSON.stringify`
does. In strings, `"`, `\` and the control characters are escaped.
