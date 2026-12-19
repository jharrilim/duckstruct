---
title: json
description: Parsing JSON text into Json values or your own types, reading their parts, and writing them back.
---

```duckstruct nocheck
use json::{ parse, stringify, pretty, encode, to_json, Json, Field, JsonError, Access }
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

## Reading into your own types

Every struct and enum can be read from JSON as it's declared. `Type::decode(text)`
parses the text and reads it as a `Type`, and `Type::from_json(value)` reads a `Json`
you already have. Each gives a `Result<Type, JsonError>`. They need no `use`, and they
bring in the `json` module themselves:

```duckstruct
struct Point { x: number, y: number }
enum Color { Red, Green, Custom { hex: string } }
struct Shape { name: string, points: [Point], color: Color, note: Option<string> }

let text = "{ \"name\": \"tri\", \"points\": [{ \"x\": 1, \"y\": 2 }], \"color\": \"Red\" }"
match Shape::decode(text) {
  Result::Ok { value } => print(value.name + " at " + value.points[0].x),   // tri at 1
  Result::Err { error } => print(error.message()),
}
match Point::decode("{ \"x\": 1, \"y\": \"2\" }") {
  Result::Ok { value } => print(value.x),
  Result::Err { error } => print(error.message()),   // expected a number at y
}
```

Each type reads as:

| Type | From |
|---|---|
| `number`, `string`, `boolean` | That kind of value |
| `Json` | Any value, kept as it is |
| `Option<T>` | `null`, or a missing field, as `Option::None`; else a `T` |
| `[T]` | An array of `T`s |
| `Map<string, T>` | An object with any keys, each with a `T`. A repeated key has its last value |
| `Set<T>` | An array of `T`s. A repeated element is in the set once |
| A struct, or `{ x: T, ... }` | An object with those fields; any others are ignored |
| An enum | An object whose `"type"` names the variant, with its fields: `{ "type": "Custom", "hex": "#f00" }`. A variant without fields can also be just its name, `"Red"` |
| `A \| B` | The first of them the value is |

A field of any other type (a function, a trait, a struct with type parameters, a map whose
keys aren't strings) can't be read, which is an error where `decode` or `from_json` is written.

When the value doesn't fit, `error.message()` says what was expected and where:
`expected a number at points[2].x`, or `missing field \`name\``. A `JsonError` from
reading a value has its place in `path` (`points[2].x`, or `""` for the value itself)
and an `at` of -1; one from parsing has the character in `at`, and an empty `path`.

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

## Writing your own types

`Type::encode(value)` writes a struct or enum as compact JSON text, and
`Type::to_json(value)` gives it as a `Json`, to write with `pretty` or put in another
value. Neither can fail. Each value is written the way `decode` reads it, so what's
written reads back as the same value:

```duckstruct
use json::{ pretty }

struct Point { x: number, y: number }
enum Color { Red, Green }
enum Mark { Pin { at: Point }, Line { points: [Point] } }
struct Map { name: string, color: Color, marks: [Mark], note: Option<string> }

let map = Map {
  name: "home",
  color: Color::Green,
  marks: [Mark::Pin { at: Point { x: 1, y: 2 } }],
  note: Option::None,
}
print(Map::encode(map))
// {"name":"home","color":"Green","marks":[{"type":"Pin","at":{"x":1,"y":2}}],"note":null}
print(pretty(Point::to_json(Point { x: 1, y: 2 })))
// {
//   "x": 1,
//   "y": 2
// }
```

- A struct's fields are written in the order it declares them.
- `Option::None` is written as `null`.
- A `Map<string, T>` is an object, with its keys in the order they were added.
- A [`Set<T>`](../sets/) is an array of its elements, in the order they were added.
- A variant of an enum is an object with its name in `"type"`, then its fields. An enum
  whose variants all have no fields, like `Color`, is written as just their names.
- A value of a union is written as the member it is. So a type whose union has two array
  types, or an object type, can't be written: the value doesn't say which it is. That's
  an error where `encode` or `to_json` is written, as is a function or trait field.

## Writing any value

`encode(value)` writes any value as JSON text, and `to_json(value)` gives it as a `Json`:
a plain object, an array, a number, or a struct or enum without naming its type. They
write a struct or enum just as `Type::encode` does, so the text is the same.

```duckstruct
use json::{ encode, to_json, pretty }

struct Point { x: number, y: number }

print(encode({ port: 5020, host: "0.0.0.0", tags: ["web"] }))
// {"host":"0.0.0.0","port":5020,"tags":["web"]}
print(encode([Point { x: 1, y: 2 }]))   // [{"x":1,"y":2}]
print(encode(["a": 1, "b": 2]))         // {"a":1,"b":2}
print(pretty(to_json({ ok: true })))
// {
//   "ok": true
// }
```

- A plain object's fields are written in the order of their names, as `print` writes them.
- A `Json` is written as the JSON it holds.
- A number that isn't finite (`nan`, the infinities) is written as `null`, as
  JavaScript's `JSON.stringify` writes it.
- A function, a task, bytes, a trait's value, or a map whose keys aren't strings,
  anywhere in the value, is a compile error at the call, saying where it is
  (`this has bytes at [].data`). Bytes have no JSON of their own: write them as
  [`base64`](../base64/) or `to_hex()`.
