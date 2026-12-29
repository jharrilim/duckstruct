---
title: json
description: Parsing JSON text into Json values or your own types, reading their parts, and writing them back.
tableOfContents:
  maxHeadingLevel: 4
---

Parsing JSON text into [`Json`](#json) values or your own types, reading their parts, and
writing them back as text.

```duckstruct nocheck
use json::{ parse, stringify, pretty, encode, to_json, Json, Field, JsonError, Access }
```

**Backends:** both. `json` is a builtin module: `use json::...` means this one, not a
`json.ds` of your own. Every struct and enum also has [`decode`](#typedecode),
[`from_json`](#typefrom_json), [`encode`](#typeencode) and [`to_json`](#typeto_json), which
need no `use`.

```duckstruct
use json::{ parse, stringify, Access }

struct Duck { name: string, legs: number }

match parse("{\"name\": \"duck\", \"legs\": 2}") {
  Result::Ok { value } => {
    print(stringify(value))   // {"name":"duck","legs":2}
    print(value.get("legs"))  // Option::Some { value: Json::Number { value: 2 } }
  },
  Result::Err { error } => print(error.message()),
}
match Duck::decode("{\"name\": \"Daisy\", \"legs\": 2}") {
  Result::Ok { value } => print(value.name),   // Daisy
  Result::Err { error } => print(error.message()),
}
print(Duck::encode(Duck { name: "Donald", legs: 2 }))   // {"name":"Donald","legs":2}
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`encode`](#encode) | Writes any value as JSON text. |
| [`parse`](#parse) | Reads the value JSON text holds. |
| [`pretty`](#pretty) | Writes a `Json` as JSON text, with each item and field on a line of its own. |
| [`stringify`](#stringify) | Writes a `Json` as compact JSON text. |
| [`to_json`](#to_json) | Returns any value as a `Json`, as `encode` writes it. |

### Functions on your own types

| Name | Description |
| --- | --- |
| [`Type::decode`](#typedecode) | Parses JSON text and reads it as a `Type`. |
| [`Type::encode`](#typeencode) | Writes a struct or enum as compact JSON text. |
| [`Type::from_json`](#typefrom_json) | Reads a `Json` you already have as a `Type`. |
| [`Type::to_json`](#typeto_json) | Returns a struct or enum as a `Json`. |

### Types

| Name | Description |
| --- | --- |
| [`Access`](#access) | The trait that gives `Json` values their methods for reading their parts. |
| [`Field`](#field) | An object's key and its value. |
| [`Json`](#json) | A JSON value, with a variant for each kind of value. |
| [`JsonError`](#jsonerror) | What's wrong with JSON text, or with a value read into a type, and where. |

## Functions

### `encode`

```duckstruct nocheck
f encode(value): string
```

Writes any value as JSON text: a plain object, an array, a number, or a struct or enum without
naming its type. It writes a struct or enum just as [`Type::encode`](#typeencode) does, so the
text is the same. How each value is written is in [Writing any value](#writing-any-value).

A value JSON can't hold (a function, a task, bytes, a trait's value, or a map whose keys
aren't strings), anywhere in `value`, is a compile error at the call.

```duckstruct
use json::{ encode }

struct Point { x: number, y: number }

print(encode({ port: 5020, host: "0.0.0.0", tags: ["web"] }))
// {"host":"0.0.0.0","port":5020,"tags":["web"]}
print(encode([Point { x: 1, y: 2 }]))   // [{"x":1,"y":2}]
print(encode(["a": 1, "b": 2]))         // {"a":1,"b":2}
```

### `parse`

```duckstruct nocheck
f parse(text: string): Result<Json, JsonError>
```

Reads the value JSON text holds.

The text must be exactly one value, as [RFC 8259](https://www.rfc-editor.org/rfc/rfc8259)
writes it, with whitespace around it allowed. That rules out what JavaScript's own
`JSON.parse` also rejects (trailing commas, single quotes, comments, numbers like `01`
or `1.`), and one thing it allows: a `\u` escape of half a surrogate pair with no other
half, which is no character, so no string can hold it everywhere.

An object keeps its fields in the order the text gives them, a key that comes twice
included ([`get`](#jsonget) finds the last).

Compiled to JavaScript, `parse` calls the engine's own `JSON.parse`, which is far
faster, and turns what it returns into `Json` values. Where `JSON.parse` would read the
text differently (text that isn't JSON, a repeated key, a key that's a whole number,
which it moves first, or a lone half of a surrogate pair), `parse` reads it itself, so
it returns the same values and errors on every backend.

**Errors:** a [`JsonError`](#jsonerror) when the text isn't one JSON value. Its `message()`
says what went wrong and at which character, counted from 0.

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

### `pretty`

```duckstruct nocheck
f pretty(value: Json): string
```

Writes a `Json` as JSON text, with each item and field on a line of its own, indented by two
spaces. Values are written as [`stringify`](#stringify) writes them (see
[Writing](#writing)).

```duckstruct
use json::{ pretty, Json, Field }

let point = Json::Object { fields: [
  Field { key: "x", value: Json::Number { value: 1.5 } },
  Field { key: "tags", value: Json::Array { items: [Json::String { value: "a\tb" }] } },
] }
print(pretty(point))
// {
//   "x": 1.5,
//   "tags": [
//     "a\tb"
//   ]
// }
```

### `stringify`

```duckstruct nocheck
f stringify(value: Json): string
```

Writes a `Json` as compact JSON text. How numbers and strings are written is in
[Writing](#writing).

```duckstruct
use json::{ stringify, Json, Field }

let point = Json::Object { fields: [
  Field { key: "x", value: Json::Number { value: 1.5 } },
  Field { key: "tags", value: Json::Array { items: [Json::String { value: "a\tb" }] } },
] }
print(stringify(point))   // {"x":1.5,"tags":["a\tb"]}
```

### `to_json`

```duckstruct nocheck
f to_json(value): Json
```

Returns any value as a `Json`, as [`encode`](#encode) writes it: to write with
[`pretty`](#pretty), or put in another value.

```duckstruct
use json::{ to_json, pretty }

print(pretty(to_json({ ok: true })))
// {
//   "ok": true
// }
```

## Functions on your own types

Every struct and enum has these, written from its declaration. They need no `use`, and they
bring in the `json` module themselves. `Type` stands for the struct or enum's name.

### `Type::decode`

```duckstruct nocheck
f decode(text: string): Result<Type, JsonError>
```

Parses JSON text and reads it as a `Type`: [`parse`](#parse), then
[`Type::from_json`](#typefrom_json). How each type is read is in
[Reading into your own types](#reading-into-your-own-types).

**Errors:** a [`JsonError`](#jsonerror) when the text isn't JSON, with the character in `at`,
or when the value doesn't fit the type, with where in the value in `path`.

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

### `Type::encode`

```duckstruct nocheck
f encode(value: Type): string
```

Writes a struct or enum as compact JSON text. It can't fail. Each value is written the way
[`Type::decode`](#typedecode) reads it, so what's written reads back as the same value (but for
whole numbers [too large to read](#large-whole-numbers)); the rules are in
[Writing your own types](#writing-your-own-types).

```duckstruct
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
```

### `Type::from_json`

```duckstruct nocheck
f from_json(value: Json): Result<Type, JsonError>
```

Reads a `Json` you already have as a `Type`, as [`Type::decode`](#typedecode) does.

**Errors:** a [`JsonError`](#jsonerror) when the value doesn't fit the type, with where in
the value in `path`.

```duckstruct
use json::{ parse, Access }

struct Point { x: number, y: number }

match parse("{ \"at\": { \"x\": 3, \"y\": 4 } }") {
  Result::Ok { value } => match value.get("at") {
    Option::Some { value } => match Point::from_json(value) {
      Result::Ok { value } => print(value.x + value.y),   // 7
      Result::Err { error } => print(error.message()),
    },
    Option::None => print("no point"),
  },
  Result::Err { error } => print(error.message()),
}
```

### `Type::to_json`

```duckstruct nocheck
f to_json(value: Type): Json
```

Returns a struct or enum as a `Json`, to write with [`pretty`](#pretty) or put in another
value. It can't fail, and writes the value as [`Type::encode`](#typeencode) does, except that a
[large whole number](#large-whole-numbers) is rounded.

```duckstruct
use json::{ pretty }

struct Point { x: number, y: number }

print(pretty(Point::to_json(Point { x: 1, y: 2 })))
// {
//   "x": 1,
//   "y": 2
// }
```

## Types

### `Access`

```duckstruct nocheck
pub trait Access {
  f get(self, key: string): Option<Json>;
  f at(self, index: number): Option<Json>;
  f as_number(self): Option<number>;
  f as_string(self): Option<string>;
  f as_bool(self): Option<boolean>;
  f as_array(self): Option<[Json]>;
  f as_object(self): Option<[Field]>;
  f is_null(self): boolean;
}
```

The trait that gives `Json` values their methods for reading their parts. Each is described
under [`Json`](#json).

### `Field`

```duckstruct nocheck
pub struct Field { key: string, value: Json }
```

An object's key and its value, one of a [`Json::Object`](#json)'s `fields`.

### `Json`

```duckstruct nocheck
pub enum Json {
  Null,
  Bool { value: boolean },
  Number { value: f64 },
  String { value: string },
  Array { items: [Json] },
  Object { fields: [Field] },
}
```

A JSON value, with a variant for each kind of value. An object keeps its fields in the order
the text gives them, and keeps a key the text repeats.

Its methods, from [`Access`](#access), each return `Option::None` when the value isn't of the
kind it reads. A `match` on the value itself reads any kind:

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

#### `Json.as_array`

```duckstruct nocheck
f as_array(self): Option<[Json]>
```

Returns an array's items.

#### `Json.as_bool`

```duckstruct nocheck
f as_bool(self): Option<boolean>
```

Returns a boolean's value.

#### `Json.as_number`

```duckstruct nocheck
f as_number(self): Option<number>
```

Returns a number's value.

#### `Json.as_object`

```duckstruct nocheck
f as_object(self): Option<[Field]>
```

Returns an object's fields.

#### `Json.as_string`

```duckstruct nocheck
f as_string(self): Option<string>
```

Returns a string's value.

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

#### `Json.at`

```duckstruct nocheck
f at(self, index: number): Option<Json>
```

Returns an array's item at `index`.

#### `Json.get`

```duckstruct nocheck
f get(self, key: string): Option<Json>
```

Returns an object's field named `key`: the last, if the key is repeated, as JavaScript's
`JSON.parse` keeps.

#### `Json.is_null`

```duckstruct nocheck
f is_null(self): boolean
```

Returns whether the value is `null`. It's a `boolean`, not an `Option`.

### `JsonError`

```duckstruct nocheck
pub struct JsonError {
  reason: string,
  at: number,       // the character of the text, counted from 0; -1 when reading a value
  path: string,     // where in the value: points[2].x, or "" for the value itself
}
```

What's wrong with JSON text, or with a value read into a type, and where. It implements
`Error`, and its `message()` says what went wrong and where.

An error from [`parse`](#parse) has the character in `at`, and an empty `path`:
`expected a value, found \`]\` at character 6`. One from reading a value into a type has its
place in `path` and an `at` of -1: `expected a number at points[2].x`, or
``missing field `name` ``.

## Notes

### Reading into your own types

[`Type::decode`](#typedecode) and [`Type::from_json`](#typefrom_json) read each type as:

| Type | From |
|---|---|
| `number`, `string`, `boolean` | That kind of value |
| `i32`, `u8` and the other integer types | A whole number that fits. For an `i64` or a `u64`, one [below 2<sup>53</sup>](#large-whole-numbers) |
| `Json` | Any value, kept as it is |
| `Option<T>` | `null`, or a missing field, as `Option::None`; else a `T` |
| `[T]` | An array of `T`s |
| `Map<string, T>` | An object with any keys, each with a `T`. A repeated key has its last value |
| `Set<T>` | An array of `T`s. A repeated element is in the set once |
| A struct, or `{ x: T, ... }` | An object with those fields; any others are ignored |
| A [tuple struct](../../core-types/#fields-without-names) | Its value, if it has one, or an array of exactly as many: `Meters(2.5)` from `2.5`, `Pair("a", 1)` from `["a", 1]` |
| An enum | An object whose `"type"` names the variant, with its fields: `{ "type": "Custom", "hex": "#f00" }`. Fields without names are in `"value"`, as a tuple struct's are: `{ "type": "Celsius", "value": 20 }`. A variant without fields can also be just its name, `"Red"` |
| `A \| B` | The first of them the value is |

A field of any other type (a function, a trait, a struct with type parameters, a map whose
keys aren't strings) can't be read, which is an error where `decode` or `from_json` is written.

When the value doesn't fit, `error.message()` says what was expected and where:
`expected a number at points[2].x`, or ``missing field `name` ``.

### Large whole numbers

A `Json::Number` is an `f64`, which holds every whole number only up to 2<sup>53</sup>
(9007199254740992). From there on, [`parse`](#parse) gives the nearest number an `f64` can hold,
as JavaScript's `JSON.parse` does. So an `i64` or a `u64` can be read only from a number below
2<sup>53</sup> (and above -2<sup>53</sup>): anything else is an error, not a number close to the
one in the text. To read larger ones, such as 64-bit IDs, have them sent as strings.

```duckstruct
struct User { id: i64 }

match User::decode("{ \"id\": 9007199254740993 }") {
  Result::Ok { value } => print(value.id),
  Result::Err { error } => print(error.message()),
}
// expected a whole number between -2^53 and 2^53 (a larger one may not be exact) at id
```

[`encode`](#encode) and [`Type::encode`](#typeencode) write every digit of an `i64` or a `u64`,
however large. [`to_json`](#to_json) and [`Type::to_json`](#typeto_json) give a `Json`, so they
round it.

### Writing

[`stringify`](#stringify) and [`pretty`](#pretty) write numbers as `print` writes them. A
number that isn't finite (`nan`, or an infinity) has no JSON form, so it's written as `null`,
as JavaScript's `JSON.stringify` does. In strings, `"`, `\` and the control characters are
escaped.

### Writing your own types

[`Type::encode`](#typeencode) and [`Type::to_json`](#typeto_json) write each value the way
[`Type::decode`](#typedecode) reads it:

- A struct's fields are written in the order it declares them.
- A [tuple struct](../../core-types/#fields-without-names) is its value, or an array of its values if it has several.
- `Option::None` is written as `null`.
- A `Map<string, T>` is an object, with its keys in the order they were added.
- A [`Set<T>`](../sets/) is an array of its elements, in the order they were added.
- A variant of an enum is an object with its name in `"type"`, then its fields, or `"value"` when they have no names. An enum
  whose variants all have no fields, like `Color`, is written as just their names.
- A value of a union is written as the member it is. So a type whose union has two array
  types, or an object type, can't be written: the value doesn't say which it is. That's
  an error where `encode` or `to_json` is written, as is a function or trait field.

### Writing any value

[`encode`](#encode) and [`to_json`](#to_json) write a struct or enum as
[`Type::encode`](#typeencode) does, and:

- A plain object's fields are written in the order of their names, as `print` writes them.
- A `Json` is written as the JSON it holds.
- A number that isn't finite (`nan`, the infinities) is written as `null`, as
  JavaScript's `JSON.stringify` writes it.
- A function, a task, bytes, a trait's value, or a map whose keys aren't strings,
  anywhere in the value, is a compile error at the call, saying where it is
  (`this has bytes at [].data`). Bytes have no JSON of their own: write them as
  [`base64`](../base64/) or `to_hex()`.

## See also

- [Building a JSON API](../../../guide/json-api/): a small HTTP service that reads and writes
  JSON bodies.
- [`http`](../http/): requests and responses, with JSON bodies.
- [`base64`](../base64/): writing bytes as text.
