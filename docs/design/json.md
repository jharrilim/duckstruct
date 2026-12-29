# Reading JSON into a program's own types, and writing them

## Goal

`json::parse` gives a `Json` value, and the `Access` methods read it a piece at a time.
Turning it into a struct took a `match` per field. Instead, every struct and enum can be
read as it's declared:

```duckstruct nocheck
struct Shape { name: string, points: [Point], color: Option<Color> }

let shape = Shape::decode(text)?          // from text
let point = Point::from_json(value)?      // from a `Json`
```

## Decisions

1. **An associated function on the type, not a type argument.** Calls take no type
   arguments, and `decode<Shape>(text)` would clash with `<` as a comparison. A type
   taken from an annotation (`let s: Shape = decode(text)?`) works only where an
   annotation names it, and the checker doesn't send types downward. `Shape::decode` is
   already a path, like `Option::None`.
2. **Decoders are Duckstruct, written while linking** (`crates/hir/src/decode.rs`). A
   path `T::decode` or `T::from_json` for a struct or enum `T` gets a function written
   from `T`'s declaration, and one for each type its fields reach. The source names
   types by placeholders (`__ds_jt0`), and is lowered and renamed as the `json`
   module's code, with the placeholders renamed to the types they stand for, wherever
   those are defined. Both backends compile them as they would any code: nothing in
   either is particular to decoding. A recursive type (`Tree`) is a recursive function.
3. **Each decoder goes after the `json` module and the types it reads**, ahead of
   the program's statements that call it, as a top-level call can only reach what's
   defined before it. Linking now lowers every module and the program before adding
   their statements, so the decoders can be placed among them. Each has a place of its
   own (`places` in `crates/hir/src/link.rs`): after the types it names, and after those
   the decoders it calls name. **Fixed after:** they all went after the last type any of
   them read, so a type couldn't be decoded or encoded until every other one that was had
   been declared. `sqlite`'s `from_row` is placed the same way.
4. **Using `decode` brings in `json`**, without a `use` (`collect_use_deps`), as the
   decoders use `parse`, `Json` and `JsonError`.
5. **What each type reads from**: `number`, `string`, `boolean` from that kind of value;
   `Json` from any; `Option<T>` from `null` or a missing field as `None`; `[T]` from an
   array; `Map<string, T>` from an object with any keys; a struct or an object type from an
   object, ignoring other keys; a union from
   the first member that fits.
   An integer type takes a whole number that fits it, and `i64` and `u64` only one between
   -2^53 and 2^53: a `Json`'s numbers are `f64`s, so from there on the number may not be the
   one in the text. An error is better than another record's ID, and TOML and YAML say the
   same. Reading them exactly needs `Json` to hold integers, which programs that match on it
   would see.
6. **Enums are tagged inside the object**: `{ "type": "Circle", "r": 1 }`, and a variant
   without fields may be just its name, `"Red"`. That's how hand-written JSON and
   TypeScript usually write them, rather than `{ "Circle": { "r": 1 } }`. Fields without
   names go in `"value"` (see [tuple-structs.md](tuple-structs.md)).
7. **Errors say where**: `JsonError` has a `path` (`points[2].x`), and `at` is -1 for an
   error in reading a value rather than parsing text. `message()` gives
   `expected a number at points[2].x`. One error type means `?` passes on either.
8. **A type JSON can't give is an error where `decode` is written** (a function, a
   trait, a struct with type parameters, anywhere among the fields), naming the field:
   `` `Shape` can't be read from JSON: field `draw` of `Shape` is a function``. Linking
   reports it, and marks the call so the checker doesn't report it again.

## Writing

`Shape::encode(shape)` gives JSON text and `Shape::to_json(shape)` a `Json`, written by
the same generator from the same declarations, so each type is written as it's read:
fields in declared order, `None` as `null`, enum variants tagged with `"type"`. They
can't fail, so give no `Result`.

Each has functions of its own (`Makes`, in `decode.rs`): `encode` writes the text straight
from the value rather than by way of a `Json`, which would round an `i64` or a `u64` with more
digits than an `f64` holds.

- **An enum of names alone is written as strings** (`"Red"`): reading takes either, and
  that's how such an enum is usually written. Once any variant has fields, every variant
  is an object, so a reader can always look at `"type"`.
- **A union is written as the member the value is**, found with a `match` on its type.
  An array type matches any array and an object type no value, so a union with two
  array types, or with an object type, can't be written (it can still be read: the first
  member that fits is taken).
- **An associated function, not `json::encode(value)`**: linking writes the encoders, and
  only knows a type where the program names it. A generic `encode` would need the
  checker to choose the encoder by the argument's type. **Since:** `json::encode(value)` and
  `json::to_json(value)` write any value, for logging's fields ([logging.md](logging.md)).
  They aren't written while linking: each backend writes JSON from the value's type, as it
  writes `print`'s text (`__json_text`: `json` in `values.js`, `mir/lower/json.rs` on LLVM),
  so a plain object's type needn't be named. They follow the rules here, and give the same
  text as `T::encode`, which stays: it's what `T::decode` reads back, and it reports a type
  it can't write where it's named.

## Not yet

- Generic structs (`Pair<A, B>::decode` has no way to name the arguments).
- Renaming a field to a key (`"first_name"`): there's no syntax for attributes.
