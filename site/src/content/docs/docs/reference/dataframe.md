---
title: dataframe
description: Tables whose columns are known by name as a program runs, and ways between them and arrays of your own structs.
tableOfContents:
  maxHeadingLevel: 4
---

Tables of rows and named columns, where which columns there are is only known as the program runs: a file someone
picked, or a summary with a column for each thing asked for.

```duckstruct nocheck
use dataframe::{ DataFrame, DataFrameError, Column, Join, Kind }
use dataframe::{ count, distinct_count, first, last, max, mean, median, min, rows, stddev, sum }
```

**Backends:** both, but for [`DataFrame::from_rows`](#dataframefrom_rows), which is native only as `sqlite` is. `dataframe` is a builtin module: `use dataframe::...` means this one, not a `dataframe.ds`
of your own.

A program that knows its columns when it's written needs no `DataFrame`. An array of a struct is a table too, whose fields are
checked before it runs, with [`sort_by`](../arrays/#sort_by), [`group_by`](../arrays/#group_by) and
[`join_by`](../arrays/#join_by). [`Type::to_table`](#typeto_table) and [`Type::from_table`](#typefrom_table) go
between the two.

```duckstruct
use dataframe::{ DataFrame }

struct Duck { name: string, age: i32, weight: Option<f64> }

let table = Duck::to_table([
  Duck { name: "Daisy", age: 3, weight: Option::Some { value: 1.5 } },
  Duck { name: "Donald", age: 12, weight: Option::None },
])
print(table)
// name    age  weight
// Daisy     3     1.5
// Donald   12       -
// 2 rows

let age = table.i64s("age")?            // an [i64]
print(age[0] + age[1])                  // 15
print(table.select(["age"])?.names())   // ["age"]
print(Duck::from_table(table)?[1].name) // Donald
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`count`](#count) | Counts the rows that aren't missing `column`. |
| [`distinct_count`](#distinct_count) | Counts how many different values `column` has, what's missing not being one. |
| [`first`](#first) | Takes the first value of `column` that isn't missing. |
| [`last`](#last) | Takes the last value of `column` that isn't missing. |
| [`max`](#max) | Takes the greatest of `column`, which holds numbers, strings or times. |
| [`mean`](#mean) | Works out the mean of `column`, as `stats::mean` does. |
| [`median`](#median) | Works out the median of `column`, as `stats::median` does. |
| [`min`](#min) | Takes the least of `column`, which holds numbers, strings or times. |
| [`rows`](#rows) | Counts the rows, with what's missing or not. |
| [`stddev`](#stddev) | Works out the standard deviation of `column` as a sample's, as `stats::sample_stddev` does. |
| [`sum`](#sum) | Adds up `column`: whole numbers to a whole number, and others as `stats::sum` does. |

### Functions on your own types

| Name | Description |
| --- | --- |
| [`Type::from_table`](#typefrom_table) | Reads a table into an array of a struct, each field from the column of its name. |
| [`Type::to_table`](#typeto_table) | Returns a table of an array of a struct, with a column for each field. |

### Types

| Name | Description |
| --- | --- |
| [`Aggregate`](#aggregate) | What's worked out of each group's rows. |
| [`Column`](#column) | What one column of a table holds, a value for each row or nothing. |
| [`DataFrame`](#dataframe) | A table: columns of one length, each with a name of its own. |
| [`DataFrameError`](#dataframeerror) | What's wrong with what was asked of a table. |
| [`Join`](#join) | Which rows a join keeps. |
| [`Kind`](#kind) | What a column holds. |

## Functions

Each says what [`DataFrame.group_by`](#dataframegroup_by) works out of a group's rows. The new column is called as the one it's of, or `called`
if that's given. What's missing is left out: see [Groups](#groups).

### `count`

```duckstruct nocheck
f count(column: string, called: string = ""): Aggregate
```

Counts the rows that aren't missing `column`.

### `distinct_count`

```duckstruct nocheck
f distinct_count(column: string, called: string = ""): Aggregate
```

Counts how many different values `column` has, what's missing not being one.

### `first`

```duckstruct nocheck
f first(column: string, called: string = ""): Aggregate
```

Takes the first value of `column` that isn't missing.

### `last`

```duckstruct nocheck
f last(column: string, called: string = ""): Aggregate
```

Takes the last value of `column` that isn't missing.

### `max`

```duckstruct nocheck
f max(column: string, called: string = ""): Aggregate
```

Takes the greatest of `column`, which holds numbers, strings or times.

### `mean`

```duckstruct nocheck
f mean(column: string, called: string = ""): Aggregate
```

Works out the mean of `column`, as [`stats::mean`](../stats/#mean) does. With no value it's missing.

### `median`

```duckstruct nocheck
f median(column: string, called: string = ""): Aggregate
```

Works out the median of `column`, as [`stats::median`](../stats/#median) does. With no value it's missing.

### `min`

```duckstruct nocheck
f min(column: string, called: string = ""): Aggregate
```

Takes the least of `column`, which holds numbers, strings or times.

### `rows`

```duckstruct nocheck
f rows(called: string = "rows"): Aggregate
```

Counts the rows, with what's missing or not.

### `stddev`

```duckstruct nocheck
f stddev(column: string, called: string = ""): Aggregate
```

Works out the standard deviation of `column` as a sample's, as [`stats::sample_stddev`](../stats/#sample_stddev) does. With fewer than two
values it's missing.

### `sum`

```duckstruct nocheck
f sum(column: string, called: string = ""): Aggregate
```

Adds up `column`: whole numbers to a whole number, and others as [`stats::sum`](../stats/#sum) does. With nothing to add it's 0.

**Stops the program** when whole numbers add up to more than an `i64` holds.

## Functions on your own types

### `Type::from_table`

```duckstruct nocheck
f from_table(table: DataFrame): Result<[Type], DataFrameError>
```

Reads a table into an array of a struct, each field from the column of its name. Columns that aren't fields are
ignored.

| Field's type | The column holds |
|---|---|
| `f64`, `number`, `f32`, `f16`, `bf16` | numbers, or whole numbers. A smaller type takes the nearest it has. |
| `i64`, `i32`, `i16`, `i8`, `u32`, `u16`, `u8` | whole numbers, each of which the type has |
| `string` | strings |
| `boolean` | booleans |
| `Option<T>`, of one of these | the same as for `T`, some of it missing |

A struct with a field of another type has neither `from_table` nor `to_table`, and nor does an enum. Writing one is an error when the
program is checked:

```duckstruct fails
struct Flock { name: string, ducks: [string] }

let read = Flock::from_table   // error: no column holds field `ducks` of `Flock`
```

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when a field has no column, except for an `Option` field, where it's
`Option::None` in every row: so check the spelling if one is always empty. `WrongKind` when a column holds something else,
`Missing` when a row has nothing for a field that isn't an `Option`, and `OutOfRange` when the field's type doesn't have a number.

```duckstruct
use dataframe::{ DataFrame, Column }

struct Duck { name: string, age: u8 }

let table = DataFrame::new([("name", Column::strings(["Daisy"])), ("age", Column::i64s([300]))])?
print(match Duck::from_table(table) {
  Result::Ok { value } => "read ${value.length()}",
  Result::Err { error } => error.message(),
})   // column `age` has 300, which doesn't fit u8
```

### `Type::to_table`

```duckstruct nocheck
f to_table(rows: [Type]): DataFrame
```

Returns a table of an array of a struct, with a column for each field, in the order they're declared.

The fields are of the types that [`from_table`](#typefrom_table) reads. Every type of whole number goes in a column of `i64`s, and
every other type of number in one of `f64`s, so none is changed. `u64` has numbers that neither holds.

## Types

### `Aggregate`

```duckstruct nocheck
pub opaque struct Aggregate
```

What's worked out of each group's rows. The [functions](#functions-1) make one, for [`DataFrame.group_by`](#dataframegroup_by).

### `Column`

```duckstruct nocheck
pub opaque struct Column
```

What one column of a table holds, a value for each row or nothing. It's made from an array, and all its values are of one [`Kind`](#kind).

Two are equal when they hold the same and the same is missing.

#### `Column::booleans`

```duckstruct nocheck
f booleans(values: [boolean]): Column
```

Returns a column of booleans, with none missing.

#### `Column::f64s`

```duckstruct nocheck
f f64s(values: [f64]): Column
```

Returns a column of numbers, with none missing.

#### `Column::i64s`

```duckstruct nocheck
f i64s(values: [i64]): Column
```

Returns a column of whole numbers, with none missing.

#### `Column.kind`

```duckstruct nocheck
f kind(self): Kind
```

Returns what it holds.

#### `Column.length`

```duckstruct nocheck
f length(self): i32
```

Returns how many rows it has, those with nothing in it too.

#### `Column.missing`

```duckstruct nocheck
f missing(self): i32
```

Returns how many of its rows have nothing in it.

#### `Column::optional_booleans`

```duckstruct nocheck
f optional_booleans(values: [Option<boolean>]): Column
```

Returns a column of booleans, missing where `values` has `Option::None`.

#### `Column::optional_f64s`

```duckstruct nocheck
f optional_f64s(values: [Option<f64>]): Column
```

Returns a column of numbers, missing where `values` has `Option::None`.

#### `Column::optional_i64s`

```duckstruct nocheck
f optional_i64s(values: [Option<i64>]): Column
```

Returns a column of whole numbers, missing where `values` has `Option::None`.

#### `Column::optional_strings`

```duckstruct nocheck
f optional_strings(values: [Option<string>]): Column
```

Returns a column of strings, missing where `values` has `Option::None`.

#### `Column::optional_times`

```duckstruct nocheck
f optional_times(values: [Option<f64>]): Column
```

Returns a column of times, missing where `values` has `Option::None`.

#### `Column.slice`

```duckstruct nocheck
f slice(self, start: i32, end: i32): Column
```

Returns its rows from `start` up to but not including `end`, as an array's
[`slice`](../arrays/#slice) does.

#### `Column::strings`

```duckstruct nocheck
f strings(values: [string]): Column
```

Returns a column of strings, with none missing.

#### `Column::times`

```duckstruct nocheck
f times(values: [f64]): Column
```

Returns a column of times, with none missing. Each is in ms since 1970 began in UTC, as
[`time::now`](../time/#now) returns.

### `DataFrame`

```duckstruct nocheck
pub opaque struct DataFrame
```

A table: columns of one length, each with a name of its own. Like every value it never changes: each method returns another one, which shares the columns
that are the same.

#### `DataFrame.booleans`

```duckstruct nocheck
f booleans(self, name: string): Result<[boolean], DataFrameError>
```

Returns the booleans of the column `name`, one for each row.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `name`,
`WrongKind` when it holds something else, and `Missing` when some of its rows have nothing in it: use
[`optional_booleans`](#dataframeoptional_booleans) for those.

#### `DataFrame.column`

```duckstruct nocheck
f column(self, name: string): Result<Column, DataFrameError>
```

Returns the column `name`.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `name`.

#### `DataFrame::concat`

```duckstruct nocheck
f concat(tables: [DataFrame]): Result<DataFrame, DataFrameError>
```

Returns the rows of all of `tables`, one table's after another's. They go together by the columns' names, in the first one's order. With no
tables, it's one with no columns.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when one has a column that the first doesn't, or the other way round, and `WrongKind`
when a column holds something else in one.

#### `DataFrame.describe`

```duckstruct nocheck
f describe(self): DataFrame
```

Returns a row for each column of numbers, that says how they're spread. Its columns are `column` (the name), `count`, `missing`, `mean`,
`stddev` (as a sample's), `min`, `q1`, `median`, `q3` and `max`. The quartiles are as
[`stats::quantile`](../stats/#quantile) has them.

#### `DataFrame.distinct`

```duckstruct nocheck
f distinct(self, names: [string]): Result<DataFrame, DataFrameError>
```

Returns the first row with each of what the columns `names` hold together, in the order they were in.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called one of those.

#### `DataFrame.drop`

```duckstruct nocheck
f drop(self, names: [string]): Result<DataFrame, DataFrameError>
```

Returns the table without the columns `names`.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called one of those.

#### `DataFrame.drop_missing`

```duckstruct nocheck
f drop_missing(self, names: [string]): Result<DataFrame, DataFrameError>
```

Returns the rows with nothing missing from the columns `names`, as in SQL's `where x is not null`. For all columns, that's
`table.drop_missing(table.names())`.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called one of those.

#### `DataFrame.f64s`

```duckstruct nocheck
f f64s(self, name: string): Result<[f64], DataFrameError>
```

Returns the numbers of the column `name`, one for each row. A column of whole numbers can be read so too: otherwise a file whose prices
all happened to be whole would be an error. One past 2^53 is rounded, as `as f64` does.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `name`,
`WrongKind` when it holds something else, and `Missing` when some of its rows have nothing in it: use
[`optional_f64s`](#dataframeoptional_f64s) for those.

```duckstruct
use dataframe::{ DataFrame, Column }

let sales = DataFrame::new([
  ("shop", Column::strings(["Oslo", "Bergen", "Oslo"])),
  ("price", Column::f64s([2.5, 4.0, 1.5])),
  ("count", Column::i64s([10, 3, 7])),
])?

let price = sales.f64s("price")?
let count = sales.i64s("count")?

// What they came to: an ordinary loop over ordinary arrays.
print(for i in 0..sales.length() |0.0| |total| total + price[i] * (count[i] as f64))   // 47.5
```

#### `DataFrame.fill_missing`

```duckstruct nocheck
f fill_missing(self, name: string, value: number | string | boolean): Result<DataFrame, DataFrameError>
```

Returns the table with `value` wherever the column `name` has nothing. Afterwards [`f64s`](#dataframef64s) and the like
can take the column out.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `name`, and `WrongKind` when `value` isn't
what the column holds, even if nothing's missing. That's so for 0.5 and a column of whole numbers.

```duckstruct
use dataframe::{ DataFrame, Column }

let ducks = DataFrame::new([
  ("name", Column::strings(["Daisy", "Donald"])),
  ("weight", Column::optional_f64s([Option::Some { value: 1.5 }, Option::None])),
])?
print(ducks.fill_missing("weight", 2)?.f64s("weight")?)      // [1.5, 2]
print(ducks.drop_missing(["weight"])?.strings("name")?)      // ["Daisy"]
```

#### `DataFrame.filter`

```duckstruct nocheck
f filter(self, keep: f(i32): boolean): DataFrame
```

Returns the rows whose place `keep` returns `true` for, in the order they were in.

Take the columns that it asks about out first, and `keep` can be anything written in Duckstruct. See
[Columns, and the table they're from](#columns-and-the-table-theyre-from).

```duckstruct
use dataframe::{ DataFrame, Column }

let sales = DataFrame::new([
  ("shop", Column::strings(["Oslo", "Bergen", "Oslo"])),
  ("price", Column::f64s([2.5, 4.0, 1.5])),
])?

let shop = sales.strings("shop")?
let price = sales.f64s("price")?
print(sales.filter(f(i) = shop[i] == "Oslo" && price[i] > 2.0))
// shop  price
// Oslo    2.5
// 1 row
```

#### `DataFrame::from_csv`

```duckstruct nocheck
f from_csv(
  text: string,
  separator: string = ",",
  types: Map<string, Kind> = [:],
): Result<DataFrame, DataFrameError>
```

Reads the table that CSV `text` is, whose first row has the columns' names. An empty field is missing. What a column holds is worked out from
all of its fields, or is what `types` says: see [What's read from text](#whats-read-from-text).

**Errors:** [`DataFrameError::Unreadable`](#dataframeerror) when `text` isn't CSV, a row has more or fewer fields than the first, or a field isn't
what `types` says its column holds; `Repeated` when two columns have the same name; and `NoColumn` when `types` names one there isn't.

**Example:**

```duckstruct
use dataframe::{ DataFrame, Kind }

let text = "shop,price,count\nOslo,2.50,3\nBergen,4.00,\n"
let sales = DataFrame::from_csv(text)?
print(sales)
// shop    price  count
// Oslo      2.5      3
// Bergen      4      -
// 2 rows

print(sales.schema()) // ["shop": Kind::String, "price": Kind::F64, "count": Kind::I64]
print(DataFrame::from_csv(text, types=["count": Kind::F64])?.column("count")?.kind()) // Kind::F64
```

A file without a row of names needs one put before it: `DataFrame::from_csv("shop,price,count\n" + text)`.

#### `DataFrame::from_json_lines`

```duckstruct nocheck
f from_json_lines(
  text: string,
  types: Map<string, Kind> = [:],
): Result<DataFrame, DataFrameError>
```

Reads the table that `text` is, with a JSON object on each line: a row, and a column for each key any of them has, in the order they're first
seen. A key that a line doesn't have, or that's `null`, is missing there. Lines with nothing on them are skipped. An array or an object in a row
is kept as its JSON, a string.

**Errors:** [`DataFrameError::Unreadable`](#dataframeerror) when a line isn't a JSON object, or a value isn't what the ones before it in its
column are, or what `types` says; and `NoColumn` when `types` names a column there isn't.

**Example:**

```duckstruct
use dataframe::{ DataFrame }

let lines = "{\"path\": \"/\", \"ms\": 12}\n{\"path\": \"/ducks\", \"ms\": 3.5, \"error\": \"no pond\"}\n"
print(DataFrame::from_json_lines(lines)?)
// path     ms  error
// /        12  -
// /ducks  3.5  no pond
// 2 rows
```

#### `DataFrame::from_rows`

```duckstruct nocheck
f from_rows(rows: [Row], types: Map<string, Kind> = [:]): Result<DataFrame, DataFrameError>
```

Makes a table of the rows a [`sqlite`](../sqlite/) query gives, with a column for each of the query's. SQLite has no booleans or times: a column
of 0 and 1 is `Kind::Boolean`, and one of ms since 1970 `Kind::Time`, if `types` says so. A column of only whole numbers is of `Kind::I64`, also if the
database has it as `real`. No rows at all make a table with no columns, as there's nothing to say which there would be.

**Backends:** LLVM only.

**Errors:** [`DataFrameError::Unreadable`](#dataframeerror) when a column has bytes, or both text and numbers; `Repeated` when two of the query's
columns have the same name (`select a.id, b.id`: use `as`); and `NoColumn` when `types` names one there isn't.

**Example:**

```duckstruct nocheck
use dataframe::{ DataFrame, Kind }
use sqlite::{ open }

let db = open("shop.db")?
let rows = db.query("select shop, price, open from sales", [])?
let sales = DataFrame::from_rows(rows, types=["open": Kind::Boolean])?
```

#### `DataFrame.group_by`

```duckstruct nocheck
f group_by(self, names: [string], aggregates: [Aggregate]): Result<DataFrame, DataFrameError>
```

Returns a row for each of what the columns `names` hold together: those columns, and then one for each of `aggregates`, worked out of the
group's rows. They're in the order each is first seen. With no `names`, all rows are one group.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called what's asked for, `WrongKind` when it doesn't hold what an
aggregate needs, and `Repeated` when two of the new columns would have one name: use `called`.

```duckstruct
use dataframe::{ DataFrame, Column, rows, sum, mean }

let sales = DataFrame::new([
  ("shop", Column::strings(["Oslo", "Bergen", "Oslo"])),
  ("price", Column::f64s([2.5, 4.0, 1.5])),
])?
print(sales.group_by(["shop"], [rows("sales"), sum("price"), mean("price", called="mean")])?)
// shop    sales  price  mean
// Oslo        2      4     2
// Bergen      1      4     4
// 2 rows
print(sales.group_by([], [sum("price")])?.f64s("price")?)   // [8]
```

#### `DataFrame.head`

```duckstruct nocheck
f head(self, count: i32 = 5): DataFrame
```

Returns the first `count` rows, or all of them if there are fewer.

#### `DataFrame.i64s`

```duckstruct nocheck
f i64s(self, name: string): Result<[i64], DataFrameError>
```

Returns the whole numbers of the column `name`, one for each row.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `name`,
`WrongKind` when it holds something else, and `Missing` when some of its rows have nothing in it: use
[`optional_i64s`](#dataframeoptional_i64s) for those.

#### `DataFrame.join`

```duckstruct nocheck
f join(self, other: DataFrame, on: [string], how: Join = Join::Inner): Result<DataFrame, DataFrameError>
```

Returns each row together with those of `other` that have the same in the columns `on`: this table's columns, and then the rest of `other`'s.

A row with several matches is there once for each. They're in this table's order, and then in `other`'s. With `Join::Left`, a row with no match is there
too, missing `other`'s columns. With `Join::Outer`, so are `other`'s with no match, after the rest and missing this table's columns. With no `on`, every
row goes with every other.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when either has none called one of `on`, `WrongKind` when it holds something else in `other`,
and `Repeated` when both have another column of the same name: [`rename`](#dataframerename) one, or [`drop`](#dataframedrop) it.

```duckstruct
use dataframe::{ DataFrame, Column, Join }

let sales = DataFrame::new([
  ("shop", Column::strings(["Oslo", "Bergen", "Oslo"])),
  ("price", Column::f64s([2.5, 4.0, 1.5])),
])?
let shops = DataFrame::new([
  ("shop", Column::strings(["Oslo", "Moss"])),
  ("floors", Column::i64s([3, 1])),
])?
print(sales.join(shops, ["shop"])?)
// shop  price  floors
// Oslo    2.5       3
// Oslo    1.5       3
// 2 rows
print(sales.join(shops, ["shop"], how=Join::Left)?)
// shop    price  floors
// Oslo      2.5       3
// Bergen      4       -
// Oslo      1.5       3
// 3 rows
```

#### `DataFrame.length`

```duckstruct nocheck
f length(self): i32
```

Returns how many rows it has.

#### `DataFrame.names`

```duckstruct nocheck
f names(self): [string]
```

Returns what its columns are called, in order.

#### `DataFrame::new`

```duckstruct nocheck
f new(columns: [(string, Column)]): Result<DataFrame, DataFrameError>
```

Returns a table of `columns`, each after its name, in that order.

**Errors:** [`DataFrameError::Repeated`](#dataframeerror) when two have one name, and `Length` when one isn't
as long as the first.

```duckstruct
use dataframe::{ DataFrame, Column }

let ducks = DataFrame::new([
  ("name", Column::strings(["Daisy", "Donald"])),
  ("weight", Column::optional_f64s([Option::Some { value: 1.5 }, Option::None])),
])?
print(ducks.shape())   // (2, 2)
```

#### `DataFrame.optional_booleans`

```duckstruct nocheck
f optional_booleans(self, name: string): Result<[Option<boolean>], DataFrameError>
```

Returns the booleans of the column `name`, with `Option::None` for each row that has nothing in it.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `name`,
and `WrongKind` when it holds something else.

#### `DataFrame.optional_f64s`

```duckstruct nocheck
f optional_f64s(self, name: string): Result<[Option<f64>], DataFrameError>
```

Returns the numbers of the column `name`, with `Option::None` for each row that has nothing in it.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `name`,
and `WrongKind` when it holds something else.

#### `DataFrame.optional_i64s`

```duckstruct nocheck
f optional_i64s(self, name: string): Result<[Option<i64>], DataFrameError>
```

Returns the whole numbers of the column `name`, with `Option::None` for each row that has nothing in it.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `name`,
and `WrongKind` when it holds something else.

#### `DataFrame.optional_strings`

```duckstruct nocheck
f optional_strings(self, name: string): Result<[Option<string>], DataFrameError>
```

Returns the strings of the column `name`, with `Option::None` for each row that has nothing in it.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `name`,
and `WrongKind` when it holds something else.

#### `DataFrame.optional_times`

```duckstruct nocheck
f optional_times(self, name: string): Result<[Option<f64>], DataFrameError>
```

Returns the times of the column `name`, with `Option::None` for each row that has nothing in it.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `name`,
and `WrongKind` when it holds something else.

#### `DataFrame.rename`

```duckstruct nocheck
f rename(self, from: string, to: string): Result<DataFrame, DataFrameError>
```

Returns the table with its column `from` called `to`, in the same place.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `from`, and `Repeated` when
another is called `to`.

#### `DataFrame.schema`

```duckstruct nocheck
f schema(self): Map<string, Kind>
```

Returns what each column holds, by its name, in order.

#### `DataFrame.select`

```duckstruct nocheck
f select(self, names: [string]): Result<DataFrame, DataFrameError>
```

Returns a table of only the columns `names`, in that order. No rows are copied.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called one of those, and `Repeated`
when one's there twice.

#### `DataFrame.shape`

```duckstruct nocheck
f shape(self): (i32, i32)
```

Returns how many rows it has, and how many columns.

#### `DataFrame.show`

```duckstruct nocheck
f show(self, rows: i32 = 20): string
```

Returns the first `rows` rows as text, lined up under their columns' names. `print(table)` and `"${table}"` write a
table so, with 20 rows. See [How a table is written](#how-a-table-is-written).

#### `DataFrame.slice`

```duckstruct nocheck
f slice(self, start: i32, end: i32): DataFrame
```

Returns the rows from `start` up to but not including `end`. A place before the first row or after the last is
taken as the nearest there is.

#### `DataFrame.sort_by`

```duckstruct nocheck
f sort_by(self, name: string, descending: boolean = false): Result<DataFrame, DataFrameError>
```

Returns the rows in the order of the column `name`, smallest first, or largest first with `descending=true`.

Values are in [the order arrays sort by](../arrays/#ordering), and `false` is before `true`. Rows missing the column are last either way. Rows with
the same in it stay in the order they were, so to sort by two columns, sort by the one that matters most last.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `name`.

#### `DataFrame.strings`

```duckstruct nocheck
f strings(self, name: string): Result<[string], DataFrameError>
```

Returns the strings of the column `name`, one for each row.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `name`,
`WrongKind` when it holds something else, and `Missing` when some of its rows have nothing in it: use
[`optional_strings`](#dataframeoptional_strings) for those.

#### `DataFrame.tail`

```duckstruct nocheck
f tail(self, count: i32 = 5): DataFrame
```

Returns the last `count` rows, or all of them if there are fewer.

#### `DataFrame.times`

```duckstruct nocheck
f times(self, name: string): Result<[f64], DataFrameError>
```

Returns the times of the column `name`, one for each row. They're in ms since 1970 began in UTC, which
[`DateTime::utc`](../time/#datetimeutc) takes.

**Errors:** [`DataFrameError::NoColumn`](#dataframeerror) when there's none called `name`,
`WrongKind` when it holds something else, and `Missing` when some of its rows have nothing in it: use
[`optional_times`](#dataframeoptional_times) for those.

#### `DataFrame.to_csv`

```duckstruct nocheck
f to_csv(self, separator: string = ","): string
```

Returns the table as CSV text, the columns' names first. What's missing is an empty field, and a time is as
[`to_iso`](../time/) writes it in UTC. [`DataFrame::from_csv`](#dataframefrom_csv) with `types=table.schema()` gives the same table
again, except that an empty string comes back missing.

#### `DataFrame.to_json_lines`

```duckstruct nocheck
f to_json_lines(self): string
```

Returns the table as a JSON object for each row, one on a line. What's missing is `null`, and so is what JSON has no number for: `nan` and the
infinities.

**Example:**

```duckstruct
use dataframe::{ DataFrame, Column }

let table = DataFrame::new([("shop", Column::strings(["Oslo", "Moss"])), ("open", Column::booleans([true, false]))])?
print(table.to_json_lines().trim())
// {"shop":"Oslo","open":true}
// {"shop":"Moss","open":false}
```

#### `DataFrame.with`

```duckstruct nocheck
f with(self, name: string, column: Column): Result<DataFrame, DataFrameError>
```

Returns the table with `column` called `name`: in place of the one that's called so, or after the others.

**Errors:** [`DataFrameError::Length`](#dataframeerror) when `column` isn't as long as the table. (A table without columns takes
one of any length.)

```duckstruct
use dataframe::{ DataFrame, Column }

let sales = DataFrame::new([("price", Column::f64s([2.5, 4.0])), ("count", Column::i64s([10, 3]))])?

let price = sales.f64s("price")?
let count = sales.i64s("count")?
let total = for i in 0..sales.length() { price[i] * (count[i] as f64) }
print(sales.with("total", Column::f64s(total))?)
// price  count  total
//   2.5     10     25
//     4      3     12
// 2 rows
```

### `DataFrameError`

```duckstruct nocheck
pub enum DataFrameError {
  NoColumn { name: string, names: [string] },                    // `names` are those there are
  WrongKind { name: string, expected: string, found: Kind },     // `expected` in words: "whole numbers"
  Missing { name: string, count: i32 },                          // how many rows have nothing in it
  Repeated { name: string },                                     // two columns would have the name
  Length { name: string, expected: i32, found: i32 },            // it isn't as long as the table
  OutOfRange { name: string, value: i64, field: string },        // `field` is a type: "u8"
  Unreadable { reason: string, line: i32, column: i32 },         // where in the text, from 1; 0 if there's nothing to say
}
```

What's wrong with what was asked of a table, or with the text it's read from. `name` is the column's. It implements [`Error`](../../errors/), and `message()` says it in
a sentence: ``no column `nmae`: there are name, age``.

### `Join`

```duckstruct nocheck
pub enum Join { Inner, Left, Outer }
```

Which rows a join keeps: those with a match (`Inner`), all of the first table's too (`Left`), or all of both (`Outer`). See
[`DataFrame.join`](#dataframejoin).

### `Kind`

```duckstruct nocheck
pub enum Kind { F64, I64, Boolean, String, Time }
```

What a column holds. A `Time` is an `f64`, in ms since 1970 began in UTC, that's written as a date.

## Notes

### Columns, and the table they're from

`table.f64s("price")` is an ordinary array, which knows nothing of the table. It's as the table was: after a
[`filter`](#dataframefilter) the rows that are left are at other places, so **take the columns out again from the new table**. An array
from before is longer, and would silently be read at the wrong row:

```duckstruct
use dataframe::{ DataFrame, Column }

let table = DataFrame::new([("n", Column::i64s([1, 2, 3]))])?
let n = table.i64s("n")?
let large = table.filter(f(i) = n[i] > 1i64)

print(n[0])                    // 1, which isn't in `large`
print(large.i64s("n")?[0])     // 2
```

It's also what makes a filter quick: the name is looked up once, not for each row.

### How a table is written

- Numbers are lined up on the right, and everything else on the left.
- What's missing is `-`.
- A line break in a string is written `\n`, a tab `\t` and a backslash `\\`. One of more than 40 characters is cut to 39 and a `…`.
- A time is written in UTC, as [`DateTime.to_iso`](../time/#datetimeto_iso) does.
- The last line says how many rows there are, and how many of those aren't shown.

### Groups

- **What's missing isn't in what an aggregate works out.** A group with no values has a sum of 0 and a count of 0, and nothing for the others.
- **Rows missing what they're grouped by** are a group of their own, as in SQL.
- **`nan`** is a number: all of them are one group, and a group with one has it as its sum, mean, least and greatest. 0 and -0 are the same.
- **No rows** make no groups, but `group_by([], ...)` always gives one row.

### Joins

- **Rows missing what they're joined by** match nothing, not even each other, as in SQL. (pandas matches them.)
- **`nan`** matches `nan`, and 0 matches -0, as they're one group in [`group_by`](#dataframegroup_by).
- **Whole numbers** only match whole numbers. One of the columns can be [made](#columnf64s) the other's kind first.

### Missing, and `nan`

A row that has nothing in a column isn't one with `nan` in it. `nan` is a number, which a calculation gave, and stays one:
[`f64s`](#dataframef64s) returns it with the others.

### What's read from text

CSV doesn't say what a field is, so [`DataFrame::from_csv`](#dataframefrom_csv) reads all of a column before it decides. It takes the first of
these that every field is, leaving out the empty ones:

| Kind | Fields |
| --- | --- |
| `I64` | whole numbers: `42`, `-7` |
| `F64` | numbers: `4.00`, `42`, `1e-7`, `NaN`, `Infinity` |
| `Boolean` | `true` and `false` |
| `Time` | times in UTC as `to_csv` writes them: `2024-01-10T10:00:00.000Z` |
| `String` | anything else, and a column with nothing in it |

**What could be more than a number stays a string**, so nothing is lost: `007` and `+47` (a code, a phone number), `1e5` (a part's name), a number
with more digits than an `f64` holds, `yes`, and dates in any other form. `types` is for when you know better, and takes more: with `Kind::I64`, `007`
is 7, and with `Kind::Time` any date [`DateTime::parse`](../time/) reads is one. A field that doesn't fit is then an error that says which line.

What's guessed depends on the file. One day's file may have no price with a fraction, and another a `n/a` in it. A program that's to work on more than
the file in front of you should say in `types` what it relies on.

JSON does say what a value is, so strings stay strings, but for a column whose every string is a time as `to_json_lines` writes them. Whole
numbers are exact up to an `i64`'s limits, where `json::parse` rounds those past 2^53.

## See also

- [A program that sums up files](https://github.com/jharrilim/duckstruct/tree/main/examples/summary) by the columns it's told to.
- [How quick it is](https://github.com/jharrilim/duckstruct/blob/main/bench/dataframe/README.md), next to pandas and Polars.
- [Arrays](../arrays/), for tables whose columns are known when the program is written.
- [`stats`](../stats/), whose functions take the arrays that a table's columns are.
- [`csv`](../csv/) and [`sqlite`](../sqlite/), where rows often come from.
- [`rows`](../rows/), which isn't a table: many vectors of one length, to compare one with.
