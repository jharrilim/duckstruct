---
title: sqlite
description: Keeping data in a SQLite database, and reading its rows into your own structs.
tableOfContents:
  maxHeadingLevel: 4
---

Keeping data in a [SQLite](https://sqlite.org) database, which is a single file, and reading
its rows into your own structs.

```duckstruct nocheck
use sqlite::{ open, Db, Changed, Row, Value }
```

**Backends:** native only. See [Targets](../../cli/#targets). `sqlite` is a builtin module:
`use sqlite::...` means this one, not a `sqlite.ds` of your own.

SQLite itself is built into your program, so there's nothing to install where it runs.
The first build of a program that uses `sqlite` compiles it, which takes some seconds;
later builds reuse that.

Every call here is an ordinary one: it returns when it's done, with no `await`. What can
fail returns a `Result`, which `?` takes apart (see [Errors](../../errors/)).

```duckstruct
use sqlite::{ open }

struct Duck { id: number, name: string, quacks: number }

let db = open(":memory:")?
db.exec("create table ducks (id integer primary key, name text not null, quacks integer not null)")?

let insert = "insert into ducks (name, quacks) values (?, ?)"
db.run(insert, ["Daisy", 3])?
let added = db.run(insert, ["Donald", 12])?
print("added duck ${added.last_id}")   // added duck 2

for row in db.query("select * from ducks where quacks > ?", [5])? {
  let duck = Duck::from_row(row)?
  print("${duck.name} quacks ${duck.quacks} times")   // Donald quacks 12 times
}
db.close()
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`open`](#open) | Opens the database in the file at `path`, making it if there's none. |

### Functions on your own types

| Name | Description |
| --- | --- |
| [`Type::from_row`](#typefrom_row) | Reads a row into a struct, each field from the column of the same name. |

### Types

| Name | Description |
| --- | --- |
| [`Changed`](#changed) | What `run` did: how many rows it changed, and the id of the row inserted last. |
| [`Db`](#db) | An open database. |
| [`Row`](#row) | A row a query returned: its columns' names, and their values. |
| [`SqliteError`](#sqliteerror) | What went wrong with a database. |
| [`Value`](#value) | What a column of a row holds. |

## Functions

### `open`

```duckstruct nocheck
f open(path: string): Result<Db, SqliteError>
```

Opens the database in the file at `path`, making it if there's none.

The path `":memory:"` is a database kept in memory, gone once it's closed. That's handy
for tests.

A [`with let`](../../syntax/#closing-what-you-open-with-let) closes one for you:
`with let db = open("ducks.db")? { ... }`. Databases still open when the program ends are
closed.

**Errors:** [`SqliteError::Failed`](#sqliteerror), when the file can't be opened or made.

## Functions on your own types

### `Type::from_row`

```duckstruct nocheck
f from_row(row: Row): Result<Type, SqliteError>
```

Reads a row into a struct, each field from the column of the same name. Any struct `Type` has
it whose fields are of these types:

| Field's type | The column holds |
|---|---|
| `number` | an integer or a real |
| `string` | text |
| `boolean` | a number: `0` is `false`, any other is `true` |
| `bytes` | a blob |
| `Option<T>`, of one of these | a `T`, or `NULL` for `Option::None` |

Columns that aren't fields are ignored. If two columns have a field's name, the first is
read. Name a computed column with `as`: `select count(*) as total` fills a field `total`.

A struct with a field of another type (an array, another struct, an enum, a union) has no
`from_row`, and neither does an enum. Writing it is an error when the program is checked:

```duckstruct fails
struct Flock { name: string, ducks: [string] }

let read = Flock::from_row   // error: field `ducks` of `Flock` isn't a type a column holds
```

**Errors:** [`SqliteError::Mismatch`](#sqliteerror) when a column doesn't fit its field, with
a message such as `column quacks: expected a number, found NULL`. A missing column is one too
(`found no such column`), except for an `Option` field, where it's `Option::None`: so
check the spelling if an `Option` is always empty.

```duckstruct
use sqlite::{ open }

struct Duck { name: string, lost: boolean, nick: Option<string> }

let db = open(":memory:")?
db.exec("create table ducks (name text, lost integer, nick text)")?
db.run("insert into ducks values (?, ?, ?)", ["Daisy", false, Option::None])?

match db.query_one("select name, lost, nick from ducks", [])? {
  Option::Some { value: row } => {
    let duck = Duck::from_row(row)?
    print(duck.name)   // Daisy
    print(duck.lost)   // false
    print(match duck.nick { Option::Some { value } => value, Option::None => "no nickname" })   // no nickname
  },
  Option::None => print("no ducks"),
}
```

## Types

### `Changed`

```duckstruct nocheck
pub struct Changed {
  changes: number,   // how many rows the statement changed
  last_id: number,   // the id of the last row inserted through this Db, 0 before any
}
```

What [`run`](#dbrun) did: how many rows it changed, and the id of the row inserted last.

### `Db`

```duckstruct nocheck
pub opaque struct Db
```

An open database, as [`open`](#open) returns it.

A `Db` can be passed around and copied like any value; every copy is the same database.
Only `sqlite` makes one, and its fields can't be read.

[`run`](#dbrun), [`query`](#dbquery) and [`query_one`](#dbquery_one) take exactly one
statement, and its [parameters](#parameters). A second statement in the text is an error,
where SQLite would leave it out.

#### `Db.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the database. Returns `false` if it was already closed.

#### `Db.exec`

```duckstruct nocheck
f exec(self, sql: string): Result<number, SqliteError>
```

Runs any number of statements separated by `;`, with no parameters, and returns how many
rows the last to change any changed.

It's for making tables, and for [transactions](#transactions): `db.exec("begin")?`.

**Errors:** a [`SqliteError`](#sqliteerror) when a statement fails.

#### `Db.query`

```duckstruct nocheck
f query(
  self,
  sql: string,
  params: [number | string | boolean | bytes | Option<number | string | boolean | bytes>],
): Result<[Row], SqliteError>
```

Runs one statement and returns its rows, all of them.

All of a query's rows are read at once, so use `limit` when there may be many. Read each
with [`Type::from_row`](#typefrom_row), or by column with [`Row.get`](#rowget).

**Errors:** a [`SqliteError`](#sqliteerror) when the statement fails, there's more than one,
or it's given more or fewer values than it has `?`s.

#### `Db.query_one`

```duckstruct nocheck
f query_one(
  self,
  sql: string,
  params: [number | string | boolean | bytes | Option<number | string | boolean | bytes>],
): Result<Option<Row>, SqliteError>
```

Runs one statement and returns its first row, or `Option::None` if it has none.

**Errors:** as [`query`](#dbquery).

#### `Db.run`

```duckstruct nocheck
f run(
  self,
  sql: string,
  params: [number | string | boolean | bytes | Option<number | string | boolean | bytes>],
): Result<Changed, SqliteError>
```

Runs one statement, such as an `insert`, `update` or `delete`, and returns what it
[`Changed`](#changed).

**Errors:** as [`query`](#dbquery).

```duckstruct
use sqlite::{ open }

let db = open(":memory:")?
db.exec("create table ducks (name text, weight real, lost integer)")?
db.run("insert into ducks values (?, ?, ?)", ["Daisy", Option::None, true])?
let found = db.run("update ducks set lost = ? where name = ?", [false, "Daisy"])?
print(found.changes)   // 1
```

### `Row`

```duckstruct nocheck
pub struct Row { columns: [string], values: [Value] }
```

A row a query returned: its columns' names, and their values, in the same order. It can be
read without a struct, when the columns aren't known ahead.

```duckstruct
use sqlite::{ open, Value }

f show(v: Value): string = match v {
  Value::Null => "nothing",
  Value::Number { value } => "${value}",
  Value::Text { value } => value,
  Value::Bytes { value } => value.to_hex(),
}

let db = open(":memory:")?
for row in db.query("select 'Daisy' as name, 2.5 as weight, null as nick", [])? {
  for i in 0..row.columns.length() {
    print(row.columns[i] + ": " + show(row.values[i]))   // name: Daisy, weight: 2.5, nick: nothing, a line each
  }
  match row.get("weight") {
    Option::Some { value } => print(show(value)),   // 2.5
    Option::None => print("no such column"),
  }
}
```

#### `Row.get`

```duckstruct nocheck
f get(self, column: string): Option<Value>
```

Returns the value in the column of that name, or `Option::None` if there's no such column.
If the query returns several columns of that name, it's the first.

### `SqliteError`

```duckstruct nocheck
enum SqliteError {
  Failed { code: number, message: string },  // SQLite's own error
  TooLarge { column: string },               // an integer past 2^53, in this column
  Mismatch { column: string, expected: string, found: string },  // `from_row`: a column that doesn't fit
  Closed,                                    // the database was closed
}
```

What went wrong with a database. When something goes wrong, the `Result` is an `Err` holding
one.

`code` is one of SQLite's [result codes](https://sqlite.org/rescode.html), such as `19`
when a constraint fails. Too many or too few parameters is code `25`.

A program that uses `sqlite` has `SqliteError` without importing it. It implements
[`Error`](../prelude/#error), so `?` at the top level stops the program with a message
such as `no such table: geese`. Its `message()` is:

- `Failed`: SQLite's `message`;
- `TooLarge`: `column weight: an integer too large for a number`;
- `Mismatch`: `column quacks: expected a number, found NULL`;
- `Closed`: `the database is closed`.

### `Value`

```duckstruct nocheck
pub enum Value {
  Null,
  Number { value: number },
  Text { value: string },
  Bytes { value: bytes },
}
```

What a column of a row holds.

SQLite doesn't check that text is UTF-8, as a `string` always is. Text that isn't reads as
`Value::Bytes`.

A `number` holds whole numbers exactly up to 2^53, and SQLite's integers go further.
Reading a larger one is the error [`SqliteError::TooLarge`](#sqliteerror), rather than a
number that's slightly off. Store such values as text.

## Notes

### Parameters

Each `?` in a statement stands for a value, given in order in an array, to
[`run`](#dbrun), [`query`](#dbquery) and [`query_one`](#dbquery_one). `[]` is for a
statement with none. Always pass values this way: text put into the SQL itself can be read
as SQL.

| Value | Stored as |
|---|---|
| a `number` | an integer if it's whole (up to 2^53 either way), else a real. `nan` is stored as `NULL` |
| a `string` | text |
| a `boolean` | `1` or `0` |
| `bytes` | a blob |
| an `Option` of one of these | its value, or `NULL` for `Option::None` |

A statement given more or fewer values than it has `?`s is an error: `SqliteError::Failed`
with code `25`.

### Transactions

Run `begin` and `commit` with [`exec`](#dbexec), or `rollback` to undo what was done since
`begin`. Many inserts into a file are also much faster in one transaction:

```duckstruct
use sqlite::{ open }

let db = open(":memory:")?
db.exec("create table ponds (name text unique)")?

db.exec("begin")?
let added = for name in ["north", "south", "north"] |true| |ok, i|
  match db.run("insert into ponds values (?)", [name]) {
    Result::Ok { value } => ok,
    Result::Err { error } => {
      print(error.message())   // UNIQUE constraint failed: ponds.name
      break false
    },
  }
db.exec(if added { "commit" } else { "rollback" })?
print(db.query("select * from ponds", [])?.length())   // 0
```

### Good to know

- **Other tasks wait.** A query runs to its end before anything else does, so a slow one
  in an [`http`](../http/) server holds up its other connections.
- **All of a query's rows are read at once.** Use `limit` when there may be many.
- **Several programs can share a file.** If another has it locked, a call waits up to 5
  seconds, then fails with `database is locked`.
- **Foreign keys aren't enforced** unless you ask, which is SQLite's own default:
  `db.exec("pragma foreign_keys = on")?` after opening.

## See also

- [Errors](../../errors/): `Result`, `?` and the `Error` trait.
- [`with let`](../../syntax/#closing-what-you-open-with-let): closing a database when you're
  done with it.
- [`dataframe`](../dataframe/#dataframefrom_rows): a query's rows as a table.
- [`json`](../json/): `Type::decode` and `Type::encode`, the same for JSON.
