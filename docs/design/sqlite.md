# The `sqlite` module: a database in a file

Status: built: the module (`crates/std/src/sqlite.rs`), `from_row`, the reference page and
the showcase (see Steps). Builds on opaque handles ([net.md](net.md)) and
the generated readers of [json.md](json.md).

## Goal

Native programs (LLVM; JavaScript is for the browser, see [targets.md](targets.md)) can
keep data in a SQLite database, a single file: open one, change it, and read rows back
into the program's own types. It's meant for local tools, single-machine servers, tests, and a showcase: the
API server example keeping its ducks in a table, deployed to Heroku. (A Heroku dyno's
disk is wiped when it restarts, so data there doesn't last. That's fine for a demo; a
real deployment there wants Postgres, under "Later".)

Not goals: a query builder or an ORM, connection pools, or async queries (see
Decisions).

## The model at a glance

```duckstruct nocheck
use sqlite::{ open, SqliteError }

struct Duck { id: number, name: string, quacks: number, lost: boolean }

f main(): Result<number, SqliteError> {
  let db = open("ducks.db")?
  db.exec("create table if not exists ducks (
    id integer primary key, name text not null, quacks integer, lost integer)")?

  let made = db.run("insert into ducks (name, quacks, lost) values (?, ?, ?)", ["Daisy", 3, false])?
  print("added duck ${made.last_id}")

  for row in db.query("select * from ducks where quacks > ?", [1])? {
    let duck = Duck::from_row(row)?
    print(duck.name + " quacks " + duck.quacks + " times")
  }
  db.close()
  0
}
```

## The API

### Opening and closing

| Function or method | Gives |
|---|---|
| `open(path)` | `Result<Db, SqliteError>`: the database in the file at `path`, made if it isn't there; `":memory:"` is a database in memory, gone when closed |
| `db.close()` | closes it; using it after is `SqliteError::Closed` |

A `Db` is an opaque handle, as a `net` `Connection` is: only the module makes one, it can
be passed around and copied, and every copy is the same database. Anything still open is
closed when the program ends. While another process has the file locked, a call waits up to
5 seconds for it, then fails with SQLite's `database is locked`.

### Changing and reading

| Method | Gives |
|---|---|
| `db.exec(sql)` | `Result<number, SqliteError>`: runs one or more statements, separated by `;`, taking no parameters (creating tables, `begin`, `commit`); gives the rows the last one changed |
| `db.run(sql, params)` | `Result<Changed, SqliteError>`: runs one statement with `?` parameters, for `insert`, `update` and `delete` |
| `db.query(sql, params)` | `Result<[Row], SqliteError>`: one statement's rows, all of them |
| `db.query_one(sql, params)` | `Result<Option<Row>, SqliteError>`: its first row, if any |

```duckstruct nocheck
pub struct Changed { changes: number, last_id: number }
```

`changes` is 0 after a statement that changes no rows, where SQLite's own count stays at
the statement's before. `last_id` is the row id of the last row inserted through this `Db`
(0 before any); one past 2^53 is the nearest number, since the row is already in.

`run` and `query` take exactly one statement, and refuse a second one, which SQLite would
leave out without a word.

**Parameters** are an array, one element per `?`, in order. Each is a `number`, `string`,
`boolean` (stored as `1` or `0`, as SQLite has no booleans), `bytes` (a blob), or an
`Option` of one of those, where `Option::None` is `NULL`. `["Daisy", 3, false]` is an
array of `string | number | boolean`, which the checker already allows. Values never go
into the SQL text, so there's no injection to guard against.

Too many or too few parameters is an error, `SqliteError::Failed` with SQLite's code 25 for
one out of range. (SQLite itself would bind missing ones as `NULL`.) `nan` is stored as
`NULL`, as SQLite has no value for it.

Named parameters (`:name`) come later, if wanted.

### Rows and values

```duckstruct nocheck
pub enum Value {
  Null,
  Number { value: number },
  Text { value: string },
  Bytes { value: bytes },
}
pub struct Row { columns: [string], values: [Value] }
```

| Method | Gives |
|---|---|
| `row.get(column)` | the column's `Value`, an `Option<Value>`: `None` if the row has no such column |

**Integers and reals are both `number`s**, as duckstruct has one number type. An
integer a number can't hold exactly, beyond ±2^53, is `SqliteError::TooLarge` with its
column, rather than a value that's silently off. Store such values as text. A whole number
goes in as an integer.

SQLite doesn't check that text is UTF-8, which a `string` must be: text that isn't reads as
`Value::Bytes`.

### Reading rows into types

`Type::from_row(row)` gives a `Result<Type, SqliteError>`, written from the type's
declaration as `Type::from_json` is (by `crates/hir/src/rows.rs`, linked in the same way).
Using it brings in `sqlite` without a `use`, as `decode` brings in `json`.

Each field is read from the column of its name:

| Field type | Read from |
|---|---|
| `number` | an integer or real |
| `string` | text |
| `boolean` | an integer or real: `0` is `false`, anything else `true` |
| `bytes` | a blob |
| `Option<T>` | `NULL` (or no such column) is `Option::None`, else as `T` |

Columns the type doesn't name are ignored, and the first is read if several have a
field's name. A row is flat, so a field of another type (a struct, an array, an enum, a
union) is an error where `from_row` is written, as a function field is for `from_json`.
So is a type that isn't a struct. A column of the wrong kind, or missing for a field that isn't
an `Option`, is `SqliteError::Mismatch`.

### Errors

```duckstruct nocheck
pub enum SqliteError {
  // SQLite's own: its result code (19 is a constraint failing) and message.
  Failed { code: number, message: string },
  // An integer too large for a number, in this column.
  TooLarge { column: string },
  // A row read into a type: this column is missing, or isn't what the field needs.
  // `expected` and `found` are for people: "a number", and "NULL" or "no such column".
  Mismatch { column: string, expected: string, found: string },
  // The database was closed.
  Closed,
}
```

It implements `Error`: `message()` gives `no such table: geese`,
`column quacks: expected a number, found NULL`, and so on. The module adds it in a prelude of its own,
as `net` adds `NetError`.

### Transactions

`db.exec("begin")` and `db.exec("commit")` for now. A `db.transaction(f)` that commits
when `f` gives `Ok` and rolls back otherwise needs the checker to pass `Result`s through
a function value cleanly; it's under "Later".

## How it's built

The module is written in duckstruct over small leaves that step through a statement,
the way `http` is written over `net`. The C runtime implements only the leaves, so rows,
parameters, errors and `from_row` are written once, in duckstruct.

| Leaf | Does |
|---|---|
| `__sqlite_open(path)`, `__sqlite_close(db)` | open and close, by handle |
| `__sqlite_exec(db, sql)` | runs statements without parameters: the rows changed |
| `__sqlite_prepare(db, sql)` | makes `sql` the database's statement: how many parameters it takes |
| `__sqlite_bind_null(db, i)`, `_bind_number`, `_bind_text`, `_bind_bytes` | sets parameter `i` |
| `__sqlite_step(db)` | `1` for a row, `0` when done, `-1` for an error |
| `__sqlite_columns(db)`, `__sqlite_name(db, i)` | how many columns, and their names |
| `__sqlite_too_large(db)` | the row's first column whose integer is too large, or `-1` |
| `__sqlite_kind(db, i)`, then `_number`, `_text` or `_bytes` | what column `i` of the row holds, and its value |
| `__sqlite_changes(db)`, `__sqlite_last_id(db)` | the rows changed, and the last row id |
| `__sqlite_finish(db)` | frees the statement |
| `__sqlite_code(db)`, `__sqlite_message(db)` | the last error (`-1`: the database is closed) |

They take the database, not a statement: a call runs one to its end and nothing else runs
meanwhile, so each database has at most one. All of them give a number, a string or bytes.

### LLVM

A C runtime, `sqlite.c`, wraps SQLite's C API (`sqlite3_open_v2`, `sqlite3_prepare_v2`,
`sqlite3_bind_*`, `sqlite3_step`, `sqlite3_column_*`) with a handle table, as `net.c`
does for sockets. It's linked only into programs that use `sqlite`.

**SQLite itself is bundled**: its single-file C source, which is public domain, is kept
in the repository and compiled into programs that use the module. So a program carries
its own SQLite and needs nothing installed where it runs. That's what makes the Heroku
showcase simple. Bundling it is a new third-party dependency, approved (December 2026).

- **Compiled once.** `sqlite3.c` is about 9 MB of C and takes tens of seconds to compile.
  `ds` compiles it the first time a program needs it and keeps the object in a cache
  directory (`$DUCKSTRUCT_CACHE`, or `duckstruct` in the user's cache directory), keyed by
  SQLite's source, its options and the C compiler, so later builds only link.
- **Options:** `SQLITE_OMIT_LOAD_EXTENSION`, so it doesn't need `-ldl`, and the rest of
  SQLite's defaults.
- **Linking generally.** `link_executable` (`crates/compile/src/link.rs`) adds up what each
  module a program uses needs: C sources to compile beside the program, objects already
  compiled, and flags. `net` and `sqlite` are its two entries.

### Blocking

Every call is an ordinary function, not a task: SQLite works on a local file and answers
in microseconds to milliseconds. A query holds the scheduler while it runs, so other
tasks, such as an `http` server's other connections, wait for it. That's the right trade for a local file. A long query would
show it; moving queries to the file helper thread is under "Later".

### JavaScript

None: `sqlite` needs a native build, as `file` and `net` do (see
[targets.md](targets.md)). Compiling a program that uses it to JavaScript is the
`module::native_only` error.

## Tests

- **Program tests** (`tests/programs/`, with `// skip-js`), run on LLVM in Docker:
  - creating tables, inserting, updating and deleting, with the `changes` and `last_id`
    each gives;
  - each kind of value both ways: numbers (integer and real), text (with non-ASCII and
    empty strings), booleans, blobs (empty ones too), and `NULL` through `Option`;
  - `from_row`, including a missing column and a wrong kind;
  - errors: bad SQL, a constraint failing (code 19), too many parameters, an integer
    beyond 2^53, too few parameters, and using a closed database;
  - a database in a file, written, closed, opened again and read back.

  Every line of the memory snapshot must stay `live=0`.
- **Checker tests:** `from_row` on a type with a field it can't read is an error where
  it's written.
- **Docs examples** in the new reference page, checked for LLVM by `docs_examples`.

## Steps

1. **Environment variables**, separate and first: `env(name)` gives an `Option<string>`
   (`getenv`). The showcase needs it for Heroku's `PORT`; it's useful anyway. Built:
   the `os` module, `use os::{ env }`.
2. **Native only:** JavaScript is for the browser ([targets.md](targets.md)). Built:
   `file`, `net`, `http` and `os` no longer compile to JavaScript.
3. **The module:** the bundled SQLite compiled once and cached, `sqlite.c`, linking
   generalised from `uses_net`, and `Db`, `open`, `close`, `exec`, `run`, `query`,
   `query_one`, `Value`, `Row`, `SqliteError` over the leaves. Built.
4. **`from_row`**, written from a struct as the JSON readers are, with its errors. Built.
5. **Docs:** a reference page, `site/src/content/docs/docs/reference/sqlite.md`, listed
   in `site/astro.config.mjs`. Built.
6. **The showcase:** `examples/api-server` keeps its ducks in a table (`POST /ducks`
   adds one, `GET /ducks` lists them), listens on `0.0.0.0` at `env("PORT")` (or only on
   this machine, at 8080, when it isn't set), and has a `Dockerfile` that builds the
   native program on Linux. Built. How to deploy it to a particular host is left out of
   this repo.

## Later

- **Postgres**, for a database that lasts on Heroku and elsewhere. It's a client written
  over `net`, and needs:
  - reading and writing big-endian integers in `bytes` (the bitwise operators,
    [bitwise.md](bitwise.md), make this short Duckstruct; no methods for it yet);
  - SHA-256, HMAC, PBKDF2, base64 and random bytes, for Postgres's SCRAM-SHA-256 login:
    all built, in `crypto` ([crypto.md](crypto.md)), `base64` and `random`;
  - TLS, which Heroku Postgres requires: built for clients ([https.md](https.md)), though
    Postgres starts TLS partway, after a request in plain text, which `net` doesn't offer
    yet.
- **`db.transaction(f)`**, committing or rolling back.
- **Named parameters** (`:name`), read from a struct.
- **Queries on the helper thread** on LLVM, if a long one holding the scheduler matters.
- **Reusing prepared statements** for the same SQL, if preparing shows up in profiles.
- **Writing rows from types:** `Type::insert_params(value)`, giving a struct's fields as
  parameters in declared order.

## Decisions

- **SQLite before Postgres.** It's much less work: no network, login or TLS. It's useful
  for local tools and tests, and makes a fun showcase. Postgres comes after, for data
  that has to last.
- **Bundled, not the system's `libsqlite3`.**
  - Pros: every program carries the same SQLite and runs anywhere, with nothing to
    install. That suits the Heroku showcase.
  - Cons: `ds` grows by about 9 MB, the first build of a program using it is slow until
    the object is cached, and it's third-party code in the repository.
- **Written in duckstruct over step-by-step leaves**, as `http` is over `net`. The C
  runtime implements only the leaves, so rows, parameters and errors are the module's
  own. The cost is building rows in duckstruct a value at a time, which is
  small next to SQLite's own work.
- **Calls block, rather than giving tasks.** It's simpler to use: no `.await` on every
  query, and no `sync`. SQLite on a local file is fast. The cost is that a slow query holds
  up other tasks while it runs.
- **A wrong number of parameters is an error**, too few as well as too many. A missing one
  is far more often a mistake than a `NULL`, which `Option::None` says plainly.
- **Parameters as a plain array of values.** `["Daisy", 3]` reads naturally, needs no
  wrapper per value, and the checker already types mixed arrays as unions. Booleans and
  `Option` are converted by the module.
- **One number type, with an error beyond 2^53**, rather than giving integers as text
  or adding an integer type. Wrong values never come back silently, and SQLite rarely
  holds integers that large outside IDs. They can be stored as text.
- **`from_row` generated as the JSON readers are**, rather than reading rows through
  `Type::from_json`. Rows have booleans as `0` and `1`, and blobs, which JSON can't
  express, and a row is flat, so its rules differ. Its generator is a small one of its
  own, sharing the step that links what's written into the program.
