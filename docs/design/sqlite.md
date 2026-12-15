# The `sqlite` module: a database in a file

Status: planned. Builds on opaque handles ([net.md](net.md)) and the generated readers of
[json.md](json.md).

## Goal

Programs can keep data in a SQLite database, a single file, on both backends, with the
same results and errors: open one, change it, and read rows back into the program's own
types. It's meant for local tools, single-machine servers, tests, and a showcase: the
API server example keeping its ducks in a table, deployed to Heroku. (A Heroku dyno's
disk is wiped when it restarts, so data there doesn't last. That's fine for a demo; a
real deployment there wants Postgres, under "Later".)

Not goals: a query builder or an ORM, connection pools, or async queries (see
Decisions).

## The model at a glance

```duckstruct nocheck
use sqlite::{ open, SqliteError }

struct Duck { id: number, name: string, quacks: number, lost: boolean }

f main(): Result<number, SqliteError> = {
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
  Result::Ok { value: 0 }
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
closed when the program ends.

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

**Parameters** are an array, one element per `?`, in order. Each is a `number`, `string`,
`boolean` (stored as `1` or `0`, as SQLite has no booleans), `bytes` (a blob), or an
`Option` of one of those, where `Option::None` is `NULL`. `["Daisy", 3, false]` is an
array of `string | number | boolean`, which the checker already allows. Values never go
into the SQL text, so there's no injection to guard against.

More parameters than `?`s is SQLite's own error (`column index out of range`). Fewer is
not: SQLite binds the missing ones as `NULL`, on both backends. Refusing that too would
need the statement's count of `?`s, which `sqlite3_bind_parameter_count` gives on LLVM
but `node:sqlite` doesn't expose; see "Open questions".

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
column, rather than a value that's silently off. Node's `node:sqlite` stops there too.
Store such values as text.

### Reading rows into types

`Type::from_row(row)` gives a `Result<Type, SqliteError>`, written from the type's
declaration as `Type::from_json` is, by the same generator (`crates/hir/src/decode.rs`).
Using it brings in `sqlite` without a `use`, as `decode` brings in `json`.

Each field is read from the column of its name:

| Field type | Read from |
|---|---|
| `number` | an integer or real |
| `string` | text |
| `boolean` | an integer: `0` is `false`, anything else `true` |
| `bytes` | a blob |
| `Option<T>` | `NULL` (or no such column) is `Option::None`, else as `T` |

Columns the type doesn't name are ignored. A row is flat, so a field of another type
(a struct, an array, an enum) is an error where `from_row` is written, as a function
field is for `from_json`. A column of the wrong kind, or missing for a field that isn't
an `Option`, is `SqliteError::Mismatch`.

### Errors

```duckstruct nocheck
pub enum SqliteError {
  // SQLite's own: its result code (19 is a constraint failing) and message.
  Failed { code: number, message: string },
  // An integer too large for a number, in this column.
  TooLarge { column: string },
  // A row read into a type: this column is missing, or isn't what the field needs.
  Mismatch { column: string, expected: string },
  // The database was closed.
  Closed,
}
```

It implements `Error`: `message()` gives `no such table: geese`,
`column quacks: expected a number`, and so on. The module adds it in a prelude of its own,
as `net` adds `NetError`.

### Transactions

`db.exec("begin")` and `db.exec("commit")` for now. A `db.transaction(f)` that commits
when `f` gives `Ok` and rolls back otherwise needs the checker to pass `Result`s through
a function value cleanly; it's under "Later".

## How it's built

The module is written in duckstruct over small leaves that step through a statement,
the way `http` is written over `net`. Both backends implement only the leaves, so rows,
parameters, errors and `from_row` behave the same on each.

| Leaf | Does |
|---|---|
| `__sqlite_open(path)`, `__sqlite_close(db)` | open and close, by handle |
| `__sqlite_exec(db, sql)` | runs statements without parameters |
| `__sqlite_prepare(db, sql)` | a statement handle, or an error |
| `__sqlite_bind(stmt, i, value)` | sets parameter `i` (a number, string, bytes, or null) |
| `__sqlite_step(stmt)` | `1` for a row, `0` when done, `-1` for an error |
| `__sqlite_columns(stmt)` | the column names |
| `__sqlite_column(stmt, i)` | column `i` of the current row as a `Value` |
| `__sqlite_finish(stmt)` | the changes and last row id, and frees the statement |
| `__sqlite_error(db)` | the last error's code and message |

### JavaScript

Node has SQLite built in, as `node:sqlite` (Node 22.5 and later; this repository's Node
is 26), so there's no npm dependency. A runtime file, loaded only when a program uses the
module, keeps a table of `DatabaseSync` objects and statements by handle.

- **Statements:** `prepare` gives a `StatementSync`. `setReturnArrays(true)` and
  `iterate()` step through rows as arrays, and `columns()` gives their names.
- **Results:** `run()` gives `{ changes, lastInsertRowid }`.
- **Booleans:** Node can't bind them (`ERR_INVALID_ARG_TYPE`), so the module turns them
  into `1` and `0` before binding.
- **Large integers:** reading one throws `ERR_OUT_OF_RANGE`; the leaf gives
  `SqliteError::TooLarge` for it.
- **Errors:** Node's carry `errcode` and `errstr`; the message is SQLite's own
  (`no such table: nope`), as `sqlite3_errmsg` gives on LLVM.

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
  directory, keyed by SQLite's version and the C compiler, so later builds only link.
- **Options:** `SQLITE_OMIT_LOAD_EXTENSION`, so it doesn't need `-ldl`, and the rest of
  SQLite's defaults.
- **Linking generally.** Today `link_object_to_executable` (`crates/compile/src/lib.rs`)
  takes one `uses_net` flag. It becomes a list each module gives: the C sources to
  compile beside the program, the cached objects, and the flags. `net` and `sqlite` are
  its first two entries.
- **Versions.** Node's SQLite and the bundled one may be different versions. Tests avoid
  anything that depends on the version: `sqlite_version()`, and messages that changed
  between releases.

### Blocking

Every call is an ordinary function, not a task: SQLite works on a local file and answers
in microseconds to milliseconds. Node's `DatabaseSync` blocks too. On LLVM, a query
holds the scheduler while it runs, so other tasks, such as an `http` server's other
connections, wait for it. That's the right trade for a local file. A long query would
show it; moving queries to the file helper thread is under "Later".

### The playground

A browser has no SQLite, so a program using `sqlite` stops at once in the playground with
a message saying so, as one using `net` does. The docs' examples still run, on Node,
in `docs_examples`; they use `":memory:"` or a file they write.

## Tests

- **Program tests** (`tests/programs/`) on both backends:
  - creating tables, inserting, updating and deleting, with the `changes` and `last_id`
    each gives;
  - each kind of value both ways: numbers (integer and real), text (with non-ASCII and
    empty strings), booleans, blobs (empty ones too), and `NULL` through `Option`;
  - `from_row`, including a missing column and a wrong kind;
  - errors: bad SQL, a constraint failing (code 19), too many parameters, an integer
    beyond 2^53, and using a closed database; and too few parameters binding `NULL`;
  - a database in a file, written, closed, opened again and read back.

  Every line of the memory snapshot must stay `live=0`.
- **Checker tests:** `from_row` on a type with a field it can't read is an error where
  it's written.
- **Docs examples** in the new reference page, run by `docs_examples`.

## Steps

1. **Environment variables**, separate and first: `env(name)` gives an `Option<string>`
   (`process.env` on JavaScript, `getenv` on LLVM). The showcase needs it for Heroku's
   `PORT`; it's useful anyway. Built: the `os` module, `use os::{ env }`.
2. **The module on JavaScript:** `Db`, `open`, `close`, `exec`, `run`, `query`,
   `query_one`, `Value`, `Row`, `SqliteError`, over the leaves and `node:sqlite`.
3. **`from_row`**, from the JSON generator, with its errors.
4. **LLVM:** the bundled SQLite compiled once and cached, `sqlite.c`, and linking
   generalised from `uses_net`.
5. **Docs:** a reference page, `site/src/content/docs/docs/reference/sqlite.md`, listed
   in `site/astro.config.mjs`.
6. **The showcase:** `examples/api-server` keeps its ducks in a table (`POST /ducks`
   adds one, `GET /ducks` lists them), listens on `0.0.0.0` at `env("PORT")` (or 8080
   when it isn't set), and gets a short guide to deploying it to Heroku. The simplest way
   to deploy is a container that builds the native program on Linux, which Heroku runs
   with `heroku container:push`. The JavaScript build also works, with a `package.json`
   for Heroku's Node buildpack.

## Later

- **Postgres**, for a database that lasts on Heroku and elsewhere. It's a client written
  over `net`, and needs:
  - reading and writing big-endian integers in `bytes`;
  - SHA-256, HMAC, PBKDF2, base64 and random bytes, for Postgres's SCRAM-SHA-256 login;
  - TLS, which Heroku Postgres requires (`node:tls` on JavaScript, a TLS library on
    LLVM).
- **`db.transaction(f)`**, committing or rolling back.
- **Named parameters** (`:name`), read from a struct.
- **Queries on the helper thread** on LLVM, if a long one holding the scheduler matters.
- **Reusing prepared statements** for the same SQL, if preparing shows up in profiles.
- **Writing rows from types:** `Type::insert_params(value)`, giving a struct's fields as
  parameters in declared order.

## Open questions

- **Too few parameters.** Should `run` and `query` refuse fewer parameters than `?`s,
  rather than binding `NULL` as SQLite does? On JavaScript the module would have to count
  the `?`s in the SQL itself, skipping those in strings and comments, since
  `node:sqlite` doesn't give the count.

## Decisions

- **SQLite before Postgres.** It's much less work: no network, login or TLS. It's useful
  for local tools and tests, and makes a fun showcase. Postgres comes after, for data
  that has to last.
- **Bundled, not the system's `libsqlite3`.**
  - Pros: every program carries the same SQLite and runs anywhere, with nothing to
    install. That suits the Heroku showcase.
  - Cons: `ds` grows by about 9 MB, the first build of a program using it is slow until
    the object is cached, and it's third-party code in the repository.
- **Written in duckstruct over step-by-step leaves**, as `http` is over `net`. Both
  backends implement only the leaves, so rows, parameters and errors can't differ
  between them. The cost is building rows in duckstruct a value at a time, which is
  small next to SQLite's own work.
- **Calls block, rather than giving tasks.** It's simpler to use: no `.await` on every
  query, and no `sync`. It matches Node's `DatabaseSync`, and SQLite on a local file is
  fast. The cost is that, on LLVM, a slow query holds up other tasks while it runs.
- **Parameters as a plain array of values.** `["Daisy", 3]` reads naturally, needs no
  wrapper per value, and the checker already types mixed arrays as unions. Booleans and
  `Option` are converted by the module, the same on both backends.
- **One number type, with an error beyond 2^53**, rather than giving integers as text
  or adding an integer type. Wrong values never come back silently, and SQLite rarely
  holds integers that large outside IDs. They can be stored as text.
- **`from_row` from the JSON generator**, rather than reading rows through
  `Type::from_json`. Rows have booleans as `0` and `1`, and blobs, which JSON can't
  express, and a row is flat, so its rules differ; the generator already knows how to
  write a reader per type.
