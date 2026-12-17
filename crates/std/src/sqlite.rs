//! Standard library `sqlite` module: a database in a file (see docs/design/sqlite.md).
//!
//! Native only (docs/design/targets.md). Every call is an ordinary one that returns when
//! it's done, giving a `Result` with a `SqliteError` (which programs using the module get in
//! their prelude). A `Db` is opaque: a handle into the runtime's table of open databases,
//! which only this module's code reads.
//!
//! The leaves are steps of running a statement, which the LLVM backend implements by name
//! in `sqlite.c`, over SQLite itself, bundled. A database runs one statement at a time,
//! so they take its handle: `prepare` starts one, `bind_*` sets its parameters, `step`
//! moves to its next row, whose columns the rest read, and `finish` frees it. Nothing
//! here waits, so no other code runs between them.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
pub opaque struct Db { handle: number }

// What `run` did: the rows it changed, and the id of the row inserted last.
pub struct Changed { changes: number, last_id: number }

// What a column of a row holds.
pub enum Value {
  Null,
  Number { value: number },
  Text { value: string },
  Bytes { value: bytes },
}

pub struct Row { columns: [string], values: [Value] }

// The database in the file at `path`, made if there's none; `":memory:"` is one in memory.
pub f open(path: string): Result<Db, SqliteError> = {
  let handle = __sqlite_open(path)
  if handle > 0 { Result::Ok { value: Db { handle } } }
  else { Result::Err { error: __failure(0) } }
}

trait Database {
  f exec(self, sql: string);
  f run(self, sql: string, params);
  f query(self, sql: string, params);
  f query_one(self, sql: string, params);
  f close(self);
}

impl Database for Db {
  // Runs the statements in `sql`, which take no parameters: the rows the last to change
  // any changed.
  f exec(self, sql: string): Result<number, SqliteError> = {
    let changes = __sqlite_exec(self.handle, sql)
    if changes < 0 { Result::Err { error: __failure(self.handle) } }
    else { Result::Ok { value: changes } }
  }
  f run(
    self,
    sql: string,
    params: [number | string | boolean | bytes | Option<number | string | boolean | bytes>],
  ): Result<Changed, SqliteError> = {
    let h = self.handle
    match __start(h, sql, params) {
      Option::Some { value } => Result::Err { error: value },
      Option::None => {
        let last = while true |1| |s| {
          let s = __sqlite_step(h)
          if s == 1 { s } else { break s }
        }
        let error = __failure(h)
        let done = Changed { changes: __sqlite_changes(h), last_id: __sqlite_last_id(h) }
        let _ = __sqlite_finish(h)
        if last < 0 { Result::Err { error } } else { Result::Ok { value: done } }
      },
    }
  }
  f query(
    self,
    sql: string,
    params: [number | string | boolean | bytes | Option<number | string | boolean | bytes>],
  ): Result<[Row], SqliteError> = {
    let read = __rows(self.handle, sql, params, false)
    match read.error {
      Option::Some { value } => Result::Err { error: value },
      Option::None => Result::Ok { value: read.rows },
    }
  }
  f query_one(
    self,
    sql: string,
    params: [number | string | boolean | bytes | Option<number | string | boolean | bytes>],
  ): Result<Option<Row>, SqliteError> = {
    let read = __rows(self.handle, sql, params, true)
    match read.error {
      Option::Some { value } => Result::Err { error: value },
      Option::None => Result::Ok { value: read.rows.get(0) },
    }
  }
  // Whether it was open.
  f close(self): boolean = __sqlite_close(self.handle) > 0
}

trait Columns {
  f get(self, column: string);
}

impl Columns for Row {
  // The value in `column`: the first, if the query gives several the same name.
  f get(self, column: string): Option<Value> =
    for name in self.columns |Option::None| |found, i|
      if name == column { break Option::Some { value: self.values[i] } } else { found }
}

// The last thing to go wrong with the database `h`, or with opening one for 0.
f __failure(h: number): SqliteError = {
  let code = __sqlite_code(h)
  if code < 0 { SqliteError::Closed } else { SqliteError::Failed { code, message: __sqlite_message(h) } }
}

// Starts the one statement in `sql`, with its parameters set: what went wrong, if anything.
f __start(
  h: number,
  sql: string,
  params: [number | string | boolean | bytes | Option<number | string | boolean | bytes>],
): Option<SqliteError> = {
  let wanted = __sqlite_prepare(h, sql)
  let given = params.length()
  if wanted < 0 { Option::Some { value: __failure(h) } }
  else if wanted != given {
    let _ = __sqlite_finish(h)
    // SQLite's code for a parameter out of range. It would take too few as `NULL`s.
    Option::Some { value: SqliteError::Failed { code: 25, message: "wrong number of parameters: the statement takes ${wanted}, not ${given}" } }
  }
  else {
    let set = for p in params |true| |ok, i| if __bind(h, i + 1, p) { true } else { break false }
    if set { Option::None }
    else {
      let error = __failure(h)
      let _ = __sqlite_finish(h)
      Option::Some { value: error }
    }
  }
}

f __bind(
  h: number,
  i: number,
  p: number | string | boolean | bytes | Option<number | string | boolean | bytes>,
): boolean = match p {
  Option::Some { value } => __bind_value(h, i, value),
  Option::None => __sqlite_bind_null(h, i) > 0,
  number n => __sqlite_bind_number(h, i, n) > 0,
  string s => __sqlite_bind_text(h, i, s) > 0,
  boolean b => __sqlite_bind_number(h, i, if b { 1 } else { 0 }) > 0,
  bytes b => __sqlite_bind_bytes(h, i, b) > 0,
}

f __bind_value(h: number, i: number, p: number | string | boolean | bytes): boolean = match p {
  number n => __sqlite_bind_number(h, i, n) > 0,
  string s => __sqlite_bind_text(h, i, s) > 0,
  boolean b => __sqlite_bind_number(h, i, if b { 1 } else { 0 }) > 0,
  bytes b => __sqlite_bind_bytes(h, i, b) > 0,
}

// The rows read, and what stopped it, if anything.
struct Reading { rows: [Row], error: Option<SqliteError> }

f __rows(
  h: number,
  sql: string,
  params: [number | string | boolean | bytes | Option<number | string | boolean | bytes>],
  one: boolean,
): Reading = match __start(h, sql, params) {
  Option::Some { value } => Reading { rows: [], error: Option::Some { value } },
  Option::None => {
    let columns = for i in 0..__sqlite_columns(h) |[]| |names| names.push(__sqlite_name(h, i))
    let read = while true |Reading { rows: [], error: Option::None }| |acc| {
      let s = __sqlite_step(h)
      if s == 0 { break acc }
      else if s < 0 { break Reading { rows: [], error: Option::Some { value: __failure(h) } } }
      else {
        let large = __sqlite_too_large(h)
        if large >= 0 {
          break Reading { rows: [], error: Option::Some { value: SqliteError::TooLarge { column: columns[large] } } }
        } else {
          let values = for i in 0..columns.length() |[]| |vs| vs.push(__value(h, i))
          let next = Reading { rows: acc.rows.push(Row { columns, values }), error: Option::None }
          if one { break next } else { next }
        }
      }
    }
    let _ = __sqlite_finish(h)
    read
  },
}

f __value(h: number, i: number): Value = {
  let kind = __sqlite_kind(h, i)
  if kind == 1 { Value::Number { value: __sqlite_number(h, i) } }
  else if kind == 2 { Value::Text { value: __sqlite_text(h, i) } }
  else if kind == 3 { Value::Bytes { value: __sqlite_bytes(h, i) } }
  else { Value::Null }
}
"#;

/// A leaf's signature, written with a letter for each type: `n`umber, `s`tring, `b`ytes.
fn signature(params: &str, ret: char) -> Ty {
  let ty = |c| match c {
    's' => Ty::String(None),
    'b' => Ty::Bytes(None),
    _ => Ty::Number(None),
  };
  Ty::Function {
    params: params.chars().map(ty).collect(),
    ret: Some(Box::new(ty(ret))),
  }
}

const fn leaf(name: &'static str, signature: fn() -> Ty) -> ExternalDescriptor {
  ExternalDescriptor {
    name,
    backends: BackendSet::LLVM,
    signature,
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "sqlite",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    leaf("__sqlite_open", || signature("s", 'n')),
    leaf("__sqlite_close", || signature("n", 'n')),
    leaf("__sqlite_code", || signature("n", 'n')),
    leaf("__sqlite_message", || signature("n", 's')),
    leaf("__sqlite_exec", || signature("ns", 'n')),
    leaf("__sqlite_prepare", || signature("ns", 'n')),
    leaf("__sqlite_bind_null", || signature("nn", 'n')),
    leaf("__sqlite_bind_number", || signature("nnn", 'n')),
    leaf("__sqlite_bind_text", || signature("nns", 'n')),
    leaf("__sqlite_bind_bytes", || signature("nnb", 'n')),
    leaf("__sqlite_step", || signature("n", 'n')),
    leaf("__sqlite_columns", || signature("n", 'n')),
    leaf("__sqlite_name", || signature("nn", 's')),
    leaf("__sqlite_too_large", || signature("n", 'n')),
    leaf("__sqlite_kind", || signature("nn", 'n')),
    leaf("__sqlite_number", || signature("nn", 'n')),
    leaf("__sqlite_text", || signature("nn", 's')),
    leaf("__sqlite_bytes", || signature("nn", 'b')),
    leaf("__sqlite_changes", || signature("n", 'n')),
    leaf("__sqlite_last_id", || signature("n", 'n')),
    leaf("__sqlite_finish", || signature("n", 'n')),
  ],
};
