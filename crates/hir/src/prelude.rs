//! The prelude: types every program has without a `use`, written in duckstruct and lowered
//! into each program before its own code is checked (see docs/design/errors.md). A program
//! that defines an item of the same name (its own `Option`, say) keeps its own, and goes
//! without the prelude's, except for `Error`, which is then hidden (`hidden_by`).

use std::collections::HashMap;

use crate::stmt::Stmt;
use crate::ty::TypeExpr;
use crate::Database;

/// The prelude's source.
pub const PRELUDE: &str = r#"
enum Result<T, E> { Ok { value: T }, Err { error: E } }
enum Option<T> { Some { value: T }, None }
trait Error { f message(self): string; }

trait Search {
  f find(self, keep: f(_): boolean);
  f any(self, test: f(_): boolean);
  f all(self, test: f(_): boolean);
  f position(self, keep: f(_): boolean);
}
impl Search for array {
  f find(self, keep: f(_): boolean) =
    for x in self |Option::None| |acc, i| if keep(x) { break Option::Some { value: x } } else { acc }
  f any(self, test: f(_): boolean) = for x in self |false| |acc, i| if test(x) { break true } else { acc }
  f all(self, test: f(_): boolean) = for x in self |true| |acc, i| if test(x) { acc } else { break false }
  f position(self, keep: f(_): boolean) =
    for x in self |Option::None| |acc, i| if keep(x) { break Option::Some { value: i } } else { acc }
}

struct TextError { at: number, byte: number }
impl Error for TextError {
  f message(self) = "not UTF-8: the character at byte " + self.at + " (" + self.byte + ") isn't valid"
}
trait ToText { f to_text(self); }
impl ToText for bytes {
  f to_text(self) = {
    let at = self.__text_error_at()
    if at < 0 { Result::Ok { value: self.to_text_lossy() } } else { Result::Err { error: TextError { at, byte: self[at] } } }
  }
}

trait Replace { f replace(self, from: string, to: string); }
impl Replace for string {
  f replace(self, from: string, to: string): string =
    if from != "" { self.split(from).join(to) }
    else if self.length() == 0 { to }
    else { to + self.chars().join(to) + to }
}
trait ToNumber { f to_number(self); }
impl ToNumber for string {
  f to_number(self) =
    if self.__is_decimal() { Option::Some { value: self.__to_number() } } else { Option::None }
}

trait Get {
  f get(self, i: number);
}
impl Get for array {
  f get(self, i: number) =
    if i >= 0 && i < self.length() && i % 1 == 0 { Option::Some { value: self[i] } } else { Option::None }
}
"#;

/// The prelude's items written with others of its items: a program that defines one of
/// those itself doesn't get the item (nor its impls).
pub(crate) const USES: &[(&str, &[&str])] = &[
  ("Search", &["Option"]),
  ("Get", &["Option"]),
  ("ToNumber", &["Option"]),
  ("ToText", &["Result", "TextError"]),
];

/// What the prelude's `Error` is called in a program that has an `Error` of its own, as a
/// module's item would be: the prelude's error types, and the modules', still implement it.
const HIDDEN_ERROR: &str = "prelude/Error";

/// The prelude's items that `program`'s own don't replace but hide, each with what it's
/// called instead: `Error`, unless the program's is the same trait, which stands in for it.
pub(crate) fn hidden_by(program: &ast::Root) -> HashMap<String, String> {
  let hidden = program.stmts().any(|stmt| {
    let name = match &stmt {
      ast::Stmt::EnumDef(def) => def.name(),
      ast::Stmt::StructDef(def) => def.name(),
      ast::Stmt::TraitDef(def) => def.name(),
      ast::Stmt::VariableDef(def) => def.name(),
      ast::Stmt::FunctionDef(def) => def.name(),
      _ => None,
    };
    name.is_some_and(|n| n.text() == "Error")
      && !Database::default()
        .lower_stmts(stmt)
        .iter()
        .any(is_the_error_trait)
  });
  hidden
    .then(|| ("Error".to_string(), HIDDEN_ERROR.to_string()))
    .into_iter()
    .collect()
}

/// Whether `stmt` declares a trait with just the prelude's `Error`'s method.
fn is_the_error_trait(stmt: &Stmt) -> bool {
  let Stmt::TraitDef { methods, .. } = stmt else {
    return false;
  };
  matches!(methods.as_slice(), [m] if m.name == "message"
  && m.params == ["self"]
  && match &m.ret {
    None => true,
    Some(TypeExpr::Named { path, .. }) => path == &["string"],
    Some(_) => false,
  })
}

/// What a program that uses the `file` module has too (as has the module): why a file
/// couldn't be read or written.
pub const FILE_PRELUDE: &str = r#"
enum FileError {
  NotFound { path: string },
  Denied { path: string },
  Failed { path: string },
  NotText { path: string, at: number },
}
impl Error for FileError {
  f message(self) = match self {
    FileError::NotFound { path } => "file not found: " + path,
    FileError::Denied { path } => "permission denied: " + path,
    FileError::Failed { path } => "couldn't use file: " + path,
    FileError::NotText { path, at } => "not UTF-8 text: " + path + ", from byte " + at,
  }
}
"#;

/// The `net` module's part of the prelude: `NetError`, for programs that use the module.
pub const NET_PRELUDE: &str = r#"
enum NetError {
  InvalidAddress { address: string },
  NotFound { host: string },
  Refused { address: string },
  Unreachable { address: string },
  TimedOut { address: string },
  Reset { address: string },
  InUse { address: string },
  Denied { address: string },
  Closed,
  NotText { at: number },
  Failed { address: string, code: string },
}
impl Error for NetError {
  f message(self) = match self {
    NetError::InvalidAddress { address } => "not an address: " + address,
    NetError::NotFound { host } => "no such host: " + host,
    NetError::Refused { address } => "connection refused by " + address,
    NetError::Unreachable { address } => "can't reach " + address,
    NetError::TimedOut { address } => "timed out waiting for " + address,
    NetError::Reset { address } => "connection reset by " + address,
    NetError::InUse { address } => "address already in use: " + address,
    NetError::Denied { address } => "not allowed to use " + address,
    NetError::Closed => "the socket is closed",
    NetError::NotText { at } => "not UTF-8 text, from byte " + at,
    NetError::Failed { address, code } => "network error " + code + " with " + address,
  }
}
"#;

/// The `http` module's part of the prelude, after `net`'s: `HttpError`, why a `Client` got no
/// response.
pub const HTTP_PRELUDE: &str = r#"
enum HttpError {
  Network { error: NetError },
  InvalidUrl { url: string },
  Unsupported { url: string },
  InvalidRequest { problem: string },
  BadResponse { url: string, problem: string },
  TooLarge { url: string },
}
impl Error for HttpError {
  f message(self) = match self {
    HttpError::Network { error } => error.message(),
    HttpError::InvalidUrl { url } => "not an http:// URL: " + url,
    HttpError::Unsupported { url } => "https isn't supported yet: " + url,
    HttpError::InvalidRequest { problem } => problem,
    HttpError::BadResponse { url, problem } => "bad response from " + url + ": " + problem,
    HttpError::TooLarge { url } => "the response is too large: " + url,
  }
}
"#;

/// The `sqlite` module's part of the prelude: `SqliteError`, for programs that use the
/// module.
pub const SQLITE_PRELUDE: &str = r#"
enum SqliteError {
  Failed { code: number, message: string },
  TooLarge { column: string },
  Mismatch { column: string, expected: string, found: string },
  Closed,
}
impl Error for SqliteError {
  f message(self) = match self {
    SqliteError::Failed { code, message } => message,
    SqliteError::TooLarge { column } => "column " + column + ": an integer too large for a number",
    SqliteError::Mismatch { column, expected, found } => "column " + column + ": expected " + expected + ", found " + found,
    SqliteError::Closed => "the database is closed",
  }
}
"#;

/// The parts of the prelude a standard library module adds to the programs that use it
/// (and to the module itself): each module's name, and its part.
pub const MODULE_PRELUDES: &[(&str, &str)] = &[
  ("file", FILE_PRELUDE),
  ("net", NET_PRELUDE),
  ("http", HTTP_PRELUDE),
  ("sqlite", SQLITE_PRELUDE),
];
