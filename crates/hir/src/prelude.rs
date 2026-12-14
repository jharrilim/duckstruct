//! The prelude: types every program has without a `use`, written in duckstruct and lowered
//! into each program before its own code is checked (see docs/design/errors.md). A program
//! that defines an item of the same name (its own `Option`, say) keeps its own.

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
  ("ToText", &["Result", "TextError"]),
];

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
