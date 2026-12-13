//! The prelude: types every program has without a `use`, written in duckstruct and lowered
//! into each program before its own code is checked (see docs/design/errors.md). A program
//! that defines an item of the same name (its own `Option`, say) keeps its own.

/// The prelude's source.
pub const PRELUDE: &str = r#"
enum Result<T, E> { Ok { value: T }, Err { error: E } }
enum Option<T> { Some { value: T }, None }
trait Error { f message(self): string; }
"#;

/// What a program that uses the `file` module has too (as has the module): why a file
/// couldn't be read or written.
pub const FILE_PRELUDE: &str = r#"
enum FileError { NotFound { path: string }, Denied { path: string }, Failed { path: string } }
impl Error for FileError {
  f message(self) = match self {
    FileError::NotFound { path } => "file not found: " + path,
    FileError::Denied { path } => "permission denied: " + path,
    FileError::Failed { path } => "couldn't use file: " + path,
  }
}
"#;
