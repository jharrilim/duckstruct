//! The prelude: types every program has without a `use`, written in duckstruct and lowered
//! into each program after its own definitions (see docs/design/errors.md). A program that
//! defines an item of the same name (its own `Option`, say) keeps its own.

/// The prelude's source.
pub const PRELUDE: &str = r#"
enum Result<T, E> { Ok { value: T }, Err { error: E } }
enum Option<T> { Some { value: T }, None }
trait Error { f message(self): string; }
"#;
