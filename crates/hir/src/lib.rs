pub use db::Database;
pub use expr::{BinaryOp, Expr, UnaryOp};
pub use stmt::Stmt;

mod db;
pub mod expr;
pub mod pat;
mod prelude;
pub mod stmt;
pub mod ty;

pub use prelude::PRELUDE;

pub type DatabaseIdx = data_structures::arena::Idx<Expr>;

/// Lower a program, with the prelude (`Result`, `Option`, `Error`) after its own
/// definitions: each prelude item the program doesn't define itself.
pub fn lower(ast: ast::Root) -> Database {
  let mut db = Database::default();
  db.lower(ast);
  db.lower_prelude();
  db
}
