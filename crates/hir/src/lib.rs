pub use db::Database;
pub use expr::{BinaryOp, Expr, Piece, UnaryOp};
pub use stmt::Stmt;

mod db;
mod decode;
pub mod expr;
mod link;
pub mod pat;
mod prelude;
pub mod stmt;
pub mod ty;

pub use link::{link, own_name, qualified, Imports, LinkProblem, Location, Module};
pub use prelude::{FILE_PRELUDE, PRELUDE};

pub type DatabaseIdx = data_structures::arena::Idx<Expr>;

/// Lower a program, with the prelude (`Result`, `Option`, `Error`) after its own
/// definitions: each prelude item the program doesn't define itself.
pub fn lower(ast: ast::Root) -> Database {
  let mut db = Database::default();
  db.lower(ast);
  let uses_file = db
    .uses
    .iter()
    .any(|(path, _)| path.first().is_some_and(|m| m == "file"));
  db.lower_prelude(uses_file);
  db
}

/// `lower`, for a standard library module, which may declare `opaque struct`s. The `file`
/// module gets its part of the prelude (`FileError`) whether or not it uses itself.
pub fn lower_standard_library(ast: ast::Root, file: bool) -> Database {
  let mut db = Database::default();
  db.standard_library = true;
  db.lower(ast);
  db.standard_library = false;
  db.lower_prelude(file);
  db
}
