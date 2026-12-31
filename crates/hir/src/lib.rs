pub use db::{
  own_trait_type, taken_types, Database, DefaultOf, DefaultProblem, ExportHandle, ExportParam,
  ExportSig, ExportTypeSig, ForeignProblem, Tests, TypeFunctionProblem, CONVERSIONS, RESULT_LEN,
};
pub use expr::{
  BinaryOp, CField, CType, CallbackSig, Expr, ForeignMode, ForeignParam, Piece, UnaryOp,
};
pub use stmt::Stmt;

pub mod asserts;
mod db;
mod decode;
pub mod expr;
pub mod host;
mod link;
pub mod pat;
mod prelude;
mod prune;
mod reach;
pub mod regex;
mod rows;
mod stable_ids;
pub mod stmt;
mod tables;
pub mod ty;

pub use link::{
  link, link_reached, link_standard_library, link_tests, link_unreached, module_of_item, own_name,
  qualified, Conversion, Imports, LinkProblem, Location, Module, Unreached, CHANNEL, MAP,
};
pub use prelude::{
  FILE_PRELUDE, HIDDEN_PRELUDE, HTTP_PRELUDE, MODULE_PRELUDES, NET_PRELUDE, OS_PRELUDE, PRELUDE,
  SQLITE_PRELUDE,
};

pub type DatabaseIdx = data_structures::arena::Idx<Expr>;

/// Lower a program, with the prelude (`Result`, `Option`, `Error`) after its own
/// definitions: each prelude item the program doesn't define itself.
pub fn lower(ast: ast::Root) -> Database {
  let mut db = Database::default();
  db.redefined = prelude::Redefined::by(&ast);
  db.lower(ast);
  let mut used: Vec<String> = db
    .uses
    .iter()
    .filter_map(|(path, _)| path.first().cloned())
    .collect();
  if db.has_extern {
    used.push("extern".to_string());
  }
  if db.has_extern_js {
    used.push("browser".to_string());
  }
  db.lower_prelude(&used);
  db
}

/// `lower`, for the standard library module `module`, which may declare `opaque struct`s.
/// It gets its own part of the prelude (`file`'s `FileError`) whether or not it uses
/// itself. Like a program, it keeps its own item of a prelude item's name (a helper
/// called `__read`), checked with its other items, and the prelude's is hidden from it.
pub fn lower_standard_library(ast: ast::Root, module: &str) -> Database {
  let mut db = Database::default();
  db.redefined = prelude::Redefined::by(&ast);
  db.standard_library = true;
  db.lower(ast);
  db.standard_library = false;
  db.lower_prelude(&[module.to_string()]);
  db
}
