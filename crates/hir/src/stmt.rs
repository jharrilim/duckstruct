use crate::host::HostItem;
use crate::ty::{StructField, TypeExpr};
use crate::DatabaseIdx;

#[derive(Debug, Clone)]
pub struct TraitMethodSig {
  pub name: String,
  pub params: Vec<String>,
  /// Each parameter's annotated type, lined up with `params`.
  pub param_types: Vec<Option<TypeExpr>>,
  /// For each parameter with a default, the function that gives it.
  pub defaults: Vec<Option<String>>,
  pub ret: Option<TypeExpr>,
}

#[derive(Debug, Clone)]
pub struct ImplMethod {
  pub name: String,
  pub value: DatabaseIdx,
}

#[derive(Debug, Clone)]
pub enum Stmt {
  VariableDef {
    name: String,
    value: DatabaseIdx,
    pub_vis: bool,
    /// `let name: Type = ...`.
    ty: Option<TypeExpr>,
  },
  FunctionDef {
    name: String,
    value: DatabaseIdx,
    pub_vis: bool,
  },
  StructDef {
    name: String,
    pub_vis: bool,
    /// `opaque struct`: only its own module's code can build one or read its fields.
    opaque: bool,
    /// Its type parameters (`struct Pair<A, B>`); an enum's variant has the enum's.
    type_params: Vec<String>,
    fields: Vec<StructField>,
    /// A `struct` of an `extern` block, which C lays out: each field's fixed length, for
    /// an array (`[u8; 16]`). `None` for any other struct.
    c_layout: Option<Vec<Option<u64>>>,
  },
  TraitDef {
    name: String,
    methods: Vec<TraitMethodSig>,
    pub_vis: bool,
  },
  ImplDef {
    trait_name: String,
    for_type: String,
    methods: Vec<ImplMethod>,
  },
  /// What an `extern "js"` block declares.
  Host {
    name: String,
    pub_vis: bool,
    item: HostItem,
  },
  /// path = module path (e.g. ["helper"] or ["subdir", "helper"]); items = names to import.
  Use {
    path: Vec<String>,
    items: Vec<String>,
  },
  Expr(DatabaseIdx),
}
