use crate::typed_hir::{Ty, TypedExpr, TypedStmt};
use data_structures::arena::{Arena, Idx};
use data_structures::FxIndexMap;

pub type TypedDatabaseIdx = Idx<TypedExpr>;

/// This is basically the same as the hir Database, but with types solved.
#[derive(Debug, Default)]
pub struct TypedDatabase {
  exprs: Arena<TypedExpr>,
  /// Top-level statements in source order, keyed by name (`""` for expression statements).
  stmts: Vec<(String, TypedStmt)>,
  /// Index into `stmts` of each named definition, and of the last expression under `""`.
  defs: FxIndexMap<String, usize>,
}

impl TypedDatabase {
  pub fn alloc(&mut self, expr: TypedExpr) -> TypedDatabaseIdx {
    self.exprs.alloc(expr)
  }

  pub fn expr(&self, idx: &TypedDatabaseIdx) -> &TypedExpr {
    &self.exprs[*idx]
  }

  /// Whether evaluating `idx` pauses: it contains an `await` outside any function defined
  /// in it. A function whose body does is async.
  pub fn contains_await(&self, idx: &TypedDatabaseIdx) -> bool {
    match self.expr(idx) {
      TypedExpr::Await { .. } => true,
      e => e.children().iter().any(|c| self.contains_await(c)),
    }
  }

  /// Whether evaluating `idx` may return early through a `?` (outside any function defined
  /// in it).
  pub fn contains_try(&self, idx: &TypedDatabaseIdx) -> bool {
    match self.expr(idx) {
      TypedExpr::Try {
        top_level: false, ..
      } => true,
      e => e.children().iter().any(|c| self.contains_try(c)),
    }
  }

  /// Whether evaluating `idx` may `break` out of the loop whose body it is: a `break` in
  /// it, outside any loop or function defined in it.
  pub fn contains_break(&self, idx: &TypedDatabaseIdx) -> bool {
    match self.expr(idx) {
      TypedExpr::Break { .. } => true,
      TypedExpr::For { .. } | TypedExpr::While { .. } | TypedExpr::FunctionDef(_) => false,
      e => e.children().iter().any(|c| self.contains_break(c)),
    }
  }

  pub fn expr_mut(&mut self, idx: &TypedDatabaseIdx) -> &mut TypedExpr {
    &mut self.exprs[*idx]
  }

  pub fn expr_replace(&mut self, idx: &TypedDatabaseIdx, expr: TypedExpr) {
    self.exprs[*idx] = expr;
  }

  // Used for when lifetimes are the same
  pub fn exprs2(
    &self,
    idx1: &TypedDatabaseIdx,
    idx2: &TypedDatabaseIdx,
  ) -> (&TypedExpr, &TypedExpr) {
    (&self.exprs[*idx1], &self.exprs[*idx2])
  }

  /// Adds a top-level statement. Expression statements are always appended, so every one
  /// is kept in source order; redefining a name replaces the earlier definition in place.
  pub fn define(&mut self, name: String, stmt: TypedStmt) {
    // Unnamed statements (expressions and impls) are each kept; an impl doesn't stand for
    // the last expression statement either.
    if matches!(stmt, TypedStmt::ImplDef { .. }) {
      self.stmts.push((name, stmt));
      return;
    }
    let is_expr = matches!(stmt, TypedStmt::Expr(_));
    match self.defs.get(&name) {
      Some(&i) if !is_expr => self.stmts[i].1 = stmt,
      _ => {
        self.defs.insert(name.clone(), self.stmts.len());
        self.stmts.push((name, stmt));
      }
    }
  }

  /// Has `name` stand for the definition `binding` (a redefinition's hidden name).
  pub fn alias(&mut self, name: String, binding: &str) {
    if let Some(&i) = self.defs.get(binding) {
      self.defs.insert(name, i);
    }
  }

  /// The definition named `name`. `""` gives the last top-level expression statement.
  pub fn definition(&self, name: &str) -> Option<&TypedStmt> {
    self.defs.get(name).map(|&i| &self.stmts[i].1)
  }

  /// The definition written with the name `name`, not one that redefines it (which goes
  /// by a hidden name, though `definition` gives it for `name`): what a reference to
  /// `name` in the typed program means.
  pub fn own_definition(&self, name: &str) -> Option<&TypedStmt> {
    self
      .stmts
      .iter()
      .find(|(n, stmt)| {
        n == name && !matches!(stmt, TypedStmt::Expr(_) | TypedStmt::ImplDef { .. })
      })
      .map(|(_, stmt)| stmt)
  }

  pub fn definition_expr(&self, name: &str) -> Option<&TypedExpr> {
    let def = self.definition(name);
    def.map(|d| self.expr(d.value()))
  }

  /// Every top-level statement in source order, expression statements included (named `""`).
  pub fn defs_iter(&self) -> Vec<(&String, &TypedStmt)> {
    self.stmts.iter().map(|(name, stmt)| (name, stmt)).collect()
  }

  pub fn edit_ty(&mut self, idx: &TypedDatabaseIdx, mut edit_fn: impl FnMut(Ty) -> Ty) {
    let expr = self.expr_mut(idx);
    let ty = edit_fn(expr.ty());
    expr.replace_ty(ty);
  }
}
