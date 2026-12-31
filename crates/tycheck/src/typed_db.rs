use std::cell::RefCell;

use crate::typed_hir::{Ty, TypedExpr, TypedStmt};
use data_structures::arena::{Arena, Idx};
use data_structures::FxIndexMap;

pub type TypedDatabaseIdx = Idx<TypedExpr>;

/// This is basically the same as the hir Database, but with types solved.
#[derive(Debug, Default)]
pub struct TypedDatabase {
  exprs: Arena<TypedExpr>,
  errors: usize,
  /// Top-level statements in source order, keyed by name (`""` for expression statements).
  stmts: Vec<(String, TypedStmt)>,
  /// Index into `stmts` of each named definition, and of the last expression under `""`.
  defs: FxIndexMap<String, usize>,
  /// The expressions whose type was changed after they were made (a parameter's, learned
  /// from how its function uses it), in order, one entry per change.
  changed: Vec<TypedDatabaseIdx>,
  /// What each call calls, as written, where the checker followed it to the function that
  /// is (the call's `def`): a name, or an expression that gives the function.
  callees: FxIndexMap<TypedDatabaseIdx, TypedDatabaseIdx>,
  /// For each loop worked out element by element, its `where` clause and body as checked
  /// for each element it ran for, in order.
  worked_out: FxIndexMap<TypedDatabaseIdx, Vec<TypedDatabaseIdx>>,
  /// What's been worked out of each expression, by its index: whether it awaits, and
  /// whether it's pure (see [`Known`]).
  known: RefCell<Vec<Known>>,
  /// The HIR expression each expression was checked from, where there is one: where it's
  /// written, for debug info.
  sources: FxIndexMap<TypedDatabaseIdx, hir::DatabaseIdx>,
}

/// Answers about an expression that don't change once it's made, kept as working them out
/// looks through everything in it: an argument is part of each place the body it's given
/// to uses it, so walking from a call's result can meet it any number of times.
#[derive(Debug, Default, Clone, Copy)]
struct Known {
  awaits: Option<bool>,
  pure: Option<bool>,
  mistaken: Option<bool>,
}

impl TypedDatabase {
  pub fn alloc(&mut self, expr: TypedExpr) -> TypedDatabaseIdx {
    self.errors += usize::from(matches!(expr, TypedExpr::Error));
    self.exprs.alloc(expr)
  }

  /// How many of the expressions made so far are mistakes ([`TypedExpr::Error`]).
  pub(crate) fn errors(&self) -> usize {
    self.errors
  }

  pub fn expr(&self, idx: &TypedDatabaseIdx) -> &TypedExpr {
    &self.exprs[*idx]
  }

  /// Every expression, in the order they were made: the same one more than once when it was
  /// checked more than once.
  pub fn exprs(&self) -> impl Iterator<Item = &TypedExpr> {
    self.exprs.iter().map(|(_, expr)| expr)
  }

  /// The HIR expression `idx` was checked from, if it was checked from one.
  pub fn source(&self, idx: &TypedDatabaseIdx) -> Option<hir::DatabaseIdx> {
    self.sources.get(idx).copied()
  }

  /// Notes that `idx` was checked from `hir`, unless it was already noted from another.
  pub(crate) fn note_source(&mut self, idx: TypedDatabaseIdx, hir: hir::DatabaseIdx) {
    self.sources.entry(idx).or_insert(hir);
  }

  /// What `call` calls, as written, when its `def` is the function that was found to be.
  pub fn callee(&self, call: &TypedDatabaseIdx) -> Option<TypedDatabaseIdx> {
    self.callees.get(call).copied()
  }

  pub(crate) fn set_callee(&mut self, call: TypedDatabaseIdx, callee: TypedDatabaseIdx) {
    self.callees.insert(call, callee);
  }

  /// The steps of the loop `idx` (see `worked_out`), if it was worked out element by element.
  pub(crate) fn worked_out(&self, idx: &TypedDatabaseIdx) -> Option<&[TypedDatabaseIdx]> {
    self.worked_out.get(idx).map(Vec::as_slice)
  }

  pub(crate) fn set_worked_out(&mut self, idx: TypedDatabaseIdx, steps: Vec<TypedDatabaseIdx>) {
    self.worked_out.insert(idx, steps);
  }

  /// Whether `holds` for anything evaluated as a part of `idx`.
  fn any_part(&self, idx: &TypedDatabaseIdx, holds: impl Fn(&TypedDatabaseIdx) -> bool) -> bool {
    self.expr(idx).children().iter().any(&holds) || self.callee(idx).is_some_and(|c| holds(&c))
  }

  /// Whether evaluating `idx` pauses: it contains an `await` outside any function defined
  /// in it. A function whose body does is async.
  pub fn contains_await(&self, idx: &TypedDatabaseIdx) -> bool {
    self.known(
      idx,
      |known| &mut known.awaits,
      || match self.expr(idx) {
        TypedExpr::Await { .. } => true,
        _ => self.any_part(idx, |c| self.contains_await(c)),
      },
    )
  }

  /// Whether something in `idx`, or in a function made in it, couldn't be checked.
  pub fn contains_error(&self, idx: &TypedDatabaseIdx) -> bool {
    self.known(
      idx,
      |known| &mut known.mistaken,
      || match self.expr(idx) {
        TypedExpr::Error => true,
        TypedExpr::FunctionDef(f) => self.contains_error(&f.body),
        _ => self.any_part(idx, |c| self.contains_error(c)),
      },
    )
  }

  /// Whether `idx` is pure, as `work_out` says the first time it's asked (see
  /// [`crate::TyCheck::is_pure`]).
  pub(crate) fn is_pure(&self, idx: &TypedDatabaseIdx, work_out: impl FnOnce() -> bool) -> bool {
    self.known(idx, |known| &mut known.pure, work_out)
  }

  fn known(
    &self,
    idx: &TypedDatabaseIdx,
    answer: impl Fn(&mut Known) -> &mut Option<bool>,
    work_out: impl FnOnce() -> bool,
  ) -> bool {
    let at = u32::from(idx.into_raw()) as usize;
    if let Some(known) = self.known.borrow_mut().get_mut(at) {
      if let Some(known) = *answer(known) {
        return known;
      }
    }
    let found = work_out();
    let mut all = self.known.borrow_mut();
    if all.len() <= at {
      all.resize(self.exprs.len(), Known::default());
    }
    *answer(&mut all[at]) = Some(found);
    found
  }

  /// Calls `found` with each expression that gives `idx`'s value, whichever it turns out to
  /// be: for an `if`, each branch, for a block its last statement, and so on; and for a loop
  /// that gives nothing that's used, its body, whose values aren't either.
  pub fn values_of(&self, idx: &TypedDatabaseIdx, found: &mut impl FnMut(TypedDatabaseIdx)) {
    match self.expr(idx) {
      TypedExpr::Conditional {
        then_branch,
        else_branch,
        ..
      } => {
        self.values_of(then_branch, found);
        self.values_of(else_branch, found);
      }
      TypedExpr::Match { cases, .. } => cases.iter().for_each(|c| self.values_of(&c.body, found)),
      TypedExpr::Block { stmts, .. } => {
        if let Some(TypedStmt::Expr(last)) = stmts.last() {
          self.values_of(last, found);
        }
      }
      TypedExpr::Closing { body, .. }
      | TypedExpr::For {
        fold_acc: None,
        body,
        ..
      }
      | TypedExpr::While {
        state: None, body, ..
      } => self.values_of(body, found),
      _ => found(*idx),
    }
  }

  /// Whether evaluating `idx` may return early through a `?` (outside any function defined
  /// in it).
  pub fn contains_try(&self, idx: &TypedDatabaseIdx) -> bool {
    match self.expr(idx) {
      TypedExpr::Try {
        top_level: false, ..
      } => true,
      _ => self.any_part(idx, |c| self.contains_try(c)),
    }
  }

  /// Whether evaluating `idx` may `break` out of the loop whose body it is: a `break` in
  /// it, outside any loop or function defined in it.
  pub fn contains_break(&self, idx: &TypedDatabaseIdx) -> bool {
    match self.expr(idx) {
      TypedExpr::Break { .. } => true,
      TypedExpr::For { .. } | TypedExpr::While { .. } | TypedExpr::FunctionDef(_) => false,
      _ => self.any_part(idx, |c| self.contains_break(c)),
    }
  }

  pub fn expr_mut(&mut self, idx: &TypedDatabaseIdx) -> &mut TypedExpr {
    &mut self.exprs[*idx]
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

  /// Changes the type of an expression already in use to what `edit_fn` makes of it.
  pub fn edit_ty(&mut self, idx: &TypedDatabaseIdx, mut edit_fn: impl FnMut(Ty) -> Ty) {
    let expr = self.expr_mut(idx);
    let old = expr.ty();
    let ty = edit_fn(old.clone());
    if ty != old {
      expr.replace_ty(ty);
      self.changed.push(*idx);
    }
  }

  /// The changes [`TypedDatabase::edit_ty`] has made.
  pub fn changed(&self) -> &[TypedDatabaseIdx] {
    &self.changed
  }

  /// Where the next expression will be.
  pub fn next_expr(&self) -> u32 {
    self.exprs.len() as u32
  }
}
