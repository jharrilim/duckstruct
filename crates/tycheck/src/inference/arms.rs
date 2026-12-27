//! The literals that the branches of an `if`, or the cases of a `match`, give: one type with
//! the numbers that the other branches give, as the elements of an array are.
//!
//! Two branches settle as they're joined. But a branch that's an `if` of its own (`else if`), and
//! the cases of a `match`, were joined before all of them were known: in `if a { 1 } else if b
//! { 2 } else { x }`, `x` an `i64`, the last two can be, and the first is with them. So the
//! literals are looked for in all of the branches, before any are joined.

use super::*;
use crate::typed_hir::NumTy;

/// What the literals among some branches are made: numbers of a type, or those in an array.
#[derive(Default)]
struct Meets {
  number: Option<NumTy>,
  element: Option<NumTy>,
}

impl TyCheck {
  /// `arms`, what the branches give, with the literals among them (and the arrays of those)
  /// made the type of the numbers beside them, if they've one.
  pub(super) fn settle_arms(
    &mut self,
    arms: Vec<TypedDatabaseIdx>,
    span: TextRange,
  ) -> Vec<TypedDatabaseIdx> {
    let mut leaves = Vec::new();
    arms.iter().for_each(|arm| self.leaves_of(arm, &mut leaves));
    let (literals, others): (Vec<_>, Vec<_>) =
      leaves.into_iter().partition(|leaf| self.is_literal(leaf));
    if literals.is_empty() || others.is_empty() {
      return arms;
    }
    let (mut numbers, mut elements) = (Vec::new(), Vec::new());
    for ty in others.iter().map(|leaf| self.ty_db.expr(leaf).ty()) {
      for member in ty.members() {
        match member {
          Ty::Number(..) => numbers.extend(member.num_ty()),
          Ty::Array(of) => elements.extend(of.element().num_ty()),
          _ => {}
        }
      }
    }
    // (Of more than one type, there's none that they'd be.)
    let one = |mut tys: Vec<NumTy>| {
      tys.dedup();
      (tys.len() == 1 && !tys[0].is_flexible()).then(|| tys[0])
    };
    let meets = Meets {
      number: one(numbers),
      element: one(elements),
    };
    if meets.number.is_none() && meets.element.is_none() {
      return arms;
    }
    let settled = arms.iter().map(|arm| self.arm_as(*arm, &meets, span));
    settled.collect()
  }

  /// What `arm` may give, of the branches in it.
  fn leaves_of(&self, arm: &TypedDatabaseIdx, into: &mut Vec<TypedDatabaseIdx>) {
    match self.ty_db.expr(arm) {
      TypedExpr::Block { stmts, .. } => match stmts.last() {
        Some(TypedStmt::Expr(last)) => self.leaves_of(last, into),
        _ => into.push(*arm),
      },
      TypedExpr::Conditional {
        then_branch,
        else_branch,
        ..
      } => {
        self.leaves_of(then_branch, into);
        self.leaves_of(else_branch, into);
      }
      TypedExpr::Match { cases, .. } => cases.iter().for_each(|c| self.leaves_of(&c.body, into)),
      _ => into.push(*arm),
    }
  }

  /// Whether `leaf` is a literal with no type written, or an array of those.
  fn is_literal(&self, leaf: &TypedDatabaseIdx) -> bool {
    match self.ty_db.expr(leaf) {
      TypedExpr::Array {
        vals: Some(vals), ..
      } => !vals.is_empty() && vals.iter().all(|v| self.is_untyped_literal(v)),
      _ => self.is_untyped_literal(leaf),
    }
  }

  /// `arm` with the literals it may give made what they meet.
  fn arm_as(&mut self, arm: TypedDatabaseIdx, meets: &Meets, span: TextRange) -> TypedDatabaseIdx {
    let mut made = self.ty_db.expr(&arm).clone();
    match &mut made {
      TypedExpr::Block { stmts, ty } => {
        let Some(TypedStmt::Expr(last)) = stmts.last_mut() else {
          return arm;
        };
        let settled = self.arm_as(*last, meets, span);
        if settled == *last {
          return arm;
        }
        *last = settled;
        *ty = self.ty_db.expr(&settled).ty();
      }
      TypedExpr::Conditional {
        then_branch,
        else_branch,
        ty,
        ..
      } => {
        let settled = [*then_branch, *else_branch].map(|arm| self.arm_as(arm, meets, span));
        if settled == [*then_branch, *else_branch] {
          return arm;
        }
        [*then_branch, *else_branch] = settled;
        *ty = self.arms_ty(&settled);
      }
      TypedExpr::Match { cases, ty, .. } => {
        let before: Vec<_> = cases.iter().map(|c| c.body).collect();
        let bodies = before.iter().map(|arm| self.arm_as(*arm, meets, span));
        let settled: Vec<_> = bodies.collect();
        if settled == before {
          return arm;
        }
        for (case, body) in cases.iter_mut().zip(&settled) {
          case.body = *body;
        }
        *ty = self.arms_ty(&settled);
      }
      TypedExpr::Array {
        vals: Some(vals), ..
      } if self.is_literal(&arm) => {
        let Some(to) = meets.element else {
          return arm;
        };
        let settled = vals.iter().map(|v| self.literal_as(*v, to, span));
        let settled: Vec<_> = settled.collect();
        return match settled == *vals {
          true => arm,
          false => self.array_of_values(settled),
        };
      }
      _ => {
        return match meets.number {
          Some(to) if self.is_untyped_literal(&arm) => self.literal_as(arm, to, span),
          _ => arm,
        };
      }
    }
    let settled = self.ty_db.alloc(made);
    if let Some(hir) = self.ty_db.source(&arm) {
      self.ty_db.note_source(settled, hir);
    }
    settled
  }

  /// What the branches give between them.
  pub(super) fn arms_ty(&self, arms: &[TypedDatabaseIdx]) -> Ty {
    let tys = arms.iter().map(|arm| self.ty_db.expr(arm).ty());
    tys.reduce(|a, b| a.union_of(&b)).unwrap_or(Ty::Never)
  }

  /// `literal`, whatever it was made, as a number of type `to`, if it can be one.
  fn literal_as(
    &mut self,
    literal: TypedDatabaseIdx,
    to: NumTy,
    span: TextRange,
  ) -> TypedDatabaseIdx {
    if self.ty_db.expr(&literal).ty().num_ty() == Some(to) {
      return literal;
    }
    let mut written = literal;
    while let TypedExpr::Cast { expr, .. } = self.ty_db.expr(&written) {
      written = *expr;
    }
    let from = self.ty_db.expr(&written).ty().num_ty();
    match from.is_some_and(|from| to == NumTy::Any || to.takes(from)) {
      true => self.convert_number(written, to, span),
      false => literal,
    }
  }
}
