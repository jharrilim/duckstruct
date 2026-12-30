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
    // Those in tuples, objects and enums' values first, by their place in them.
    let settled = self.settle_parts(leaves.clone(), span);
    if settled != leaves {
      let made: FxHashMap<_, _> = leaves.into_iter().zip(settled).collect();
      let with = |_: &mut Self, leaf| made.get(&leaf).copied().unwrap_or(leaf);
      let arms = arms.into_iter().map(|arm| self.arm_with(arm, &with));
      return arms.collect();
    }
    let (literals, others): (Vec<_>, Vec<_>) =
      leaves.into_iter().partition(|leaf| self.is_literal(leaf));
    // Whole and decimal ones are all decimals.
    let has = |t: NumTy| {
      literals
        .iter()
        .any(|l| self.ty_db.expr(&self.as_written(l)).ty().num_ty() == Some(t))
    };
    let decimals = has(NumTy::Int) && has(NumTy::Float);
    if literals.is_empty() || (others.is_empty() && !decimals) {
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
      number: match numbers.is_empty() && decimals {
        true => Some(NumTy::F64),
        false => one(numbers),
      },
      element: one(elements),
    };
    if meets.number.is_none() && meets.element.is_none() {
      return arms;
    }
    let settled = arms.iter().map(|arm| self.arm_as(*arm, &meets, span));
    settled.collect()
  }

  /// What `arm` may give, of the branches in it.
  pub(super) fn leaves_of(&self, arm: &TypedDatabaseIdx, into: &mut Vec<TypedDatabaseIdx>) {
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
    self.arm_with(arm, &|checker, leaf| checker.leaf_as(leaf, meets, span))
  }

  fn leaf_as(
    &mut self,
    leaf: TypedDatabaseIdx,
    meets: &Meets,
    span: TextRange,
  ) -> TypedDatabaseIdx {
    match self.ty_db.expr(&leaf) {
      TypedExpr::Array {
        vals: Some(vals), ..
      } if self.is_literal(&leaf) => {
        let Some(to) = meets.element else {
          return leaf;
        };
        let vals = vals.clone();
        let settled = vals.iter().map(|v| self.literal_as(*v, to, span));
        let settled: Vec<_> = settled.collect();
        match settled == vals {
          true => leaf,
          false => self.array_of_values(settled),
        }
      }
      _ => match meets.number {
        Some(to) if self.is_untyped_literal(&leaf) => self.literal_as(leaf, to, span),
        _ => leaf,
      },
    }
  }

  /// `arm` with each thing it may give made what `make` does of it.
  fn arm_with(
    &mut self,
    arm: TypedDatabaseIdx,
    make: &dyn Fn(&mut Self, TypedDatabaseIdx) -> TypedDatabaseIdx,
  ) -> TypedDatabaseIdx {
    let mut made = self.ty_db.expr(&arm).clone();
    match &mut made {
      TypedExpr::Block { stmts, ty } => {
        let Some(TypedStmt::Expr(last)) = stmts.last_mut() else {
          return make(self, arm);
        };
        let settled = self.arm_with(*last, make);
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
        let settled = [*then_branch, *else_branch].map(|arm| self.arm_with(arm, make));
        if settled == [*then_branch, *else_branch] {
          return arm;
        }
        [*then_branch, *else_branch] = settled;
        *ty = self.arms_ty(ty, &settled);
      }
      TypedExpr::Match { cases, ty, .. } => {
        let before: Vec<_> = cases.iter().map(|c| c.body).collect();
        let bodies = before.iter().map(|arm| self.arm_with(*arm, make));
        let settled: Vec<_> = bodies.collect();
        if settled == before {
          return arm;
        }
        for (case, body) in cases.iter_mut().zip(&settled) {
          case.body = *body;
        }
        *ty = self.arms_ty(ty, &settled);
      }
      _ => return make(self, arm),
    }
    let settled = self.ty_db.alloc(made);
    if let Some(hir) = self.ty_db.source(&arm) {
      self.ty_db.note_source(settled, hir);
    }
    settled
  }

  /// What `arms`, the settled branches of what gave a `ty`, give between them: where that isn't
  /// known, for one of them, it still isn't.
  fn arms_ty(&self, ty: &Ty, arms: &[TypedDatabaseIdx]) -> Ty {
    if matches!(ty, Ty::Generic) {
      return Ty::Generic;
    }
    let tys = arms.iter().map(|arm| self.ty_db.expr(arm).ty());
    tys.reduce(|a, b| a.union_of(&b)).unwrap_or(Ty::Never)
  }

  /// Whether some of `branches` aren't known, and the others are all numbers written without a type.
  pub(super) fn is_beside_literals(&self, branches: &[(TypedDatabaseIdx, bool)]) -> bool {
    let tys = branches.iter().map(|(b, _)| self.ty_db.expr(b).ty());
    let (unknown, known): (Vec<Ty>, Vec<Ty>) = tys.partition(|ty| matches!(ty, Ty::Generic));
    let is_literal = |ty: &Ty| ty.num_ty().is_some_and(|t| t.is_flexible());
    !unknown.is_empty() && !known.is_empty() && known.iter().all(is_literal)
  }

  /// Whether `branch` is a `?` on what's known to have failed, of a type that doesn't say what it would
  /// have given.
  fn only_fails(&self, branch: &TypedDatabaseIdx) -> bool {
    match self.ty_db.expr(branch) {
      TypedExpr::Try {
        expr,
        fails,
        ty: Ty::Generic,
        ..
      } => {
        let fails = |ty: &Ty| {
          let mut each = ty.each().iter();
          each.all(|ty| matches!(ty, Ty::Instance(name, ..) if **name == **fails))
        };
        // (`bad(why).await?` fails if what `bad` gives a task of does.)
        let tried = match self.ty_db.expr(expr) {
          TypedExpr::Await { expr, .. } => expr,
          _ => expr,
        };
        fails(&self.ty_db.expr(expr).ty()) || self.body_gives(tried).is_some_and(|ty| fails(&ty))
      }
      TypedExpr::Block { stmts, .. } => match stmts.last() {
        Some(TypedStmt::Expr(value)) => self.only_fails(value),
        _ => false,
      },
      _ => false,
    }
  }

  /// What the body of the function that `call` calls gives, for any call: less than it's declared to, for
  /// one that only gives errors (`f bad<T>(why: string): Result<T, string> = Result::Err(why)`).
  fn body_gives(&self, call: &TypedDatabaseIdx) -> Option<Ty> {
    let TypedExpr::FunctionCall { def, .. } = self.ty_db.expr(call) else {
      return None;
    };
    let mut def = *def;
    if let (TypedExpr::VariableRef { .. }, Some(Refers::To(to))) =
      (self.ty_db.expr(&def), self.refers.get(&def))
    {
      def = *to;
    }
    match self.ty_db.expr(&def) {
      TypedExpr::FunctionDef(FunctionDef { body, .. }) => Some(self.ty_db.expr(body).ty()),
      _ => None,
    }
  }

  /// What the branches of an `if` or a `match` give between them. Each is with whether it calls the
  /// function it's in where there's no guess yet for what that gives.
  ///
  /// Branches of different types make a union (`if c { 1 } else { "a" }` is `number | string`), and a
  /// branch whose type isn't known (a parameter) makes the result unknown: it may be anything, so
  /// taking the others' type would claim more than is known, and a type test on the result would be
  /// decided wrongly. (A function type with unknown parts still joins with another, through
  /// `union_of`.)
  pub(super) fn branches_ty(&mut self, branches: &[(TypedDatabaseIdx, bool)]) -> Ty {
    // In the body as it's checked for one call, a branch that's only the function again, given the
    // same types, adds nothing to what the others give.
    // Neither does one that can only fail (`Result::Err(why)?`): it never gives a value.
    let mut kept: Vec<_> = branches.to_vec();
    kept.retain(|(b, _)| !self.gives_what_its_function_does(b) && !self.only_fails(b));
    if kept.is_empty() {
      kept.extend(branches.last().copied());
    }
    // One that isn't known for calling the function it's in, with no guess yet for what that gives
    // (`if n == 0 { "done" } else { walk(n - 1) }`), is left out: so the function's body gives a
    // first guess, which it's then checked again with (see `infer_function`).
    let ty_of = |checker: &Self, branch: &TypedDatabaseIdx| checker.ty_db.expr(branch).ty();
    let says = |ty: &Ty| !matches!(ty, Ty::Generic | Ty::Error);
    if !self.keep_unguessed_branches && kept.iter().any(|(b, _)| says(&ty_of(self, b))) {
      let before = kept.len();
      kept.retain(|(b, called)| !(*called && matches!(ty_of(self, b), Ty::Generic)));
      self.left_out_branches += before - kept.len();
    }
    if kept.len() > 1 && kept.iter().any(|(b, _)| self.is_reported_mix(b)) {
      return Ty::Error;
    }
    let tys: Vec<Ty> = kept.iter().map(|(b, _)| ty_of(self, b)).collect();
    if tys.iter().any(|ty| matches!(ty, Ty::Generic)) {
      return Ty::Generic;
    }
    // (`s` or `s.add("a")`, a set of numbers or of strings too, is the latter.)
    let tys = tys.into_iter();
    tys
      .reduce(|a, b| held::the_wider(&a, &b).unwrap_or_else(|| a.union_of(&b)))
      .unwrap_or(Ty::Never)
  }

  /// `literal` before it was made any type.
  fn as_written(&self, literal: &TypedDatabaseIdx) -> TypedDatabaseIdx {
    let mut written = *literal;
    while let TypedExpr::Cast { expr, .. } = self.ty_db.expr(&written) {
      written = *expr;
    }
    written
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
    let written = self.as_written(&literal);
    let from = self.ty_db.expr(&written).ty().num_ty();
    match from.is_some_and(|from| to == NumTy::Any || to.takes(from)) {
      true => self.convert_number(written, to, span),
      false => literal,
    }
  }
}
