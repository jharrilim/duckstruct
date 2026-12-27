//! Literals beside numbers whose type the checker didn't see.
//!
//! A number written with no type takes the type of what it meets (docs/design/numeric-types.md).
//! The checker makes it that type where it sees it. A function whose parameters' types aren't
//! written is lowered once for each kind of its arguments, though, from a body checked without
//! them: in `f(x) = [1, x]`, the `1` is a `number` there. Here it's made what `x` turned out to
//! be, as in JavaScript, where the body is checked again for each call.

use tycheck::typed_db::TypedDatabaseIdx;
use tycheck::typed_hir::{BinaryOp, Num, Ty, TypedExpr, TypedStmt};

use super::super::{BlockId, FunctionBuilder, Kind, Op, Var};
use super::{Lowerer, Scope};
use crate::llvm::Shape;

impl Lowerer<'_, '_> {
  /// Whether `expr` is a number written with no type, or an array of only those, written here.
  pub(super) fn is_untyped(&self, expr: &TypedDatabaseIdx) -> bool {
    let tycheck = self.generator.tycheck();
    let db = &tycheck.ty_db;
    match db.expr(expr) {
      TypedExpr::Block { stmts, .. } => {
        matches!(stmts.last(), Some(TypedStmt::Expr(last)) if self.is_untyped(last))
      }
      TypedExpr::Array {
        vals: Some(vals), ..
      } => !vals.is_empty() && vals.iter().all(|v| self.is_untyped(v)),
      TypedExpr::Binary {
        op: BinaryOp::Add,
        lhs,
        rhs,
        ty: Ty::Array(_),
      } => self.is_untyped(lhs) && self.is_untyped(rhs),
      other => match other.ty() {
        Ty::Array(tycheck::typed_hir::ArrayTy::Elements(tys)) => {
          !tys.is_empty() && tys.iter().all(Ty::is_untyped_number)
        }
        _ => tycheck.is_untyped_literal(expr),
      },
    }
  }

  /// Whether all that `expr`, a branch of an `if` or a case of a `match`, gives is that, through
  /// any more of those in it.
  fn is_untyped_arm(&self, expr: &TypedDatabaseIdx) -> bool {
    match self.generator.tycheck().ty_db.expr(expr) {
      TypedExpr::Block { stmts, .. } => {
        matches!(stmts.last(), Some(TypedStmt::Expr(last)) if self.is_untyped_arm(last))
      }
      TypedExpr::Conditional {
        then_branch,
        else_branch,
        ..
      } => self.is_untyped_arm(then_branch) && self.is_untyped_arm(else_branch),
      TypedExpr::Match { cases, .. } => cases.iter().all(|c| self.is_untyped_arm(&c.body)),
      _ => self.is_untyped(expr),
    }
  }

  /// The kind each of `parts`, which come together (an array's elements, what the branches of
  /// an `if` give), is to be made if it's a literal: that of the numbers beside it, or of the
  /// arrays of them, if they're all of one, which holds it exactly.
  pub(super) fn literals_meet(
    &self,
    b: &FunctionBuilder,
    parts: &[(TypedDatabaseIdx, Var)],
  ) -> Vec<Option<Kind>> {
    self.untyped_meet(b, parts, &[], |e| self.is_untyped(e))
  }

  /// [`Lowerer::literals_meet`], for the branches of an `if` or the cases of a `match`.
  pub(super) fn arms_meet(
    &self,
    b: &FunctionBuilder,
    arms: &[(TypedDatabaseIdx, Var)],
  ) -> Vec<Option<Kind>> {
    self.untyped_meet(b, arms, &[], |e| self.is_untyped_arm(e))
  }

  fn untyped_meet(
    &self,
    b: &FunctionBuilder,
    parts: &[(TypedDatabaseIdx, Var)],
    others: &[Kind],
    is_untyped: impl Fn(&TypedDatabaseIdx) -> bool,
  ) -> Vec<Option<Kind>> {
    let first = parts.first().map(|(_, v)| b.kind(*v));
    if others.is_empty() && parts.iter().all(|(_, v)| Some(b.kind(*v)) == first) {
      return vec![None; parts.len()];
    }
    let untyped: Vec<bool> = parts.iter().map(|(e, _)| is_untyped(e)).collect();
    let mut beside: Vec<Kind> = others.to_vec();
    for ((_, v), untyped) in parts.iter().zip(&untyped) {
      if !untyped && !self.nevers.contains(v) {
        beside.extend(self.generator.members(b.kind(*v)));
      }
    }
    let target = |own: Kind| {
      let mut met = beside.iter().filter(|k| match (own, **k) {
        (Kind::Array(_), Kind::Array(id)) => self.generator.array_elem(id).is_some(),
        _ => own.is_number() && k.is_number(),
      });
      let first = *met.next()?;
      met.all(|k| *k == first).then_some(first)
    };
    let parts = parts.iter().zip(untyped);
    parts
      .map(|((_, v), untyped)| {
        let to = untyped.then(|| target(b.kind(*v))).flatten()?;
        (to != b.kind(*v) && self.is_written_as(b, *v, to)).then_some(to)
      })
      .collect()
  }

  /// Whether `v`, a literal or an array of them, or what branches give that are, can be made one
  /// of kind `to`.
  pub(super) fn is_written_as(&self, b: &FunctionBuilder, v: Var, to: Kind) -> bool {
    if let Some(given) = b.given_for(v) {
      return !given.is_empty() && given.iter().all(|(_, v)| self.is_written_as(b, *v, to));
    }
    match to {
      Kind::Array(arr) => {
        let mut elems = Vec::new();
        let elem = self.generator.array_elem(arr);
        Self::constants_of(b, v, &mut elems).is_some()
          && elem.is_some_and(|to| elems.iter().all(|v| self.is_written_as(b, *v, to)))
      }
      _ => Self::literal_as(b, v, to).is_some(),
    }
  }

  /// `v` as one of kind `to`: see [`Lowerer::is_written_as`].
  pub(super) fn written_as(&self, b: &mut FunctionBuilder, v: Var, to: Kind) -> Option<Var> {
    // (Nothing else has what branches gave a moment ago: that's made one, where they give it.)
    if let Some(given) = b.given_for(v) {
      let here = b.current();
      for (end, given) in given {
        let mut term = b.reopen(end);
        let made = self.written_as(b, given, to);
        for target in term.targets_mut() {
          for arg in target.args.iter_mut().filter(|arg| **arg == given) {
            *arg = made.unwrap_or(given);
          }
        }
        b.terminate(term);
      }
      b.set_kind(v, to);
      b.switch_to(here);
      return Some(v);
    }
    match to {
      Kind::Array(arr) => {
        let elem = self.generator.array_elem(arr)?;
        let mut elems = Vec::new();
        Self::constants_of(b, v, &mut elems)?;
        let elems = elems.into_iter().map(|v| self.written_as(b, v, elem));
        let elems = elems.collect::<Option<Vec<_>>>()?;
        Some(b.emit(to, Op::MakeArray { arr, elems }))
      }
      _ => {
        let op = Self::literal_as(b, v, to)?;
        Some(b.emit(to, op))
      }
    }
  }

  /// The literal `v` as a number of kind `to`, if it can be one: the nearest there is, for a
  /// decimal that's to be a float (`0.1`, an `f32`).
  pub(super) fn literal_as(b: &FunctionBuilder, v: Var, to: Kind) -> Option<Op> {
    let decimal = match b.defined_by(v)? {
      Op::NumConst(n @ Num::Float(_)) => *n,
      Op::Number(f) if f.fract() != 0.0 => Num::Float(*f),
      _ => return Self::constant_as(b, v, to),
    };
    let t = to.num_ty().filter(|t| t.is_float())?;
    Some(Self::number_op(to, decimal.fit(t)?))
  }

  /// `v`, which the block `end` gives, made `to` there if that's given.
  pub(super) fn literal_at(
    &self,
    b: &mut FunctionBuilder,
    end: BlockId,
    v: Var,
    to: Option<Kind>,
  ) -> Var {
    let Some(to) = to else {
      return v;
    };
    let here = b.current();
    b.switch_to(end);
    let made = self.written_as(b, v, to).unwrap_or(v);
    b.switch_to(here);
    made
  }

  /// `parts`, with the literals among them made what they meet.
  pub(super) fn settle_together(
    &self,
    b: &mut FunctionBuilder,
    exprs: &[TypedDatabaseIdx],
    vars: Vec<Var>,
  ) -> Vec<Var> {
    let parts: Vec<_> = exprs.iter().copied().zip(vars).collect();
    let kinds = self.literals_meet(b, &parts);
    let settled = parts.into_iter().zip(kinds).map(|((_, v), to)| {
      let made = to.and_then(|to| self.written_as(b, v, to));
      made.unwrap_or(v)
    });
    settled.collect()
  }

  /// Whether `expr` is an array written here with a literal in it beside something else (`[0,
  /// "a"]`).
  pub(super) fn is_part_untyped(&self, expr: &TypedDatabaseIdx) -> bool {
    match self.generator.tycheck().ty_db.expr(expr) {
      TypedExpr::Array {
        vals: Some(vals), ..
      } => vals.iter().any(|v| self.is_untyped(v)) && !vals.iter().all(|v| self.is_untyped(v)),
      _ => false,
    }
  }

  /// The two `sides` of a `+` of arrays, of which one [`Lowerer::is_part_untyped`]: the literals
  /// in it are made what the other side's elements are.
  pub(super) fn part_untyped_sides(
    &mut self,
    b: &mut FunctionBuilder,
    sides: [&TypedDatabaseIdx; 2],
    scope: &Scope,
  ) -> Result<[Var; 2], String> {
    // An array's elements as they are, before they're one's; and anything else whole.
    let mut lowered = Vec::with_capacity(2);
    for side in sides {
      let vals = match self.generator.tycheck().ty_db.expr(side) {
        TypedExpr::Array {
          vals: Some(vals), ..
        } => vals.as_slice(),
        _ => &[],
      };
      let mut parts = Vec::with_capacity(vals.len());
      for v in vals {
        parts.push((*v, self.expr(b, v, scope)?));
      }
      let whole = match parts.is_empty() {
        true => Some(self.expr(b, side, scope)?),
        false => None,
      };
      lowered.push((parts, whole));
    }
    let mut given: Vec<Vec<Kind>> = Vec::with_capacity(2);
    for (parts, whole) in &lowered {
      let typed = parts.iter().filter(|(e, _)| !self.is_untyped(e));
      let mut kinds: Vec<Kind> = typed.map(|(_, v)| b.kind(*v)).collect();
      if let Some(Kind::Array(arr)) = whole.map(|v| b.kind(v)) {
        kinds.extend(self.generator.array_elem(arr));
      }
      let members = kinds.into_iter().flat_map(|k| self.generator.members(k));
      given.push(members.collect());
    }
    let mut made = Vec::with_capacity(2);
    for ((parts, whole), others) in lowered.into_iter().zip(given.iter().rev()) {
      made.push(match whole {
        Some(whole) => whole,
        None => {
          let kinds = self.untyped_meet(b, &parts, others, |e| self.is_untyped(e));
          let parts = parts.into_iter().zip(kinds).map(|((_, v), to)| {
            let made = to.and_then(|to| self.written_as(b, v, to));
            made.unwrap_or(v)
          });
          let elems = parts.collect();
          self.make_array(b, elems)?
        }
      });
    }
    Ok([made[0], made[1]])
  }

  /// Whether `init`, what a loop starts from, may hold numbers that the body puts others with, which
  /// its type doesn't say.
  pub(super) fn may_be_numbers(&self, init: &TypedDatabaseIdx) -> bool {
    fn may(ty: &Ty) -> bool {
      match ty {
        Ty::Array(of) => may(&of.element()),
        Ty::Tuple(of) => of.iter().any(may),
        Ty::Object(Some(fields)) => fields.values().any(may),
        Ty::Instance(_, args, _) => args.iter().any(may),
        ty => matches!(ty, Ty::Number(..) | Ty::Generic | Ty::Param(_)),
      }
    }
    let ty = self.generator.tycheck().ty_db.expr(init).ty();
    !matches!(ty, Ty::Number(..)) && may(&ty)
  }

  /// Whether they're arrays of two kinds of number, or of things with those in the same place.
  pub(super) fn are_arrays_of_other_numbers(&self, a: Kind, b: Kind) -> bool {
    matches!((a, b), (Kind::Array(_), Kind::Array(_)))
      && a != b
      && self.with_both_numbers(a, b).is_some()
  }

  /// Whether a loop's state of kind `started`, which isn't a number, can't hold the numbers in
  /// what its body gives, of kind `given`, as they are.
  pub(super) fn is_too_narrow(&self, started: Kind, given: Kind) -> bool {
    !started.is_number()
      && self
        .with_both_numbers(started, given)
        .is_some_and(|both| both != started)
  }

  /// Whether `kind` is what `ty`, the type of a loop's state, says, where all that its `body` gives
  /// is known: a number of another kind in it is then made that one.
  pub(super) fn is_said(&self, ty: &Ty, kind: Kind, body: &TypedDatabaseIdx) -> bool {
    let gives = self.generator.tycheck().ty_db.expr(body).ty();
    !gives.has_unknown() && self.generator.kind_from_ty(ty) == Some(kind)
  }

  /// The kind that's `a` and `b`, which are one but for the types of their numbers, with any
  /// number where those differ.
  fn with_both_numbers(&self, a: Kind, b: Kind) -> Option<Kind> {
    match (a, b) {
      _ if a == b => Some(a),
      (a, b) if a.is_number() && b.is_number() => Some(Kind::Number),
      (Kind::Array(x), Kind::Array(y)) => {
        let (x, y) = (self.generator.array_elem(x)?, self.generator.array_elem(y)?);
        let elem = self.with_both_numbers(x, y)?;
        Some(Kind::Array(self.generator.intern_array(Some(elem))))
      }
      (Kind::Object(x), Kind::Object(y)) => {
        let (x, y) = (self.generator.shape(x), self.generator.shape(y));
        let names = |s: &Shape| -> Vec<String> { s.fields.iter().map(|f| f.0.clone()).collect() };
        if x.name != y.name || names(&x) != names(&y) {
          return None;
        }
        let fields = x.fields.into_iter().zip(y.fields);
        let fields = fields.map(|((name, a), (_, b))| Some((name, self.with_both_numbers(a, b)?)));
        let shape = Shape {
          name: x.name,
          fields: fields.collect::<Option<_>>()?,
        };
        Some(Kind::Object(self.generator.intern_shape(shape)))
      }
      // (Tuples of either's, put in one array.)
      (Kind::Union(_), one) | (one, Kind::Union(_)) => {
        let mut members = self
          .generator
          .members(if one == a { b } else { a })
          .into_iter();
        members.try_fold(one, |both, member| self.with_both_numbers(both, member))
      }
      _ => None,
    }
  }

  /// `v`, an array of numbers a loop starts from, as one of kind `to`.
  pub(super) fn numbers_as(
    &mut self,
    b: &mut FunctionBuilder,
    v: Var,
    to: Kind,
  ) -> Result<Var, String> {
    match self.are_arrays_of_other_numbers(b.kind(v), to) && self.is_written_as(b, v, to) {
      true => Ok(self.written_as(b, v, to).unwrap_or(v)),
      false => self.coerce(b, v, to),
    }
  }

  /// What a loop should start from, whose body gives the numbers in it (of kind `started`) as
  /// ones of another kind (`given`): something that holds both. Where it starts from a literal
  /// (in `init`), that's one of what the body has in its place, or puts beside it in an array,
  /// which it's joined to since `met`.
  pub(super) fn holds_both(
    &self,
    b: &FunctionBuilder,
    started: Kind,
    given: Kind,
    init: Option<(TypedDatabaseIdx, Var)>,
    met: usize,
  ) -> Kind {
    let both = self
      .with_both_numbers(started, given)
      .unwrap_or_else(|| self.generator.join_or_union(started, given));
    let settled = init.and_then(|init| self.settled_start(b, started, given, init, met));
    settled.unwrap_or(both)
  }

  /// [`Lowerer::holds_both`], if some literal in `init` settles it.
  fn settled_start(
    &self,
    b: &FunctionBuilder,
    started: Kind,
    given: Kind,
    (expr, v): (TypedDatabaseIdx, Var),
    met: usize,
  ) -> Option<Kind> {
    // The one kind of all but what it started as, if there is one.
    let other_than = |own: Kind, kinds: Vec<Kind>| {
      let mut others = kinds.into_iter().filter(|k| *k != own);
      let first = others.next()?;
      others.all(|k| k == first).then_some(first)
    };
    let untyped = self.is_untyped(&expr);
    match started {
      _ if started == given => Some(started),
      own if own.is_number() => {
        let settles = untyped && given.is_number() && self.is_written_as(b, v, given);
        settles.then_some(given)
      }
      Kind::Array(own) => {
        let Kind::Array(of) = given else {
          return None;
        };
        let (own, of) = (
          self.generator.array_elem(own)?,
          self.generator.array_elem(of)?,
        );
        let array_of = |elem| Kind::Array(self.generator.intern_array(Some(elem)));
        if own.is_number() {
          let joined = self.joined_numbers[met.min(self.joined_numbers.len())..].iter();
          let others = joined.filter_map(|(a, c)| match (*a == own, *c == own) {
            (true, _) => Some(*c),
            (_, true) => Some(*a),
            _ => None,
          });
          let kind = array_of(other_than(own, others.collect())?);
          return (untyped && self.is_written_as(b, v, kind)).then_some(kind);
        }
        let other = other_than(own, self.generator.members(of))?;
        let exprs = match self.generator.tycheck().ty_db.expr(&expr) {
          TypedExpr::Array { vals, .. } => vals.clone()?,
          _ => return None,
        };
        let Some(Op::MakeArray { elems, .. }) = b.defined_by(v) else {
          return None;
        };
        if exprs.is_empty() || exprs.len() != elems.len() {
          return None;
        }
        let parts = exprs.into_iter().zip(elems.iter().copied());
        let mut kinds = parts.map(|init| self.settled_start(b, own, other, init, met));
        let first = kinds.next()??;
        kinds.all(|k| k == Some(first)).then(|| array_of(first))
      }
      Kind::Object(own) => {
        let Kind::Object(of) = given else {
          return None;
        };
        let (own, of) = (self.generator.shape(own), self.generator.shape(of));
        let Some(Op::MakeObject { fields: made, .. }) = b.defined_by(v) else {
          return None;
        };
        if own.name != of.name || own.fields.len() != of.fields.len() {
          return None;
        }
        let written = |name: &str| match self.generator.tycheck().ty_db.expr(&expr) {
          TypedExpr::Tuple { vals, .. } => vals.get(name.parse::<usize>().ok()?).copied(),
          TypedExpr::Object { fields, .. } | TypedExpr::StructInstance { fields, .. } => {
            fields.get(name).copied()
          }
          _ => None,
        };
        let mut fields = Vec::with_capacity(own.fields.len());
        for (((name, own), (other_name, of)), made) in own.fields.iter().zip(&of.fields).zip(made) {
          if name != other_name {
            return None;
          }
          let settled = written(name)
            .and_then(|written| self.settled_start(b, *own, *of, (written, *made), met));
          let kind = settled.or_else(|| self.with_both_numbers(*own, *of))?;
          fields.push((name.clone(), kind));
        }
        let shape = Shape {
          name: own.name,
          fields,
        };
        Some(Kind::Object(self.generator.intern_shape(shape)))
      }
      _ => None,
    }
  }

  /// The elements of an array that's written here, or of some put together.
  fn constants_of(b: &FunctionBuilder, array: Var, into: &mut Vec<Var>) -> Option<()> {
    match b.defined_by(array)? {
      Op::MakeArray { elems, .. } => into.extend(elems),
      Op::ArrayJoin(x, y) => {
        Self::constants_of(b, *x, into)?;
        Self::constants_of(b, *y, into)?;
      }
      _ => return None,
    }
    Some(())
  }
}
