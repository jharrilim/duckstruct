//! Numbers of different types don't mix in one value, as they don't in `a + b`: `[n, big]`, with `n`
//! an `i32` and `big` an `i64`, is an error, and so is `if c { n } else { big }`. Nothing holds
//! both as they are natively: an `f64`, which would, has 53 bits.
//!
//! It's the expression that puts them together that's reported. A value that's declared to be of
//! some types of number (a parameter's `Decimal | i64 | i32`) is one of them at a time, and
//! `number` is any: `let xs: [number] = [n, 0.5]` says that they're held as `f64`s.

use super::*;
use crate::typed_hir::NumTy;

impl TyCheck {
  /// `typed`, what `expr` was found to be, or an error if it puts numbers of types that don't mix in
  /// one value.
  pub(super) fn check_mix(
    &mut self,
    expr: &DatabaseIdx,
    typed: TypedDatabaseIdx,
  ) -> TypedDatabaseIdx {
    let made = match self.hir_db.get_expr(expr) {
      Expr::Array { .. } => "in one array",
      Expr::Map { .. } => "in one map",
      Expr::Binary {
        op: hir::BinaryOp::Add,
        ..
      } => "in one array",
      Expr::Conditional { .. } => "from the branches of one `if`",
      Expr::Match { .. } => "from the cases of one `match`",
      Expr::For { .. } | Expr::While { .. } => "from one loop",
      // (`Pair { a: n, b: big }`, whose fields are both a `T`.)
      Expr::StructLiteral { .. } => "for one type parameter",
      Expr::FunctionCall { .. } if self.is_tuple_struct_made(&typed) => "for one type parameter",
      _ => return typed,
    };
    if self.holds_any_number.contains(expr) {
      return typed;
    }
    let node = self.ty_db.expr(&typed);
    // (`x + y` is reported as itself.)
    if matches!(node, TypedExpr::Binary { .. }) && !matches!(&*node.ty_ref(), Ty::Array(_)) {
      return typed;
    }
    let Some((a, b)) = mixed(&[&node.ty_ref()]) else {
      return typed;
    };
    if self.is_picked_by_type(node) {
      return typed;
    }
    // One of its parts is of both already, by its declared type or as was reported there.
    let is_mixed = |part: &TypedDatabaseIdx| mixed(&[&self.ty_db.expr(part).ty()]).is_some();
    if node.children().iter().any(is_mixed) {
      return typed;
    }
    let span = self.hir_db.get_expr(expr).span();
    let name = |t: NumTy| crate::typed_hir::settled(t).name();
    // (An `f64` for `[n, 0.5]`, where nothing else holds both.)
    let to = match (a.is_float(), b.is_float()) {
      (true, false) => a,
      _ => b,
    };
    self.diagnostics.push(
      Diagnostic::error(
        "type::number_mismatch",
        format!("`{}` and `{}` don't mix", name(a), name(b)),
        span,
      )
      .with_primary_label(format!(
        "{} and {} {made}",
        crate::english::a(name(a)),
        crate::english::a(name(b))
      ))
      .with_help(format!(
        "convert with `as`, like `x as {}`, or declare it to hold a `number`, which is any, as an `f64`",
        name(to)
      )),
    );
    // What a loop's body gives says what its state is, whether or not that's a mistake: a literal it
    // starts from can still be another type (`|[0]| |all| all + ys`).
    match self.learning_loops {
      0 => {
        let error = self.ty_db.alloc(TypedExpr::Error);
        self.reported_mixes.insert(error);
        error
      }
      _ => typed,
    }
  }

  /// Whether `typed`, what a call gave, is a tuple struct it built: `Pair(n, big)`.
  fn is_tuple_struct_made(&self, typed: &TypedDatabaseIdx) -> bool {
    matches!(self.ty_db.expr(typed), TypedExpr::StructInstance { name, .. }
      if self.positional.contains_key(name.as_str()))
  }

  /// Whether one of the things that `arm`, a branch, may give has been reported by `check_mix`: then
  /// what's put together with it isn't another mistake.
  pub(super) fn is_reported_mix(&self, arm: &TypedDatabaseIdx) -> bool {
    let mut leaves = Vec::new();
    self.leaves_of(arm, &mut leaves);
    leaves.iter().any(|leaf| self.reported_mixes.contains(leaf))
  }

  /// Whether which branch of `node` runs goes by the type of a value that isn't known here (`if x is
  /// f64 { .. } else { .. }`, with `x` a parameter): each call says, and is checked with only that.
  fn is_picked_by_type(&self, node: &TypedExpr) -> bool {
    let is_unsaid = |e: &TypedDatabaseIdx| {
      let ty = self.ty_db.expr(e).ty();
      matches!(ty, Ty::Generic | Ty::Param(_)) || ty.num_ty() == Some(NumTy::Any)
    };
    match node {
      TypedExpr::Conditional { condition, .. } => {
        let mut parts = vec![*condition];
        while let Some(part) = parts.pop() {
          match self.ty_db.expr(&part) {
            TypedExpr::Is { subject, .. } if is_unsaid(subject) => return true,
            TypedExpr::Binary { lhs, rhs, .. } => parts.extend([*lhs, *rhs]),
            TypedExpr::Unary { expr, .. } => parts.push(*expr),
            _ => {}
          }
        }
        false
      }
      TypedExpr::Match { subject, cases, .. } => {
        is_unsaid(subject) && cases.iter().any(|c| !c.tests.is_empty())
      }
      _ => false,
    }
  }

  /// Notes that `value`, written where a `ty` is wanted, may hold numbers of more than one type if
  /// `ty` says so. Returns what was noted, for [`TyCheck::unwant`].
  pub(super) fn want_any_number(&mut self, value: &DatabaseIdx, ty: &Ty) -> Vec<DatabaseIdx> {
    let mut noted = Vec::new();
    if holds_any(ty) {
      self.note_any_number(value, &mut noted);
    }
    noted
  }

  /// Whether `callee` has the name of a tuple struct.
  fn names_tuple_struct(&self, callee: &DatabaseIdx) -> bool {
    match self.hir_db.get_expr(callee) {
      Expr::VariableRef { var, .. } => self.positional.contains_key(var),
      Expr::PathRef { path, .. } => self.positional.contains_key(&path.join("::")),
      _ => false,
    }
  }

  fn note_any_number(&mut self, value: &DatabaseIdx, noted: &mut Vec<DatabaseIdx>) {
    let hir_db = Rc::clone(&self.hir_db);
    let parts: Vec<DatabaseIdx> = match hir_db.get_expr(value) {
      Expr::Array { vals, .. } | Expr::Tuple { vals, .. } => vals.clone(),
      Expr::Map { entries, .. } => entries.iter().flat_map(|(k, v)| [*k, *v]).collect(),
      Expr::Object { fields, .. } | Expr::StructLiteral { fields, .. } => {
        fields.values().copied().collect()
      }
      Expr::FunctionCall { func, args, .. } if self.names_tuple_struct(func) => args.clone(),
      Expr::Binary {
        op: hir::BinaryOp::Add,
        lhs,
        rhs,
        ..
      } => vec![*lhs, *rhs],
      Expr::Conditional {
        then_branch,
        else_branch,
        ..
      } => vec![*then_branch, *else_branch],
      Expr::Match { cases, .. } => cases.iter().map(|c| c.body).collect(),
      Expr::For { body, .. } | Expr::While { body, .. } | Expr::Unsafe { body, .. } => vec![*body],
      Expr::Block { stmts, .. } => match stmts.last() {
        Some(Stmt::Expr(last)) => vec![*last],
        _ => return,
      },
      _ => return,
    };
    if self.holds_any_number.insert(*value) {
      noted.push(*value);
    }
    parts.iter().for_each(|p| self.note_any_number(p, noted));
  }
}

/// Whether `ty` may hold numbers of any type: a `number`, or a value of any type with a trait.
fn holds_any(ty: &Ty) -> bool {
  match ty {
    Ty::Number(t, _) => *t == NumTy::Any,
    Ty::Trait(_) => true,
    Ty::Array(of) => holds_any(&of.element()),
    Ty::Tuple(of) | Ty::Instance(_, of, _) => of.iter().any(holds_any),
    Ty::Object(Some(fields)) => fields.values().any(holds_any),
    Ty::Union(of) => of.iter().any(holds_any),
    Ty::Task(of) | Ty::Channel(of) => holds_any(of),
    Ty::Map(k, v) => holds_any(k) || holds_any(v),
    _ => false,
  }
}

/// Whether what a loop's body gives has numbers that don't mix, which its `state` doesn't.
pub(super) fn newly_mixed(gives: &Ty, state: &Ty) -> bool {
  mixed(&[gives]).is_some() && mixed(&[state]).is_none()
}

/// `ty`, an array (or a tuple or an object with some in it) that mixes numbers, without those in it
/// that are as in `settled`, what the literals beside the others were taken for. `None` if it still
/// mixes them.
pub(super) fn but_for(ty: &Ty, settled: &Ty) -> Option<Ty> {
  fn without(ty: &Ty, settled: &Ty) -> Ty {
    match (ty, settled) {
      (Ty::Array(of), Ty::Array(own)) => {
        let (of, own) = (of.element(), own.element());
        let own = own.members();
        let others = of.members().into_iter();
        let others: Vec<Ty> = others
          .filter(|t| !own.iter().any(|o| o.deconst() == t.deconst()))
          .collect();
        match others.is_empty() {
          true => ty.clone(),
          false => Ty::array_of(Ty::union(others)),
        }
      }
      (Ty::Tuple(of), Ty::Tuple(own)) if of.len() == own.len() => {
        Ty::Tuple(of.iter().zip(own).map(|(t, o)| without(t, o)).collect())
      }
      (Ty::Object(Some(of)), Ty::Object(Some(own))) => Ty::Object(Some(
        of.iter()
          .map(|(name, t)| {
            let t = own.get(name).map_or_else(|| t.clone(), |o| without(t, o));
            (name.clone(), t)
          })
          .collect(),
      )),
      _ => ty.clone(),
    }
  }
  Some(without(ty, settled)).filter(|ty| mixed(&[ty]).is_none())
}

/// Whether a value that's an `a` or a `b` may have numbers that don't mix in one place.
pub(crate) fn mixes_numbers(a: &Ty, b: &Ty) -> bool {
  mixed(&[a, b]).is_some()
}

/// Two types of number that don't mix which a value of any of `tys` may have in one place: itself,
/// or an element, a tuple's position, an object's field.
pub(super) fn mixed(tys: &[&Ty]) -> Option<(NumTy, NumTy)> {
  let mut each: Vec<&Ty> = Vec::new();
  for ty in tys {
    match ty {
      Ty::Union(of) => each.extend(of.iter()),
      ty => each.push(ty),
    }
  }
  let mut numbers: Vec<NumTy> = Vec::new();
  let mut elements: Vec<&Ty> = Vec::new();
  let mut looked: Vec<bool> = vec![false; each.len()];
  for (i, ty) in each.iter().enumerate() {
    match ty {
      Ty::Number(t, _) if !numbers.contains(t) => numbers.push(*t),
      Ty::Array(ArrayTy::Of(of)) => elements.push(of),
      Ty::Array(ArrayTy::Elements(of)) => elements.extend(of.iter()),
      Ty::Tuple(_) | Ty::Object(Some(_)) | Ty::Instance(..) | Ty::Map(..) | Ty::Task(_)
        if !looked[i] =>
      {
        // Those of the same shape, place by place.
        let like: Vec<usize> = (i..each.len()).filter(|j| is_like(ty, each[*j])).collect();
        like.iter().for_each(|j| looked[*j] = true);
        let parts: Vec<Vec<&Ty>> = like.iter().map(|j| parts_of(each[*j])).collect();
        for place in 0..parts[0].len() {
          let there: Vec<&Ty> = parts.iter().map(|p| p[place]).collect();
          if let Some(found) = mixed(&there) {
            return Some(found);
          }
        }
      }
      _ => {}
    }
  }
  for (i, a) in numbers.iter().enumerate() {
    if let Some(b) = numbers[i + 1..].iter().find(|b| a.meet(**b).is_none()) {
      return Some((*a, *b));
    }
  }
  match elements.is_empty() {
    true => None,
    false => mixed(&elements),
  }
}

/// Whether two types have the same places in them.
fn is_like(a: &Ty, b: &Ty) -> bool {
  match (a, b) {
    (Ty::Tuple(a), Ty::Tuple(b)) => a.len() == b.len(),
    (Ty::Object(Some(a)), Ty::Object(Some(b))) => {
      a.len() == b.len() && a.keys().all(|k| b.contains_key(k))
    }
    (Ty::Instance(a, xs, _), Ty::Instance(b, ys, _)) => a == b && xs.len() == ys.len(),
    (Ty::Map(..), Ty::Map(..)) | (Ty::Task(_), Ty::Task(_)) => true,
    _ => false,
  }
}

/// What's in each place of a type, in the same order for all that are alike.
fn parts_of(ty: &Ty) -> Vec<&Ty> {
  match ty {
    Ty::Tuple(of) | Ty::Instance(_, of, _) => of.iter().collect(),
    Ty::Object(Some(fields)) => {
      let mut named: Vec<_> = fields.iter().collect();
      named.sort_by_key(|(name, _)| *name);
      named.into_iter().map(|(_, ty)| ty).collect()
    }
    Ty::Map(k, v) => vec![k, v],
    Ty::Task(of) => vec![of],
    _ => Vec::new(),
  }
}
