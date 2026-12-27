use super::*;
use crate::typed_hir::{Num, NumTy};
use crate::vectors::{is_vector_method, mask_of, vector_name, vector_of, vector_type};

/// What the `...base` of an object gives it.
enum BaseFields {
  Known(Vec<String>),
  /// Its type isn't known yet.
  Unknown,
  /// Nothing: a mistake, which was reported.
  None,
}

impl TyCheck {
  /// Infer `expr` where its value is used (an argument, a field, an element, a `let`'s
  /// value): something like `print(...)`, which gives no value, is an error there.
  pub(super) fn infer_value(
    &mut self,
    scope: &mut Scope,
    expr: &DatabaseIdx,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let span = self.hir_db.get_expr(expr).span();
    let typed = self.infer_expr(scope, expr, module_map);
    if matches!(*self.ty_db.expr(&typed).ty_ref(), Ty::Void) {
      self.push_no_value(span);
    }
    typed
  }

  /// `(a, b)`: each element's type, with what's known of its value.
  pub(super) fn infer_tuple(
    &mut self,
    scope: &mut Scope,
    vals: &[DatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let (vals, tys): (Vec<TypedDatabaseIdx>, Vec<Ty>) = vals
      .iter()
      .map(|val| {
        let val = self.infer_value(scope, val, module_map);
        let ty = self.ty_db.expr(&val).ty();
        (val, ty)
      })
      .unzip();
    self.ty_db.alloc(TypedExpr::Tuple {
      vals,
      ty: Ty::Tuple(tys),
    })
  }

  pub(super) fn infer_object(
    &mut self,
    scope: &mut Scope,
    base: Option<&DatabaseIdx>,
    fields: &FxIndexMap<String, DatabaseIdx>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let mut tys: FxIndexMap<String, Ty> = FxIndexMap::default();
    let mut typed_fields: FxIndexMap<String, TypedDatabaseIdx> = FxIndexMap::default();
    // What its base has, but for those that are replaced, each as if it were written `field: base.field`.
    let mut open = None;
    let mut is_known = true;
    if let Some(base) = base {
      let typed = self.infer_expr(scope, base, module_map);
      let span = self.hir_db.get_expr(base).span();
      match self.fields_of_base(scope, typed, span, module_map) {
        BaseFields::Known(names) => {
          // An object may have more than its type says, all of which this has too.
          let is_exact = self.has_no_more(scope, &typed);
          if !is_exact {
            open = Some(typed);
          }
          for field in names.into_iter().filter(|n| !fields.contains_key(n)) {
            let object = self.infer_expr(scope, base, module_map);
            let read = self.field_access(scope, object, &field, span, None, module_map);
            tys.insert(field.clone(), self.ty_db.expr(&read).ty());
            if is_exact {
              typed_fields.insert(field, read);
            }
          }
        }
        BaseFields::Unknown => {
          open = Some(typed);
          is_known = false;
        }
        BaseFields::None => return self.ty_db.alloc(TypedExpr::Error),
      }
    }

    for (field, expr) in fields.iter() {
      let expr = self.infer_value(scope, expr, module_map);
      let ty = self.ty_db.expr(&expr).ty();

      tys.insert(field.clone(), ty);
      typed_fields.insert(field.clone(), expr);
    }
    if let Some(base) = open {
      return self.ty_db.alloc(TypedExpr::OpenObject {
        base,
        fields: typed_fields,
        ty: if is_known {
          Ty::Object(Some(tys))
        } else {
          Ty::Generic
        },
      });
    }
    self.ty_db.alloc(TypedExpr::Object {
      fields: typed_fields,
      ty: Ty::Object(Some(tys)),
    })
  }

  /// The fields that `base` gives an object, in `{ ...base }`. Reports it if it can't give any.
  fn fields_of_base(
    &mut self,
    scope: &Scope,
    base: TypedDatabaseIdx,
    span: TextRange,
    module_map: Option<&ModuleMap<'_>>,
  ) -> BaseFields {
    let ty = self.ty_db.expr(&base).ty();
    let known = match &ty {
      Ty::Error => return BaseFields::None,
      // Not known here: it's worked out at each call.
      Ty::Generic => return BaseFields::Unknown,
      Ty::Object(_) if self.is_learned_object(scope, &base) => return BaseFields::Unknown,
      Ty::Instance(name, ..) => {
        if let Some(module) = self.opaque_elsewhere(name) {
          self.push_opaque(name, &module, span, false);
          return BaseFields::None;
        }
        self.field_names(&ty, module_map)
      }
      // One of several, which can only be told apart as the program runs: the same fields, then.
      Ty::Union(members) => {
        let mut each = members.iter().map(|m| {
          let is_open =
            !matches!(m, Ty::Instance(name, ..) if self.opaque_elsewhere(name).is_some());
          self.field_names(m, module_map).filter(|_| is_open)
        });
        let first = each.next().flatten();
        let same = |a: &[String], b: Option<Vec<String>>| {
          b.is_some_and(|b| b.len() == a.len() && b.iter().all(|n| a.contains(n)))
        };
        first.filter(|first| each.all(|m| same(first, m)))
      }
      _ => self.field_names(&ty, module_map),
    };
    if let Some(names) = known {
      return BaseFields::Known(names);
    }
    let (title, label, help) = match &ty {
      Ty::Union(members)
        if members
          .iter()
          .any(|m| self.field_names(m, module_map).is_some()) =>
      {
        (
          "this may not have the same fields each time".to_string(),
          format!("it's `{}`", ty.written()),
          Some("find which it is first, with `is` or a `match`, or give each the same fields"),
        )
      }
      Ty::Object(_) => (
        "the fields of this object aren't known".to_string(),
        "it may be one of several objects".to_string(),
        Some("give them a type that says what each has: a struct, or `{ x: number }`"),
      ),
      _ => (
        "only an object or a struct has fields to give".to_string(),
        format!("this is {}", crate::english::a(ty.written())),
        matches!(ty, Ty::Map(..)).then_some("`set` gives a map with another value"),
      ),
    };
    let mut d = Diagnostic::error("type::mismatch", title, span).with_primary_label(label);
    if let Some(help) = help {
      d = d.with_help(help.to_string());
    }
    self.diagnostics.push(d);
    BaseFields::None
  }

  /// Whether `idx` has just the fields its type says. A struct does, and an object that's written out;
  /// one that's given for a `{ x: number }` may have others.
  fn has_no_more(&self, scope: &Scope, idx: &TypedDatabaseIdx) -> bool {
    let of_struct = |ty: &Ty| matches!(ty, Ty::Instance(..));
    let is_struct = match &*self.ty_db.expr(idx).ty_ref() {
      Ty::Union(members) => members.iter().all(of_struct),
      ty => of_struct(ty),
    };
    is_struct || self.is_literal_object(scope, idx)
  }

  /// The names of the fields that a value of type `ty` has, if it's an object or a struct.
  fn field_names(&self, ty: &Ty, module_map: Option<&ModuleMap<'_>>) -> Option<Vec<String>> {
    match ty {
      Ty::Object(Some(fields)) => Some(fields.keys().cloned().collect()),
      Ty::Instance(name, ..) => {
        let declared = self.struct_fields_of(name, module_map)?;
        Some(declared.into_iter().map(|(n, _)| n).collect())
      }
      _ => None,
    }
  }

  pub(super) fn infer_array(
    &mut self,
    scope: &mut Scope,
    vals: &[DatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let vals_hir = vals;
    let (vals, tys): (Vec<TypedDatabaseIdx>, Vec<Ty>) = vals
      .iter()
      .map(|val| {
        let val = self.infer_value(scope, val, module_map);
        let val_ty = self.ty_db.expr(&val).ty();
        (val, val_ty)
      })
      .unzip();
    let spans: Vec<TextRange> = vals_hir
      .iter()
      .map(|v| self.hir_db.get_expr(v).span())
      .collect();
    let (vals, tys) = self.one_number_type(vals, tys, &spans);
    let (vals, tys) = if tys.iter().any(|t| t.num_ty() == Some(NumTy::Float))
      && tys.iter().any(|t| t.num_ty() == Some(NumTy::Int))
    {
      // Whole and decimal literals only (`[0, 2.5]`): all decimals, as `0 + 2.5` is.
      let vals: Vec<TypedDatabaseIdx> = vals
        .iter()
        .map(|v| match self.ty_db.expr(v).ty() {
          Ty::Number(NumTy::Int, value) => self.ty_db.alloc(TypedExpr::Cast {
            expr: *v,
            ty: Ty::Number(NumTy::Float, value.map(|n| Num::Float(n.as_f64()))),
          }),
          _ => *v,
        })
        .collect();
      let tys = vals.iter().map(|v| self.ty_db.expr(v).ty()).collect();
      (vals, tys)
    } else {
      (vals, tys)
    };

    let ty = Ty::array_elements(tys);
    let expr = TypedExpr::Array {
      vals: Some(vals),
      ty,
    };
    self.ty_db.alloc(expr)
  }

  pub(super) fn infer_unary(
    &mut self,
    scope: &mut Scope,
    op: &hir::UnaryOp,
    expr: &DatabaseIdx,
    ast: &ast::expr::UnaryExpr,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let expr = self.infer_expr(scope, expr, module_map);
    if matches!(op, hir::UnaryOp::Spread) {
      let ty = self.ty_db.expr(&expr).ty();
      let op = op.into();
      return self.ty_db.alloc(TypedExpr::Unary { op, expr, ty });
    }
    if matches!(op, hir::UnaryOp::Neg) {
      if let Some(own) = self.infer_own_negation(scope, expr, ast, module_map) {
        return own;
      }
    }
    let expr_ty = self.operand_ty(scope, &expr);
    let ty = self.unary_ty(op, expr_ty, ast);
    self.ty_db.alloc(TypedExpr::Unary {
      op: op.into(),
      expr,
      ty,
    })
  }

  /// The type that `idx` is to an operator. A parameter that says no type is an object once a method of it is
  /// called (`v.sum()`), which no operator takes. If all it's been is what one of `simd`'s vectors can be, it may
  /// be one: it's not known then, and each call checks what it's given.
  fn operand_ty(&self, scope: &Scope, idx: &TypedDatabaseIdx) -> Ty {
    let ty = self.ty_db.expr(idx).ty();
    let may_be_vector = matches!(&ty, Ty::Object(Some(fields))
      if !fields.is_empty() && fields.keys().all(|f| is_vector_method(f)))
      && self.struct_names.iter().any(|n| vector_type(n).is_some())
      && self.is_learned_object(scope, idx);
    if may_be_vector {
      Ty::Generic
    } else {
      ty
    }
  }

  /// The type of `<op> expr` given its type, splitting a union as `binary_ty` does.
  pub(super) fn unary_ty(
    &mut self,
    op: &hir::UnaryOp,
    expr_ty: Ty,
    ast: &ast::expr::UnaryExpr,
  ) -> Ty {
    if let Ty::Union(members) = expr_ty {
      let results: Vec<Ty> = members
        .iter()
        .map(|m| self.unary_ty(op, m.clone(), ast))
        .collect();
      if results.iter().any(|t| matches!(t, Ty::Generic)) {
        return Ty::Generic;
      }
      return Ty::union(results);
    }
    match op {
      hir::UnaryOp::Spread => expr_ty,
      hir::UnaryOp::Neg => match expr_ty {
        Ty::Number(t, _) if !t.is_signed() => {
          self.diagnostics.push(
            diagnostics::Diagnostic::error(
              "type::operand",
              format!("cannot negate {}", crate::english::a(t.name())),
              ast.span(),
            )
            .with_primary_label(format!(
              "{} has no negative values",
              crate::english::a(t.name())
            ))
            .with_help("convert it to a signed type first, like `x as i64`".to_string()),
          );
          Ty::Error
        }
        Ty::Number(t, Some(n)) => match n.neg(t) {
          Ok(n) => Ty::Number(t, Some(n)),
          Err(_) => {
            self.push_overflow(t, ast.span());
            Ty::Error
          }
        },
        Ty::Number(t, None) => Ty::num(t),
        ref ty if matches!(vector_of(ty), Some((t, _)) if t.is_int() && !t.is_signed()) => {
          self.diagnostics.push(
            diagnostics::Diagnostic::error(
              "type::operand",
              format!("cannot negate {}", crate::english::a(ty.written())),
              ast.span(),
            )
            .with_primary_label("its numbers have no negative values".to_string())
            .with_help("convert it to one of a signed type first, with `as`".to_string()),
          );
          Ty::Error
        }
        ty if vector_of(&ty).is_some() => ty,
        // Not known yet (a parameter called with an unknown argument): decided at runtime.
        Ty::Generic => Ty::Generic,
        Ty::Error => Ty::Error,
        Ty::Void => {
          self.push_no_value(ast.span());
          Ty::Error
        }
        _ => {
          let mut d = diagnostics::Diagnostic::error(
            "type::operand",
            format!("cannot negate {}", crate::english::a(expr_ty.written())),
            ast.span(),
          )
          .with_primary_label("`-` needs a `number`".to_string());
          if let Some(help) = self.operator_help(Some(crate::typed_hir::NEGATE), &expr_ty, None) {
            d = d.with_help(help);
          }
          self.diagnostics.push(d);
          Ty::Error
        }
      },
      hir::UnaryOp::BitNot => match expr_ty {
        Ty::Number(t, v) if t.is_int() => match v.map(|n| n.bit_not(t)) {
          Some(Ok(n)) => Ty::Number(t, Some(n)),
          Some(Err(_)) => Ty::Error,
          None => Ty::num(crate::typed_hir::settled(t)),
        },
        Ty::Number(t, _) => {
          self.push_not_integer("~", t, ast.span());
          Ty::Error
        }
        // Every bit of each number, or every answer.
        ty if mask_of(&ty).is_some() || Self::has_integers(&ty) => ty,
        Ty::Generic => Ty::Generic,
        Ty::Error => Ty::Error,
        Ty::Void => {
          self.push_no_value(ast.span());
          Ty::Error
        }
        _ => {
          self.diagnostics.push_labeled(
            "type::operand",
            format!(
              "cannot flip the bits of {}",
              crate::english::a(expr_ty.written())
            ),
            ast.span(),
            "`~` needs an integer".to_string(),
          );
          Ty::Error
        }
      },
      hir::UnaryOp::Not => match expr_ty {
        Ty::Boolean(Some(b)) => Ty::Boolean(Some(!b)),
        Ty::Boolean(None) => Ty::Boolean(None),
        Ty::Number(_, Some(n)) => Ty::Boolean(Some(!n.truthy())),
        Ty::Number(_, None) => Ty::Boolean(None),
        Ty::String(Some(s)) => Ty::Boolean(Some(s.is_empty())),
        Ty::String(None) => Ty::Boolean(None),
        Ty::Array(_) => Ty::Boolean(Some(false)),
        Ty::Object(_) => Ty::Boolean(Some(false)),
        ref ty @ Ty::Instance(..) if vector_of(ty).is_none() && mask_of(ty).is_none() => {
          Ty::Boolean(None)
        }
        Ty::Generic => Ty::Boolean(None),
        Ty::Error => Ty::Error,
        Ty::Void => {
          self.push_no_value(ast.span());
          Ty::Error
        }
        _ => {
          let mut d = diagnostics::Diagnostic::error(
            "type::operand",
            format!(
              "cannot apply `!` to {}",
              crate::english::a(expr_ty.written())
            ),
            ast.span(),
          )
          .with_primary_label(format!("this is {}", crate::english::a(expr_ty.written())));
          if mask_of(&expr_ty).is_some() {
            d = d.with_help("`~` gives a mask with each answer the other way".to_string());
          }
          self.diagnostics.push(d);
          Ty::Error
        }
      },
    }
  }

  /// Infererence rules:
  /// 1. Two known value types should unify into a single known value type
  /// 2. Unresolved types paired with a concrete type should unify into an unknown value type
  /// 3. Casting favours the left hand side type
  #[rustfmt::skip]
  pub(super) fn infer_binary(
    &mut self,
    scope: &mut Scope,
    op: &hir::BinaryOp,
    lhs_idx: &DatabaseIdx,
    rhs_idx: &DatabaseIdx,
    ast: &ast::expr::BinaryExpr,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let (lhs_hir, rhs_hir) = (*lhs_idx, *rhs_idx);
    let lhs_idx = self.infer_expr(scope, lhs_idx, module_map);
    // A left side known to decide it (`false && ...`, `true || ...`) is the value, as an
    // `if` whose condition is known is the branch that runs: the right side never runs, so
    // it isn't checked, nor reported for what it would do (`n > 0 && xs[n - 1]`).
    if let Ty::Boolean(Some(l)) = self.ty_db.expr(&lhs_idx).ty() {
      if matches!((op, l), (hir::BinaryOp::And, false) | (hir::BinaryOp::Or, true)) {
        return lhs_idx;
      }
    }
    // `x is T && x ...`: the right side only runs when the left is true (false for `||`),
    // so it sees the left side's narrowing.
    let rhs_idx = match op {
      hir::BinaryOp::And => {
        let narrowed = self.narrowings(&lhs_hir, &lhs_idx).then;
        self.infer_narrowed(scope, rhs_idx, &narrowed, module_map)
      }
      hir::BinaryOp::Or => {
        let narrowed = self.narrowings(&lhs_hir, &lhs_idx).otherwise;
        self.infer_narrowed(scope, rhs_idx, &narrowed, module_map)
      }
      _ => self.infer_expr(scope, rhs_idx, module_map),
    };
    let (lhs_ty, rhs_ty) = (self.operand_ty(scope, &lhs_idx), self.operand_ty(scope, &rhs_idx));
    if matches!(lhs_ty, Ty::Void) || matches!(rhs_ty, Ty::Void) {
      let side = if matches!(lhs_ty, Ty::Void) { ast.lhs() } else { ast.rhs() };
      self.push_no_value(side.map(|e| e.span()).unwrap_or_else(|| ast.span()));
      return self.ty_db.alloc(TypedExpr::Binary { op: op.into(), lhs: lhs_idx, rhs: rhs_idx, ty: Ty::Error });
    }
    if let Some(own) = self.infer_own_binary(scope, op, lhs_idx, rhs_idx, ast, module_map) {
      return own;
    }
    if !matches!(op, hir::BinaryOp::And | hir::BinaryOp::Or) {
      if !Self::operands_fit(op, &lhs_ty, &rhs_ty) {
        self.push_operand_error(op, &lhs_ty, &rhs_ty, ast);
        return self.ty_db.alloc(TypedExpr::Binary { op: op.into(), lhs: lhs_idx, rhs: rhs_idx, ty: Ty::Error });
      }
      // (Any value of JavaScript's may be either.)
      let any = |ty: &Ty| ty.each().iter().any(|t| self.host_of_any_kind(t));
      if matches!(op, hir::BinaryOp::Eq | hir::BinaryOp::Neq)
        && Self::never_equal(&lhs_ty, &rhs_ty)
        && !any(&lhs_ty)
        && !any(&rhs_ty)
      {
        let is_eq = matches!(op, hir::BinaryOp::Eq);
        self.diagnostics.push(
          diagnostics::Diagnostic::warning(
            "type::never_equal",
            format!(
              "this comparison is always {}",
              if is_eq { "false" } else { "true" }
            ),
            ast.span(),
          )
          .with_primary_label(format!(
            "{} is never equal to {}",
            crate::english::a(lhs_ty.written()),
            crate::english::a(rhs_ty.written())
          )),
        );
      }
    }
    // Two numbers are worked out in one type: a flexible side becomes the other's.
    let (mut lhs_idx, mut rhs_idx, mut lhs_ty, mut rhs_ty) = (lhs_idx, rhs_idx, lhs_ty, rhs_ty);
    // A shift's amount is any integer, whatever the left side's type.
    if let (Ty::Number(a, _), Ty::Number(b, _)) = (&lhs_ty, &rhs_ty) {
      if !matches!(op, hir::BinaryOp::And | hir::BinaryOp::Or | hir::BinaryOp::Shl | hir::BinaryOp::Shr) {
        let Some(t) = a.meet(*b) else {
          self.push_number_mismatch(*a, *b, ast);
          return self.ty_db.alloc(TypedExpr::Binary { op: op.into(), lhs: lhs_idx, rhs: rhs_idx, ty: Ty::Error });
        };
        let lhs_span = ast.lhs().map(|e| e.span()).unwrap_or_else(|| ast.span());
        let rhs_span = ast.rhs().map(|e| e.span()).unwrap_or_else(|| ast.span());
        lhs_idx = self.convert_number(lhs_idx, t, lhs_span);
        rhs_idx = self.convert_number(rhs_idx, t, rhs_span);
        lhs_ty = self.ty_db.expr(&lhs_idx).ty();
        rhs_ty = self.ty_db.expr(&rhs_idx).ty();
      }
    }
    // Or the one of what the other side may be, if that's one (`r + 1`, `r` an `i64 | string`).
    if !matches!(op, hir::BinaryOp::And | hir::BinaryOp::Or | hir::BinaryOp::Shl | hir::BinaryOp::Shr) {
      let lhs_span = ast.lhs().map(|e| e.span()).unwrap_or_else(|| ast.span());
      let rhs_span = ast.rhs().map(|e| e.span()).unwrap_or_else(|| ast.span());
      if let Some(t) = Self::only_number(&lhs_ty, &rhs_ty) {
        rhs_idx = self.convert_number(rhs_idx, t, rhs_span);
        rhs_ty = self.ty_db.expr(&rhs_idx).ty();
      } else if let Some(t) = Self::only_number(&rhs_ty, &lhs_ty) {
        lhs_idx = self.convert_number(lhs_idx, t, lhs_span);
        lhs_ty = self.ty_db.expr(&lhs_idx).ty();
      }
    }
    // One that may be of some types of number (`r + big`, `r` an `i32 | i64`): each of them.
    let one_value = matches!(
      (self.hir_db.get_expr(&lhs_hir), self.hir_db.get_expr(&rhs_hir)),
      (hir::Expr::VariableRef { var: a, .. }, hir::Expr::VariableRef { var: b, .. }) if a == b
    );
    if let Some((a, b)) = Self::numbers_apart(op, &lhs_ty, &rhs_ty).filter(|_| !one_value) {
      self.push_number_mismatch(a, b, ast);
      return self.ty_db.alloc(TypedExpr::Binary { op: op.into(), lhs: lhs_idx, rhs: rhs_idx, ty: Ty::Error });
    }
    // So are the elements of two arrays, which are one array's.
    if let (hir::BinaryOp::Add, Ty::Array(_), Ty::Array(_)) = (op, &lhs_ty, &rhs_ty) {
      let span = |side: Option<ast::expr::Expr>| side.map(|e| e.span()).unwrap_or_else(|| ast.span());
      [lhs_idx, rhs_idx] = self.settle_joined([lhs_idx, rhs_idx], [span(ast.lhs()), span(ast.rhs())]);
      lhs_ty = self.ty_db.expr(&lhs_idx).ty();
      rhs_ty = self.ty_db.expr(&rhs_idx).ty();
    }
    let ty = self.binary_ty(op, lhs_ty, rhs_ty, ast);
    self.ty_db.alloc(TypedExpr::Binary { op: op.into(), lhs: lhs_idx, rhs: rhs_idx, ty })
  }

  /// The type of number that `literal`, a number with none written, is beside a value of type
  /// `ty`, one of some types: the only one it may be a number of, if that can be the literal.
  fn only_number(ty: &Ty, literal: &Ty) -> Option<NumTy> {
    let (Ty::Union(members), Ty::Number(from, value)) = (ty, literal) else {
      return None;
    };
    let mut numbers = members.iter().filter_map(Ty::num_ty);
    let only = numbers.next().filter(|_| from.is_flexible())?;
    let fits =
      !only.is_flexible() && only.takes(*from) && value.is_none_or(|v| v.fit(only).is_some());
    (fits && numbers.all(|t| t == only)).then_some(only)
  }

  /// The types of number that `lhs <op> rhs` may be given that can't be worked out together, where
  /// either side is one of some types: an `i64` or a `u64`, which hold more than an `f64` does (and
  /// are `BigInt`s in JavaScript), and any other. A literal can't be the type of both of those.
  /// Comparing any two is fine.
  fn numbers_apart(op: &hir::BinaryOp, lhs: &Ty, rhs: &Ty) -> Option<(NumTy, NumTy)> {
    use hir::BinaryOp::*;
    let works_out = matches!(op, Add | Sub | Mul | Div | Rem | BitAnd | BitOr | BitXor);
    if !works_out || !matches!((lhs, rhs), (Ty::Union(_), _) | (_, Ty::Union(_))) {
      return None;
    }
    let of = |ty: &Ty| -> Vec<NumTy> { ty.members().iter().filter_map(Ty::num_ty).collect() };
    let (lhs, rhs) = (of(lhs), of(rhs));
    let is_wide = |t: &NumTy| matches!(t, NumTy::I64 | NumTy::U64);
    let apart = |a: &NumTy, b: &NumTy| is_wide(a) != is_wide(b) && a.meet(*b).is_none();
    // What the literal on one side meets.
    let beside_literal = match (lhs.as_slice(), rhs.as_slice()) {
      ([literal], others) | (others, [literal]) if literal.is_flexible() => others,
      _ => &[],
    };
    let pairs = lhs.iter().flat_map(|a| rhs.iter().map(move |b| (*a, *b)));
    let met = beside_literal
      .iter()
      .flat_map(|a| beside_literal.iter().map(move |b| (*a, *b)));
    pairs.chain(met).find(|(a, b)| apart(a, b))
  }

  /// A value that doesn't exist used as one: the result of `print` and similar.
  pub(super) fn push_no_value(&mut self, span: TextRange) {
    // What a test gives is looked at for an error, whether or not it gives anything.
    if self.code_module.as_deref() == Some("testing") {
      return;
    }
    self.diagnostics.push(
      diagnostics::Diagnostic::error(
        "type::no_value",
        "this expression has no value".to_string(),
        span,
      )
      .with_primary_label("this gives no value to use".to_string())
      .with_note("`print(...)` and calls to functions that end in it give no value".to_string()),
    );
  }

  /// The type of `lhs <op> rhs` given the operands' types. A union operand is split: the
  /// operation's type for each member (each pair, with two unions), joined into a union
  /// (unknown if any is).
  #[rustfmt::skip]
  pub(super) fn binary_ty(
    &mut self,
    op: &hir::BinaryOp,
    lhs_ty: Ty,
    rhs_ty: Ty,
    ast: &ast::expr::BinaryExpr,
  ) -> Ty {
    if matches!(lhs_ty, Ty::Union(_)) || matches!(rhs_ty, Ty::Union(_)) {
      let mut results = Vec::new();
      for l in lhs_ty.members() {
        for r in rhs_ty.members() {
          // A pairing the operator doesn't take was reported, for the whole union (see
          // `operands_fit`); `&&` and `||` take any.
          if Self::operands_fit(op, &l, &r) {
            results.push(self.binary_ty(op, l.clone(), r, ast));
          }
        }
      }
      if results.iter().any(|t| matches!(t, Ty::Generic)) {
        return Ty::Generic;
      }
      return Ty::union(results);
    }
    if let (Ty::Number(a, va), Ty::Number(b, vb)) = (&lhs_ty, &rhs_ty) {
      if !matches!(op, hir::BinaryOp::And | hir::BinaryOp::Or) {
        return self.number_binary_ty(op, (*a, *va), (*b, *vb), ast);
      }
    }
    // Of each two of their numbers (`operands_fit` has seen that they're of one type, or that one isn't known).
    if matches!(op, hir::BinaryOp::Shl | hir::BinaryOp::Shr) {
      if let Some((num, _)) = vector_of(&lhs_ty) {
        return self.vector_shift_ty(op, num, lhs_ty, &rhs_ty, ast);
      }
    }
    if Self::vector_operator(op) {
      let is_one = |t: &&Ty| vector_of(t).is_some() || mask_of(t).is_some();
      if let Some(vector) = [&lhs_ty, &rhs_ty].into_iter().find(is_one) {
        return vector.clone();
      }
    }
    match op {
      hir::BinaryOp::Add => match (lhs_ty, rhs_ty) {
        (Ty::Number(t, v), Ty::Generic) | (Ty::Generic, Ty::Number(t, v)) => Self::with_unknown(t, v),
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::String(Some([&*lhs, &*rhs].concat().into())),
        (Ty::String(_), Ty::Generic) => Ty::String(None),
        (Ty::Generic, Ty::String(_)) => Ty::String(None),
        (Ty::String(_), Ty::String(_)) => Ty::String(None),
        // `"count: " + 3`: the number written as text.
        (l @ Ty::String(_), r @ Ty::Number(..)) | (l @ Ty::Number(..), r @ Ty::String(_)) => {
          let text = l.known_text().zip(r.known_text()).map(|(l, r)| l + &r);
          Ty::String(text.map(Into::into))
        }
        (Ty::Bytes(Some(lhs)), Ty::Bytes(Some(rhs))) => Ty::Bytes(Some([lhs, rhs].concat())),
        (Ty::Bytes(_), Ty::Bytes(_) | Ty::Generic) | (Ty::Generic, Ty::Bytes(_)) => Ty::Bytes(None),
        (lhs @ Ty::Array(_), rhs @ Ty::Array(_)) => Self::joined_ty(lhs, rhs),
        _ => Ty::Generic,
      },
      hir::BinaryOp::Sub => match (lhs_ty, rhs_ty) {
        (Ty::Number(t, v), Ty::Generic) | (Ty::Generic, Ty::Number(t, v)) => Self::with_unknown(t, v),
        _ => Ty::Generic,
      },
      hir::BinaryOp::Mul => match (lhs_ty, rhs_ty) {
        (Ty::Number(t, v), Ty::Generic) | (Ty::Generic, Ty::Number(t, v)) => Self::with_unknown(t, v),
        _ => Ty::Generic,
      },
      hir::BinaryOp::Div => match (lhs_ty, rhs_ty) {
        (Ty::Number(t, v), Ty::Generic) | (Ty::Generic, Ty::Number(t, v)) => Self::with_unknown(t, v),
        _ => Ty::Generic,
      },
      // Rust's `%` on floats keeps the left side's sign, as JavaScript's and LLVM's `frem` do.
      hir::BinaryOp::Rem => match (lhs_ty, rhs_ty) {
        (Ty::Number(t, v), Ty::Generic) | (Ty::Generic, Ty::Number(t, v)) => Self::with_unknown(t, v),
        _ => Ty::Generic,
      },
      hir::BinaryOp::BitAnd | hir::BinaryOp::BitOr | hir::BinaryOp::BitXor => match (lhs_ty, rhs_ty) {
        (Ty::Number(t, _), Ty::Generic) | (Ty::Generic, Ty::Number(t, _)) if !t.is_int() => {
          self.push_not_integer(&hir_op_text(op), t, ast.span());
          Ty::Error
        }
        (Ty::Number(t, v), Ty::Generic) | (Ty::Generic, Ty::Number(t, v)) => Self::with_unknown(t, v),
        _ => Ty::Generic,
      },
      // The left side's type, whatever integer the amount is.
      hir::BinaryOp::Shl | hir::BinaryOp::Shr => match (lhs_ty, rhs_ty) {
        (Ty::Number(t, _), Ty::Generic) | (Ty::Generic, Ty::Number(t, _)) if !t.is_int() => {
          self.push_not_integer(&hir_op_text(op), t, ast.span());
          Ty::Error
        }
        (Ty::Number(t, _), Ty::Generic) => Ty::num(crate::typed_hir::settled(t)),
        _ => Ty::Generic,
      },
      hir::BinaryOp::Eq => match (lhs_ty, rhs_ty) {
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::Boolean(Some(lhs == rhs)),
        (Ty::String(_), Ty::String(_)) => Ty::Boolean(None),
        (Ty::Bytes(Some(lhs)), Ty::Bytes(Some(rhs))) => Ty::Boolean(Some(lhs == rhs)),
        (Ty::Bytes(_), Ty::Bytes(_)) => Ty::Boolean(None),
        (Ty::Boolean(Some(lhs)), Ty::Boolean(Some(rhs))) => Ty::Boolean(Some(lhs == rhs)),
        (Ty::Boolean(_), Ty::Boolean(_)) => Ty::Boolean(None),
        // Arrays are equal when their elements are: decided here only when every
        // element's value is known.
        (lhs @ Ty::Array(_), rhs @ Ty::Array(_)) => Ty::Boolean(lhs.equal_values(&rhs)),
        (Ty::Map(..), Ty::Map(..)) => Ty::Boolean(None),
        // Two channels are equal when they're the same one, which only running tells.
        (Ty::Channel(_), Ty::Channel(_)) => Ty::Boolean(None),
        (Ty::Host(_), Ty::Host(_)) => Ty::Boolean(None),
        // Tuples, element by element, likewise; ones of other lengths never are equal.
        (lhs @ Ty::Tuple(_), rhs @ Ty::Tuple(_)) => Ty::Boolean(lhs.equal_values(&rhs)),
        // Functions, and instances of one struct, are compared when the program runs.
        (Ty::Function { .. }, Ty::Function { .. }) => Ty::Boolean(None),
        (Ty::Instance(a, _, _), Ty::Instance(b, _, _)) if a == b => Ty::Boolean(None),
        (Ty::Instance(..), Ty::Instance(..)) => Ty::Boolean(Some(false)),
        // Objects (and a trait-typed value, which may be anything implementing it) too.
        (Ty::Object(_) | Ty::Instance(..) | Ty::Trait(_), Ty::Object(_) | Ty::Instance(..) | Ty::Trait(_)) => Ty::Boolean(None),
        (Ty::Trait(_), _) | (_, Ty::Trait(_)) => Ty::Boolean(None),
        // An unknown side might hold anything, so equality can't be decided yet.
        (Ty::Generic, _) | (_, Ty::Generic) => Ty::Boolean(None),
        (lhs, rhs) if self.host_of_any_kind(&lhs) || self.host_of_any_kind(&rhs) => Ty::Boolean(None),
        _ => Ty::Boolean(Some(false)),
      },
      hir::BinaryOp::Neq => match (lhs_ty, rhs_ty) {
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::Boolean(Some(lhs != rhs)),
        (Ty::String(_), Ty::String(_)) => Ty::Boolean(None),
        (Ty::Bytes(Some(lhs)), Ty::Bytes(Some(rhs))) => Ty::Boolean(Some(lhs != rhs)),
        (Ty::Bytes(_), Ty::Bytes(_)) => Ty::Boolean(None),
        (Ty::Boolean(Some(lhs)), Ty::Boolean(Some(rhs))) => Ty::Boolean(Some(lhs != rhs)),
        (Ty::Boolean(_), Ty::Boolean(_)) => Ty::Boolean(None),
        // Arrays are equal when their elements are: decided here only when every
        // element's value is known.
        (lhs @ Ty::Array(_), rhs @ Ty::Array(_)) => Ty::Boolean(lhs.equal_values(&rhs).map(|equal| !equal)),
        (Ty::Map(..), Ty::Map(..)) => Ty::Boolean(None),
        // Two channels are equal when they're the same one, which only running tells.
        (Ty::Channel(_), Ty::Channel(_)) => Ty::Boolean(None),
        (Ty::Host(_), Ty::Host(_)) => Ty::Boolean(None),
        // Tuples, element by element, likewise; ones of other lengths never are equal.
        (lhs @ Ty::Tuple(_), rhs @ Ty::Tuple(_)) => Ty::Boolean(lhs.equal_values(&rhs).map(|equal| !equal)),
        // Functions, and instances of one struct, are compared when the program runs.
        (Ty::Function { .. }, Ty::Function { .. }) => Ty::Boolean(None),
        (Ty::Instance(a, _, _), Ty::Instance(b, _, _)) if a == b => Ty::Boolean(None),
        (Ty::Instance(..), Ty::Instance(..)) => Ty::Boolean(Some(true)),
        // Objects (and a trait-typed value, which may be anything implementing it) too.
        (Ty::Object(_) | Ty::Instance(..) | Ty::Trait(_), Ty::Object(_) | Ty::Instance(..) | Ty::Trait(_)) => Ty::Boolean(None),
        (Ty::Trait(_), _) | (_, Ty::Trait(_)) => Ty::Boolean(None),
        (Ty::Generic, _) | (_, Ty::Generic) => Ty::Boolean(None),
        (lhs, rhs) if self.host_of_any_kind(&lhs) || self.host_of_any_kind(&rhs) => Ty::Boolean(None),
        _ => Ty::Boolean(Some(true)),
      },
      hir::BinaryOp::Lt => match (lhs_ty, rhs_ty) {
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::Boolean(Some(lhs < rhs)),
        (Ty::String(_), Ty::String(_)) => Ty::Boolean(None),
        _ => Ty::Boolean(None),
      },
      hir::BinaryOp::Lte => match (lhs_ty, rhs_ty) {
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::Boolean(Some(lhs <= rhs)),
        (Ty::String(_), Ty::String(_)) => Ty::Boolean(None),
        _ => Ty::Boolean(None),
      },
      hir::BinaryOp::Gt => match (lhs_ty, rhs_ty) {
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::Boolean(Some(lhs > rhs)),
        (Ty::String(_), Ty::String(_)) => Ty::Boolean(None),
        _ => Ty::Boolean(None),
      },
      hir::BinaryOp::And | hir::BinaryOp::Or => self.logical_ty(op, &lhs_ty, &rhs_ty, ast),
      hir::BinaryOp::Gte => match (lhs_ty, rhs_ty) {
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::Boolean(Some(lhs >= rhs)),
        (Ty::String(_), Ty::String(_)) => Ty::Boolean(None),
        _ => Ty::Boolean(None),
      },
    }
  }

  /// The type of arithmetic on a number of type `t` and a value whose type isn't known
  /// (a parameter, a recursive call's result): `t`, as the two must be one type; for a
  /// flexible number (a literal), any number, as the other may be any.
  fn with_unknown(t: NumTy, _v: Option<Num>) -> Ty {
    if t.is_flexible() {
      Ty::number()
    } else {
      Ty::num(t)
    }
  }

  /// Whether `op` takes two of `simd`'s vectors, or masks, and works on each two of their numbers.
  fn vector_operator(op: &hir::BinaryOp) -> bool {
    use hir::BinaryOp::*;
    matches!(op, Add | Sub | Mul | Div | BitAnd | BitOr | BitXor)
  }

  /// Whether it's a vector of integers.
  fn has_integers(ty: &Ty) -> bool {
    vector_of(ty).is_some_and(|(num, _)| num.is_int())
  }

  /// The type of `lhs << rhs` or `lhs >> rhs`, where `lhs` is a vector of `num`s: each is shifted by one amount, of any
  /// integer type. One that's known to be out of range is reported, as it is for a number.
  fn vector_shift_ty(
    &mut self,
    op: &hir::BinaryOp,
    num: NumTy,
    lhs: Ty,
    rhs: &Ty,
    ast: &ast::expr::BinaryExpr,
  ) -> Ty {
    let Ty::Number(amount, known) = rhs else {
      return lhs;
    };
    if !amount.is_int() {
      self.push_not_integer(&hir_op_text(op), *amount, ast.span());
      return Ty::Error;
    }
    if let Some(Num::Int(n)) = known {
      if !(0..crate::typed_hir::shift_limit(num)).contains(n) {
        let span = ast.rhs().map(|e| e.span()).unwrap_or_else(|| ast.span());
        self.push_shift_amount(num, *n, span);
        return Ty::Error;
      }
    }
    lhs
  }

  /// What kind of value a type is, for checking operators: `None` when it isn't known
  /// (a value of unknown type, a trait-typed one, an error).
  fn operand_kind(ty: &Ty) -> Option<&'static str> {
    Some(match ty {
      Ty::Number(..) => "number",
      Ty::String(_) => "string",
      Ty::Bytes(_) => "bytes",
      Ty::Boolean(_) => "boolean",
      Ty::Array(_) => "array",
      Ty::Tuple(_) => "tuple",
      ty if Self::has_integers(ty) => "vector of integers",
      ty if vector_of(ty).is_some() => "vector",
      ty if mask_of(ty).is_some() => "mask",
      Ty::Object(_) | Ty::Instance(..) => "object",
      Ty::Function { .. } => "function",
      Ty::Task(_) => "task",
      Ty::Channel(_) => "channel",
      Ty::Host(_) => "browser object",
      Ty::Map(..) => "map",
      Ty::Void => "nothing",
      Ty::Never => return None,
      Ty::Generic | Ty::Error | Ty::Trait(_) | Ty::Union(_) | Ty::Param(_) => return None,
    })
  }

  /// Whether operator `op` takes operands of these types: `+` two numbers, two strings,
  /// a string and a number, two `bytes`, or two arrays; `-`, `*`, `/` two numbers; those four two
  /// of `simd`'s vectors, of one type (but `/` not of integers); `&`, `|`, `^` two integers, vectors of them or masks; `<`, `>`, `<=`, `>=` two numbers or two strings; `==`, `!=`
  /// anything. A union fits when every pairing of its members does, as the value may be any of them
  /// when the program runs; a side whose type isn't known fits anything the other side could go with.
  /// Whether some pairing of the operands' types fits `op` (see `operands_fit`, which
  /// asks it of every pairing).
  fn operands_fit_any(op: &hir::BinaryOp, lhs: &Ty, rhs: &Ty) -> bool {
    lhs
      .each()
      .iter()
      .any(|l| rhs.each().iter().any(|r| Self::operands_fit(op, l, r)))
  }

  pub(super) fn operands_fit(op: &hir::BinaryOp, lhs: &Ty, rhs: &Ty) -> bool {
    if matches!(lhs, Ty::Union(_)) || matches!(rhs, Ty::Union(_)) {
      return lhs
        .each()
        .iter()
        .all(|l| rhs.each().iter().all(|r| Self::operands_fit(op, l, r)));
    }
    let takes: &[(&str, &str)] = match op {
      hir::BinaryOp::Add => &[
        ("number", "number"),
        ("string", "string"),
        ("string", "number"),
        ("number", "string"),
        ("bytes", "bytes"),
        ("array", "array"),
        ("vector", "vector"),
        ("vector of integers", "vector of integers"),
      ],
      hir::BinaryOp::Sub | hir::BinaryOp::Mul => &[
        ("number", "number"),
        ("vector", "vector"),
        ("vector of integers", "vector of integers"),
      ],
      hir::BinaryOp::Div => &[("number", "number"), ("vector", "vector")],
      hir::BinaryOp::Rem => &[("number", "number")],
      hir::BinaryOp::BitAnd | hir::BinaryOp::BitOr | hir::BinaryOp::BitXor => &[
        ("number", "number"),
        ("vector of integers", "vector of integers"),
        ("mask", "mask"),
      ],
      hir::BinaryOp::Shl | hir::BinaryOp::Shr => {
        &[("number", "number"), ("vector of integers", "number")]
      }
      hir::BinaryOp::Lt | hir::BinaryOp::Lte | hir::BinaryOp::Gt | hir::BinaryOp::Gte => {
        &[("number", "number"), ("string", "string")]
      }
      hir::BinaryOp::Eq | hir::BinaryOp::Neq | hir::BinaryOp::And | hir::BinaryOp::Or => {
        return true
      }
    };
    match (Self::operand_kind(lhs), Self::operand_kind(rhs)) {
      (Some("vector" | "vector of integers"), Some(_))
        if vector_of(rhs).is_some() && vector_of(lhs) != vector_of(rhs) =>
      {
        false
      }
      (Some("mask"), Some("mask")) if mask_of(lhs) != mask_of(rhs) => false,
      (Some(l), Some(r)) => takes.contains(&(l, r)),
      (Some(l), None) => takes.iter().any(|(a, _)| *a == l),
      (None, Some(r)) => takes.iter().any(|(_, b)| *b == r),
      (None, None) => true,
    }
  }

  /// Whether `==` between these is always false: both kinds are known and no pairing of
  /// them is the same kind of value.
  fn never_equal(lhs: &Ty, rhs: &Ty) -> bool {
    // Tuples of different lengths.
    if let (Ty::Tuple(a), Ty::Tuple(b)) = (lhs, rhs) {
      return a.len() != b.len();
    }
    let kinds =
      |t: &Ty| -> Option<Vec<&'static str>> { t.each().iter().map(Self::operand_kind).collect() };
    match (kinds(lhs), kinds(rhs)) {
      (Some(l), Some(r)) => !l.iter().any(|k| r.contains(k)),
      _ => false,
    }
  }

  /// `lhs <op> rhs` with operands the operator doesn't take.
  pub(super) fn push_operand_error(
    &mut self,
    op: &hir::BinaryOp,
    lhs: &Ty,
    rhs: &Ty,
    ast: &ast::expr::BinaryExpr,
  ) {
    // A side whose type isn't known is left out of the title. (A union is known: it
    // doesn't fit for what one of its types is.)
    let known = |t: &Ty| match t {
      Ty::Union(_) => Some(t.written().to_string()),
      _ => Self::operand_kind(t).map(|_| t.written().to_string()),
    };
    let (l, r) = (known(lhs), known(rhs));
    let (title, label) = match op {
      hir::BinaryOp::Add => (
        match (&l, &r) {
          (Some(l), Some(r)) => format!(
            "cannot add {} to {}",
            crate::english::a(r),
            crate::english::a(l)
          ),
          (Some(k), None) | (None, Some(k)) => format!("cannot add {}", crate::english::a(k)),
          (None, None) => "cannot add these".to_string(),
        },
        "`+` adds numbers, joins strings, joins a string and a number, or joins bytes".to_string(),
      ),
      hir::BinaryOp::Sub => (
        match (&l, &r) {
          (Some(l), Some(r)) => format!(
            "cannot subtract {} from {}",
            crate::english::a(r),
            crate::english::a(l)
          ),
          (None, Some(r)) => format!("cannot subtract {}", crate::english::a(r)),
          (Some(l), None) => format!("cannot subtract from {}", crate::english::a(l)),
          (None, None) => "cannot subtract these".to_string(),
        },
        "`-` needs two numbers".to_string(),
      ),
      hir::BinaryOp::Mul => (
        match (&l, &r) {
          (Some(l), Some(r)) => format!(
            "cannot multiply {} by {}",
            crate::english::a(l),
            crate::english::a(r)
          ),
          (Some(k), None) | (None, Some(k)) => format!("cannot multiply {}", crate::english::a(k)),
          (None, None) => "cannot multiply these".to_string(),
        },
        "`*` needs two numbers".to_string(),
      ),
      hir::BinaryOp::Div => (
        match (&l, &r) {
          (Some(l), Some(r)) => format!(
            "cannot divide {} by {}",
            crate::english::a(l),
            crate::english::a(r)
          ),
          (None, Some(r)) => format!("cannot divide by {}", crate::english::a(r)),
          (Some(l), None) => format!("cannot divide {}", crate::english::a(l)),
          (None, None) => "cannot divide these".to_string(),
        },
        "`/` needs two numbers".to_string(),
      ),
      hir::BinaryOp::Rem => (
        match (&l, &r) {
          (Some(l), Some(r)) => format!(
            "cannot take the remainder of {} divided by {}",
            crate::english::a(l),
            crate::english::a(r)
          ),
          (None, Some(r)) => format!(
            "cannot take the remainder after dividing by {}",
            crate::english::a(r)
          ),
          (Some(l), None) => format!("cannot take the remainder of {}", crate::english::a(l)),
          (None, None) => "cannot take the remainder of these".to_string(),
        },
        "`%` needs two numbers".to_string(),
      ),
      bit @ (hir::BinaryOp::BitAnd
      | hir::BinaryOp::BitOr
      | hir::BinaryOp::BitXor
      | hir::BinaryOp::Shl
      | hir::BinaryOp::Shr) => {
        let sym = hir_op_text(bit);
        (
          match (&l, &r) {
            (Some(l), Some(r)) => format!(
              "cannot apply `{}` to {} and {}",
              sym,
              crate::english::a(l),
              crate::english::a(r)
            ),
            (Some(k), None) | (None, Some(k)) => {
              format!("cannot apply `{}` to {}", sym, crate::english::a(k))
            }
            (None, None) => format!("cannot apply `{}` to these", sym),
          },
          format!("`{}` needs two integers", sym),
        )
      }
      cmp => {
        let sym = match cmp {
          hir::BinaryOp::Lt => "<",
          hir::BinaryOp::Lte => "<=",
          hir::BinaryOp::Gt => ">",
          _ => ">=",
        };
        (
          match (&l, &r) {
            (Some(l), Some(r)) => format!(
              "cannot compare {} with {}",
              crate::english::a(l),
              crate::english::a(r)
            ),
            (Some(k), None) | (None, Some(k)) => {
              format!("cannot compare {} with `{}`", crate::english::a(k), sym)
            }
            (None, None) => "cannot compare these".to_string(),
          },
          format!("`{}` compares two numbers or two strings", sym),
        )
      }
    };
    // What a vector goes with.
    let vector = [lhs, rhs].into_iter().find_map(vector_of);
    let is_mask = [lhs, rhs].into_iter().any(|t| mask_of(t).is_some());
    let (sym, shifts) = (
      hir_op_text(op),
      matches!(op, hir::BinaryOp::Shl | hir::BinaryOp::Shr),
    );
    let compares = matches!(
      op,
      hir::BinaryOp::Lt | hir::BinaryOp::Lte | hir::BinaryOp::Gt | hir::BinaryOp::Gte
    );
    let only_integers = matches!(
      op,
      hir::BinaryOp::BitAnd | hir::BinaryOp::BitOr | hir::BinaryOp::BitXor
    );
    let label = match vector {
      Some((num, _)) if num.is_int() && matches!(op, hir::BinaryOp::Div) => {
        "`/` takes vectors of floats: no processor divides several integers at once".to_string()
      }
      Some((num, _)) if num.is_float() && only_integers => {
        format!("`{sym}` takes vectors of integers")
      }
      Some(_) if Self::vector_operator(op) => format!("`{sym}` takes two vectors of one type"),
      Some(_) if shifts => {
        format!("`{sym}` takes a vector of integers, and one amount for all of them")
      }
      Some(_) if compares => format!("`{sym}` has one answer, and vectors have several numbers"),
      None if is_mask && only_integers => format!("`{sym}` takes two masks of one type"),
      _ => label,
    };
    let mut d =
      diagnostics::Diagnostic::error("type::operand", title, ast.span()).with_primary_label(label);
    if let Some(vector) = vector {
      let divides = matches!(op, hir::BinaryOp::Div) && vector.0.is_int();
      if divides {
        d = d.with_help(
          "convert them to floats with `as`, or shift by a power of 2 with `>>`".to_string(),
        );
      } else if compares {
        d = d.with_help(
          "`a.less(b)` and `a.at_most(b)` give a mask, with an answer for each number".to_string(),
        );
      } else if Self::vector_operator(op) && [lhs, rhs].iter().any(|t| matches!(t, Ty::Number(..)))
      {
        d = d.with_help(format!(
          "make a vector of the number: `{}::splat(...)`",
          vector_name(vector)
        ));
      }
    }
    // `read(p) + "!"`: a task used for its value.
    if matches!(lhs, Ty::Task(_)) || matches!(rhs, Ty::Task(_)) {
      d = d.with_help("this is a `Task`: add `await` to wait for its value".to_string());
    }
    // A union that some of its types fit: which one doesn't.
    for (side, other) in [(lhs, rhs), (rhs, lhs)] {
      let Ty::Union(members) = side else { continue };
      let fits = |m: &Ty| {
        let (l, r) = if std::ptr::eq(side, lhs) {
          (m, other)
        } else {
          (other, m)
        };
        Self::operands_fit_any(op, l, r)
      };
      if let Some(misfit) = members.iter().find(|m| !fits(m)) {
        if members.iter().any(fits) {
          d = d.with_help(format!(
            "the value may be {}: find which it is first, with `is` or a `match`",
            crate::english::a(misfit.written())
          ));
          break;
        }
      }
    }
    let typed_op = crate::typed_hir::BinaryOp::from(op);
    if let Some(help) = self.operator_help(typed_op.operator(), lhs, Some(rhs)) {
      d = d.with_help(help);
    }
    self.diagnostics.push(d);
  }

  /// `&&` and `||` take booleans (or values not known yet) and short-circuit, so a known
  /// left side can decide the result on its own: `false && x` is false, `true || x` true. So
  /// can a known right side: `x && false`, though `x` still runs if it does anything.
  fn logical_ty(
    &mut self,
    op: &hir::BinaryOp,
    lhs_ty: &Ty,
    rhs_ty: &Ty,
    ast: &ast::expr::BinaryExpr,
  ) -> Ty {
    let is_and = matches!(op, hir::BinaryOp::And);
    for (side, side_ast) in [(lhs_ty, ast.lhs()), (rhs_ty, ast.rhs())] {
      if !matches!(side, Ty::Boolean(_) | Ty::Generic | Ty::Error) {
        self.diagnostics.push_labeled(
          "type::operand",
          format!("`{}` needs booleans", if is_and { "&&" } else { "||" }),
          side_ast.map(|e| e.span()).unwrap_or_else(|| ast.span()),
          format!("expected `boolean`, found `{}`", side.written()),
        );
        return Ty::Error;
      }
    }
    match (lhs_ty, rhs_ty) {
      (Ty::Boolean(Some(l)), _) if *l != is_and => Ty::Boolean(Some(*l)),
      (Ty::Boolean(Some(_)), Ty::Boolean(Some(r))) => Ty::Boolean(Some(*r)),
      // Whatever the left is.
      (Ty::Boolean(_), Ty::Boolean(Some(r))) if *r != is_and => Ty::Boolean(Some(*r)),
      _ => Ty::Boolean(None),
    }
  }
}

/// How `op` is written.
pub(super) fn hir_op_text(op: &hir::BinaryOp) -> String {
  crate::typed_hir::BinaryOp::from(op).to_string()
}
