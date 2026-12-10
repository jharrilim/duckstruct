use super::*;

impl TyCheck {
  pub(super) fn infer_object(
    &mut self,
    scope: &mut Scope,
    fields: &FxIndexMap<String, DatabaseIdx>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let mut tys: FxIndexMap<String, Ty> = FxIndexMap::default();
    let mut typed_fields: FxIndexMap<String, TypedDatabaseIdx> = FxIndexMap::default();

    for (field, expr) in fields.iter() {
      let expr = self.infer_expr(scope, expr, module_map);
      let ty = self.ty_db.expr(&expr).ty();

      tys.insert(field.clone(), ty);
      typed_fields.insert(field.clone(), expr);
    }
    self.ty_db.alloc(TypedExpr::Object {
      fields: typed_fields,
      ty: Ty::Object(Some(tys)),
    })
  }

  pub(super) fn infer_array(
    &mut self,
    scope: &mut Scope,
    vals: &[DatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let (vals, tys): (Vec<TypedDatabaseIdx>, Vec<Ty>) = vals
      .iter()
      .map(|val| {
        let val = self.infer_expr(scope, val, module_map);
        let val_ty = self.ty_db.expr(&val).ty();
        (val, val_ty)
      })
      .unzip();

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
    let expr_ty = self.ty_db.expr(&expr).ty();
    let ty = self.unary_ty(op, expr_ty, ast);
    self.ty_db.alloc(TypedExpr::Unary {
      op: op.into(),
      expr,
      ty,
    })
  }

  /// The type of `<op> expr` given its type, splitting a union as `binary_ty` does.
  fn unary_ty(&mut self, op: &hir::UnaryOp, expr_ty: Ty, ast: &ast::expr::UnaryExpr) -> Ty {
    if let Ty::Union(members) = expr_ty {
      let results: Vec<Ty> = members
        .into_iter()
        .map(|m| self.unary_ty(op, m, ast))
        .collect();
      if results.iter().any(|t| matches!(t, Ty::Generic)) {
        return Ty::Generic;
      }
      return Ty::union(results);
    }
    match op {
      hir::UnaryOp::Neg => match expr_ty {
        Ty::Number(Some(n)) => Ty::Number(Some(-n)),
        Ty::Number(None) => Ty::Number(None),
        // Not known yet (a parameter called with an unknown argument): decided at runtime.
        Ty::Generic => Ty::Generic,
        Ty::Error => Ty::Error,
        Ty::Void => {
          self.push_no_value(ast.span());
          Ty::Error
        }
        _ => {
          self.diagnostics.push_labeled(
            "type::operand",
            format!("cannot negate a `{}`", expr_ty.written()),
            ast.span(),
            "`-` needs a `number`".to_string(),
          );
          Ty::Error
        }
      },
      hir::UnaryOp::Not => match expr_ty {
        Ty::Boolean(Some(b)) => Ty::Boolean(Some(!b)),
        Ty::Boolean(None) => Ty::Boolean(None),
        Ty::Number(Some(n)) => Ty::Boolean(Some(n == 0.0)),
        Ty::Number(None) => Ty::Boolean(None),
        Ty::String(Some(s)) => Ty::Boolean(Some(s.is_empty())),
        Ty::String(None) => Ty::Boolean(None),
        Ty::Array(_) => Ty::Boolean(Some(false)),
        Ty::Object(_) => Ty::Boolean(Some(false)),
        Ty::Instance(_) => Ty::Boolean(None),
        Ty::Generic => Ty::Boolean(None),
        Ty::Error => Ty::Error,
        Ty::Void => {
          self.push_no_value(ast.span());
          Ty::Error
        }
        _ => {
          self.diagnostics.push_labeled(
            "type::operand",
            format!("cannot apply `!` to a `{}`", expr_ty.written()),
            ast.span(),
            format!("this is a `{}`", expr_ty.written()),
          );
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
    let lhs_hir = *lhs_idx;
    let lhs_idx = self.infer_expr(scope, lhs_idx, module_map);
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
    let (lhs, rhs) = self.ty_db.exprs2(&lhs_idx, &rhs_idx);
    let lhs_ty = lhs.ty();
    let rhs_ty = rhs.ty();
    if matches!(lhs_ty, Ty::Void) || matches!(rhs_ty, Ty::Void) {
      let side = if matches!(lhs_ty, Ty::Void) { ast.lhs() } else { ast.rhs() };
      self.push_no_value(side.map(|e| e.span()).unwrap_or_else(|| ast.span()));
      return self.ty_db.alloc(TypedExpr::Binary { op: op.into(), lhs: lhs_idx, rhs: rhs_idx, ty: Ty::Error });
    }
    let ty = self.binary_ty(op, lhs_ty, rhs_ty, ast);
    self.ty_db.alloc(TypedExpr::Binary { op: op.into(), lhs: lhs_idx, rhs: rhs_idx, ty })
  }

  /// A value that doesn't exist used as one: the result of `print` and similar.
  fn push_no_value(&mut self, span: TextRange) {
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
  fn binary_ty(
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
          results.push(self.binary_ty(op, l.clone(), r, ast));
        }
      }
      if results.iter().any(|t| matches!(t, Ty::Generic)) {
        return Ty::Generic;
      }
      return Ty::union(results);
    }
    match op {
      hir::BinaryOp::Add => match (lhs_ty, rhs_ty) {
        (Ty::Number(Some(lhs)), Ty::Number(Some(rhs))) => Ty::Number(Some(lhs + rhs)),
        (Ty::Number(_), Ty::Generic) => Ty::Number(None),
        (Ty::Generic, Ty::Number(_)) => Ty::Number(None),
        (Ty::Number(_), Ty::Number(_)) => Ty::Number(None),
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::String(Some(lhs + &rhs)),
        (Ty::String(_), Ty::Generic) => Ty::String(None),
        (Ty::Generic, Ty::String(_)) => Ty::String(None),
        (Ty::String(_), Ty::String(_)) => Ty::String(None),
        (Ty::Array(ArrayTy::Elements(lhs)), Ty::Array(ArrayTy::Elements(rhs))) => {
          Ty::array_elements([lhs, rhs].concat())
        }
        (Ty::Array(lhs), Ty::Array(rhs)) => Ty::array_of(
          lhs.element().join(&rhs.element()).unwrap_or(Ty::Generic),
        ),
        _ => Ty::Generic,
      },
      hir::BinaryOp::Sub => match (lhs_ty, rhs_ty) {
        (Ty::Number(Some(lhs)), Ty::Number(Some(rhs))) => Ty::Number(Some(lhs - rhs)),
        (Ty::Number(_), Ty::Generic) => Ty::Number(None),
        (Ty::Generic, Ty::Number(_)) => Ty::Number(None),
        (Ty::Number(_), Ty::Number(_)) => Ty::Number(None),
        _ => Ty::Generic,
      },
      hir::BinaryOp::Mul => match (lhs_ty, rhs_ty) {
        (Ty::Number(Some(lhs)), Ty::Number(Some(rhs))) => Ty::Number(Some(lhs * rhs)),
        (Ty::Number(_), Ty::Generic) => Ty::Number(None),
        (Ty::Generic, Ty::Number(_)) => Ty::Number(None),
        (Ty::Number(_), Ty::Number(_)) => Ty::Number(None),
        _ => Ty::Generic,
      },
      hir::BinaryOp::Div => match (lhs_ty, rhs_ty) {
        (Ty::Number(Some(lhs)), Ty::Number(Some(rhs))) => Ty::Number(Some(lhs / rhs)),
        (Ty::Number(_), Ty::Generic) => Ty::Number(None),
        (Ty::Generic, Ty::Number(_)) => Ty::Number(None),
        (Ty::Number(_), Ty::Number(_)) => Ty::Number(None),
        _ => Ty::Generic,
      },
      hir::BinaryOp::Eq => match (lhs_ty, rhs_ty) {
        (Ty::Number(Some(lhs)), Ty::Number(Some(rhs))) => Ty::Boolean(Some(lhs == rhs)),
        (Ty::Number(_), Ty::Number(_)) => Ty::Boolean(None),
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::Boolean(Some(lhs == rhs)),
        (Ty::String(_), Ty::String(_)) => Ty::Boolean(None),
        (Ty::Boolean(Some(lhs)), Ty::Boolean(Some(rhs))) => Ty::Boolean(Some(lhs == rhs)),
        (Ty::Array(ArrayTy::Elements(lhs)), Ty::Array(ArrayTy::Elements(rhs))) => {
          Ty::Boolean(Some(lhs == rhs))
        }
        (Ty::Array(_), Ty::Array(_)) => Ty::Boolean(None),
        (Ty::Function { ret: Some(lhs), .. }, Ty::Function { ret: Some(rhs), .. }) => Ty::Boolean(Some(lhs == rhs)),
        (Ty::Function { ret: None, .. }, Ty::Function { ret: None, .. }) => Ty::Boolean(None),
        (Ty::Instance(a), Ty::Instance(b)) => Ty::Boolean(Some(a == b)),
        // An unknown side might hold anything, so equality can't be decided yet.
        (Ty::Generic, _) | (_, Ty::Generic) => Ty::Boolean(None),
        _ => Ty::Boolean(Some(false)),
      },
      hir::BinaryOp::Neq => match (lhs_ty, rhs_ty) {
        (Ty::Number(Some(lhs)), Ty::Number(Some(rhs))) => Ty::Boolean(Some(lhs != rhs)),
        (Ty::Number(_), Ty::Number(_)) => Ty::Boolean(None),
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::Boolean(Some(lhs != rhs)),
        (Ty::String(_), Ty::String(_)) => Ty::Boolean(None),
        (Ty::Boolean(Some(lhs)), Ty::Boolean(Some(rhs))) => Ty::Boolean(Some(lhs != rhs)),
        (Ty::Array(ArrayTy::Elements(lhs)), Ty::Array(ArrayTy::Elements(rhs))) => {
          Ty::Boolean(Some(lhs != rhs))
        }
        (Ty::Array(_), Ty::Array(_)) => Ty::Boolean(None),
        (Ty::Function { ret: Some(lhs), .. }, Ty::Function { ret: Some(rhs), .. }) => Ty::Boolean(Some(lhs != rhs)),
        (Ty::Function { ret: None, .. }, Ty::Function { ret: None, .. }) => Ty::Boolean(None),
        (Ty::Instance(a), Ty::Instance(b)) => Ty::Boolean(Some(a != b)),
        (Ty::Generic, _) | (_, Ty::Generic) => Ty::Boolean(None),
        _ => Ty::Boolean(Some(true)),
      },
      hir::BinaryOp::Lt => match (lhs_ty, rhs_ty) {
        (Ty::Number(Some(lhs)), Ty::Number(Some(rhs))) => Ty::Boolean(Some(lhs < rhs)),
        (Ty::Number(_), Ty::Number(_)) => Ty::Boolean(None),
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::Boolean(Some(lhs < rhs)),
        (Ty::String(_), Ty::String(_)) => Ty::Boolean(None),
        _ => Ty::Boolean(None),
      },
      hir::BinaryOp::Lte => match (lhs_ty, rhs_ty) {
        (Ty::Number(Some(lhs)), Ty::Number(Some(rhs))) => Ty::Boolean(Some(lhs <= rhs)),
        (Ty::Number(_), Ty::Number(_)) => Ty::Boolean(None),
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::Boolean(Some(lhs <= rhs)),
        (Ty::String(_), Ty::String(_)) => Ty::Boolean(None),
        _ => Ty::Boolean(None),
      },
      hir::BinaryOp::Gt => match (lhs_ty, rhs_ty) {
        (Ty::Number(Some(lhs)), Ty::Number(Some(rhs))) => Ty::Boolean(Some(lhs > rhs)),
        (Ty::Number(_), Ty::Number(_)) => Ty::Boolean(None),
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::Boolean(Some(lhs > rhs)),
        (Ty::String(_), Ty::String(_)) => Ty::Boolean(None),
        _ => Ty::Boolean(None),
      },
      hir::BinaryOp::And | hir::BinaryOp::Or => self.logical_ty(op, &lhs_ty, &rhs_ty, ast),
      hir::BinaryOp::Gte => match (lhs_ty, rhs_ty) {
        (Ty::Number(Some(lhs)), Ty::Number(Some(rhs))) => Ty::Boolean(Some(lhs >= rhs)),
        (Ty::Number(_), Ty::Number(_)) => Ty::Boolean(None),
        (Ty::String(Some(lhs)), Ty::String(Some(rhs))) => Ty::Boolean(Some(lhs >= rhs)),
        (Ty::String(_), Ty::String(_)) => Ty::Boolean(None),
        _ => Ty::Boolean(None),
      },
    }
  }

  /// `&&` and `||` take booleans (or values not known yet) and short-circuit, so a known
  /// left side can decide the result on its own: `false && x` is false, `true || x` true.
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
      _ => Ty::Boolean(None),
    }
  }
}
