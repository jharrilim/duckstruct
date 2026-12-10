//! Type tests (`x is number`) and narrowing: inside `if x is T { ... } else { ... }`, `x`
//! has the part of its type that fits `T` in the first branch and the rest in the second.

use hir::ty::TypeExpr;

use super::*;
use crate::typed_hir::TypeTest;

impl TyCheck {
  /// `subject is ty`.
  pub(super) fn infer_is(
    &mut self,
    scope: &mut Scope,
    subject: &DatabaseIdx,
    ty: &TypeExpr,
    ast: &ast::expr::IsExpr,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let subject = self.infer_expr(scope, subject, module_map);
    let resolved = self.resolve_type(ty, module_map);
    let Some(test) = self.type_test(&resolved) else {
      self.diagnostics.push_error(
        "type::type_test",
        format!(
          "`{}` can't be tested with `is`: test for number, string, boolean, array, object, a struct or a trait",
          resolved
        ),
        ast.span(),
      );
      return self.ty_db.alloc(TypedExpr::Error);
    };
    let subject_ty = self.ty_db.expr(&subject).ty();
    let answers: Vec<Option<bool>> = subject_ty
      .members()
      .iter()
      .map(|m| self.test_member(m, &test))
      .collect();
    let ty = if answers.iter().all(|a| *a == Some(true)) {
      Ty::Boolean(Some(true))
    } else if answers.iter().all(|a| *a == Some(false)) {
      Ty::Boolean(Some(false))
    } else {
      Ty::Boolean(None)
    };
    if let TypeTest::Struct(name) = &test {
      self.tested_structs.insert(name.clone());
    }
    self.ty_db.alloc(TypedExpr::Is { subject, test, ty })
  }

  /// The test a written type stands for, if it can be checked at runtime.
  fn type_test(&self, ty: &Ty) -> Option<TypeTest> {
    Some(match ty {
      Ty::Number(None) => TypeTest::Number,
      Ty::String(None) => TypeTest::String,
      Ty::Boolean(None) => TypeTest::Boolean,
      Ty::Array(ArrayTy::Of(elem)) if matches!(**elem, Ty::Generic) => TypeTest::Array,
      Ty::Object(None) => TypeTest::Object,
      Ty::Instance(name) => TypeTest::Struct(name.clone()),
      Ty::Trait(name) => TypeTest::Trait(name.clone()),
      _ => return None,
    })
  }

  /// Whether a value of type `member` passes `test`: `Some` when the type decides it,
  /// `None` when only the value can (an unknown type, a trait-typed value tested for a
  /// struct).
  pub(super) fn test_member(&self, member: &Ty, test: &TypeTest) -> Option<bool> {
    match (member, test) {
      (Ty::Generic | Ty::Error, _) => None,
      (Ty::Trait(t), TypeTest::Trait(u)) if t == u => Some(true),
      (Ty::Trait(_), _) => None,
      (Ty::Object(_), TypeTest::Trait(_)) => None,
      (m, TypeTest::Trait(name)) => Some(self.implements(m, name)),
      (Ty::Number(_), TypeTest::Number)
      | (Ty::String(_), TypeTest::String)
      | (Ty::Boolean(_), TypeTest::Boolean)
      | (Ty::Array(_), TypeTest::Array)
      | (Ty::Object(_) | Ty::Instance(_), TypeTest::Object) => Some(true),
      (Ty::Instance(a), TypeTest::Struct(b)) => Some(a == b),
      _ => Some(false),
    }
  }

  /// `subject_ty` narrowed by `test`: what it can be when the test passes, and when it
  /// fails. A member the type can't decide (an unknown type) is the tested type in the
  /// first and itself in the second.
  pub(super) fn narrow(&self, subject_ty: &Ty, test: &TypeTest) -> (Ty, Ty) {
    let mut passes = Vec::new();
    let mut fails = Vec::new();
    for m in subject_ty.members() {
      match self.test_member(&m, test) {
        Some(true) => passes.push(m),
        Some(false) => fails.push(m),
        None => {
          passes.push(test.ty());
          fails.push(m);
        }
      }
    }
    (Ty::union(passes), Ty::union(fails))
  }

  /// If `condition` is `x is T` with `x` a variable: the variable's name, and its type in
  /// each branch.
  pub(super) fn narrowing_of(
    &self,
    condition_hir: &DatabaseIdx,
    condition: &TypedDatabaseIdx,
  ) -> Option<(String, Ty, Ty)> {
    let Expr::Is { subject, .. } = self.hir_db.get_expr(condition_hir) else {
      return None;
    };
    let Expr::VariableRef { var, .. } = self.hir_db.get_expr(subject) else {
      return None;
    };
    let TypedExpr::Is {
      subject: typed_subject,
      test,
      ..
    } = self.ty_db.expr(condition)
    else {
      return None;
    };
    let (then_ty, else_ty) = self.narrow(&self.ty_db.expr(typed_subject).ty(), test);
    Some((var.clone(), then_ty, else_ty))
  }

  /// Infer `branch` with `narrowed`, if any, binding its variable to its narrowed type.
  pub(super) fn infer_narrowed_branch(
    &mut self,
    scope: &mut Scope,
    branch: &DatabaseIdx,
    narrowed: Option<(&str, &Ty)>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let Some((var, ty)) = narrowed else {
      return self.infer_expr(scope, branch, module_map);
    };
    scope.push_frame();
    let binding = self.ty_db.alloc(TypedExpr::VariableRef {
      var: var.to_string(),
      ty: ty.clone(),
    });
    scope.define(var.to_string(), binding);
    let typed = self.infer_expr(scope, branch, module_map);
    scope.pop_frame();
    typed
  }
}
