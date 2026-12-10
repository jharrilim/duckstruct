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
    if matches!(resolved, Ty::Error) {
      // An unknown type name, already reported.
      return self.ty_db.alloc(TypedExpr::Error);
    }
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

  /// What `condition` says about variables' types: in the branch taken when it's true,
  /// and in the one taken when it's false. Type tests on variables combine through `!`,
  /// `&&` and `||`.
  pub(super) fn narrowings(
    &self,
    condition_hir: &DatabaseIdx,
    condition: &TypedDatabaseIdx,
  ) -> Narrowings {
    let hir_db = Rc::clone(&self.hir_db);
    match (hir_db.get_expr(condition_hir), self.ty_db.expr(condition)) {
      (
        Expr::Is { subject, .. },
        TypedExpr::Is {
          subject: typed_subject,
          test,
          ..
        },
      ) => {
        let Expr::VariableRef { var, .. } = hir_db.get_expr(subject) else {
          return Narrowings::default();
        };
        let (passes, fails) = self.narrow(&self.ty_db.expr(typed_subject).ty(), test);
        Narrowings {
          then: vec![(var.clone(), passes)],
          otherwise: vec![(var.clone(), fails)],
        }
      }
      (
        Expr::Unary {
          op: hir::UnaryOp::Not,
          expr,
          ..
        },
        TypedExpr::Unary { expr: typed, .. },
      ) => {
        let inner = self.narrowings(expr, typed);
        Narrowings {
          then: inner.otherwise,
          otherwise: inner.then,
        }
      }
      (
        Expr::Binary {
          op: op @ (hir::BinaryOp::And | hir::BinaryOp::Or),
          lhs,
          rhs,
          ..
        },
        TypedExpr::Binary {
          lhs: typed_lhs,
          rhs: typed_rhs,
          ..
        },
      ) => {
        let l = self.narrowings(lhs, typed_lhs);
        let r = self.narrowings(rhs, typed_rhs);
        // `a && b` is true when both are, so both sides' facts hold; it's false when
        // either is, so only what both sides' failures allow. `||` is the reverse. The
        // right side was checked with the left's facts, so its own come after them.
        if matches!(op, hir::BinaryOp::And) {
          Narrowings {
            then: [l.then, r.then].concat(),
            otherwise: either(&l.otherwise, &r.otherwise),
          }
        } else {
          Narrowings {
            then: either(&l.then, &r.then),
            otherwise: [l.otherwise, r.otherwise].concat(),
          }
        }
      }
      _ => Narrowings::default(),
    }
  }

  /// Infer `expr` with `bindings` (variables and their narrowed types) in scope.
  pub(super) fn infer_narrowed(
    &mut self,
    scope: &mut Scope,
    expr: &DatabaseIdx,
    bindings: &[(String, Ty)],
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    if bindings.is_empty() {
      return self.infer_expr(scope, expr, module_map);
    }
    scope.push_frame();
    for (var, ty) in bindings {
      let binding = self.ty_db.alloc(TypedExpr::VariableRef {
        var: var.clone(),
        ty: ty.clone(),
      });
      scope.define(var.clone(), binding);
    }
    let typed = self.infer_expr(scope, expr, module_map);
    scope.pop_frame();
    typed
  }
}

/// Variables' types where a condition is true (`then`) and where it's false
/// (`otherwise`). A variable may appear more than once; the last entry is the most
/// precise.
#[derive(Default)]
pub(super) struct Narrowings {
  pub then: Vec<(String, Ty)>,
  pub otherwise: Vec<(String, Ty)>,
}

/// The variables narrowed in both `a` and `b`, each with what either allows.
fn either(a: &[(String, Ty)], b: &[(String, Ty)]) -> Vec<(String, Ty)> {
  let last = |facts: &[(String, Ty)], var: &str| {
    facts
      .iter()
      .rev()
      .find(|(v, _)| v == var)
      .map(|(_, t)| t.clone())
  };
  let mut out: Vec<(String, Ty)> = Vec::new();
  for (var, _) in a {
    if out.iter().any(|(v, _)| v == var) {
      continue;
    }
    if let (Some(x), Some(y)) = (last(a, var), last(b, var)) {
      out.push((var.clone(), Ty::union([x, y])));
    }
  }
  out
}
