//! Whether evaluating a typed expression can have side effects.
//!
//! The type checker computes values at compile time where it can (`1 + 2` has type
//! `Number(Some(3.0))`), and code generators replace such expressions with the value. That
//! is only safe when evaluating the expression does nothing else: `f noisy() { print("hi"); 1 }`
//! has a known result, but `noisy()` must still print. [`TyCheck::is_pure`] says when
//! replacing is safe.

use crate::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{Ty, TypedExpr, TypedStmt},
  TyCheck,
};

impl TyCheck {
  /// True when evaluating `idx` has no side effects, so it can be replaced by its
  /// compile-time value. Conservative: calls the checker couldn't follow into a body
  /// (builtins like `print`, recursive calls, dynamic method calls) count as impure.
  pub fn is_pure(&self, idx: &TypedDatabaseIdx) -> bool {
    match self.ty_db.expr(idx) {
      TypedExpr::Number { .. }
      | TypedExpr::String { .. }
      | TypedExpr::Bytes { .. }
      | TypedExpr::Boolean { .. }
      | TypedExpr::VariableRef { .. }
      | TypedExpr::FunctionParameter { .. }
      | TypedExpr::StructConstructor { .. }
      // Defining a function runs nothing.
      | TypedExpr::FunctionDef(_) => true,
      // Waiting on work, or doing it: never folded away.
      TypedExpr::Unresolved | TypedExpr::Error | TypedExpr::Await { .. } | TypedExpr::Sync { .. } | TypedExpr::Try { .. } | TypedExpr::Break { .. } => false,
      TypedExpr::Array { vals, .. } => vals.iter().flatten().all(|v| self.is_pure(v)),
      TypedExpr::Binary { lhs, rhs, .. } => self.is_pure(lhs) && self.is_pure(rhs),
      TypedExpr::Unary { expr, .. } => self.is_pure(expr),
      TypedExpr::Is { subject, .. } => self.is_pure(subject),
      TypedExpr::Match { subject, cases, .. } => {
        self.is_pure(subject) && cases.iter().all(|c| self.is_pure(&c.body))
      }
      TypedExpr::Block { stmts, .. } => stmts.iter().all(|s| match s {
        TypedStmt::Expr(e) | TypedStmt::VariableDef { value: e, .. } => self.is_pure(e),
        _ => true,
      }),
      TypedExpr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => self.is_pure(condition) && self.is_pure(then_branch) && self.is_pure(else_branch),
      TypedExpr::Object { fields, .. } | TypedExpr::StructInstance { fields, .. } => {
        fields.values().all(|v| self.is_pure(v))
      }
      TypedExpr::ObjectFieldAccess { object, .. } => self.is_pure(object),
      TypedExpr::Index { array, index, .. } => self.is_pure(array) && self.is_pure(index),
      TypedExpr::Range { start, end, .. } => self.is_pure(start) && self.is_pure(end),
      TypedExpr::Interpolated { parts, .. } => parts.iter().all(|p| self.is_pure(p)),
      TypedExpr::ArrayElement { array, .. }
      | TypedExpr::ArrayElementFromEnd { array, .. }
      | TypedExpr::ArrayRest { array, .. } => {
        self.is_pure(array)
      }
      TypedExpr::For {
        iterable,
        where_clause,
        acc_init,
        body,
        ..
      } => {
        self.is_pure(iterable)
          && where_clause.iter().all(|w| self.is_pure(w))
          && acc_init.iter().all(|a| self.is_pure(a))
          && self.is_pure(body)
      }
      // It may never end.
      TypedExpr::While { .. } => false,
      TypedExpr::DynamicMethodCall { .. } => false,
      TypedExpr::FunctionCall { def, args, ret, .. } => {
        if !args.iter().all(|a| self.is_pure(a)) {
          return false;
        }
        match self.ty_db.expr(def) {
          // Built-in methods on arrays (`.length()`, `.push(x)`) only compute a value.
          TypedExpr::ObjectFieldAccess { object, .. }
            if matches!(self.ty_db.expr(object).ty(), Ty::Array(_)) =>
          {
            self.is_pure(object)
          }
          // Otherwise `ret` is the callee's body as inferred for this call, when the
          // checker followed the call into it. A builtin (`print`), a recursive call or a
          // call it stopped inlining has a placeholder there instead.
          _ => match self.ty_db.expr(ret) {
            TypedExpr::VariableRef { .. } | TypedExpr::Unresolved => false,
            _ => self.is_pure(ret),
          },
        }
      }
    }
  }
}
