//! Whether evaluating a typed expression can have side effects.
//!
//! The type checker computes values at compile time where it can (`1 + 2` has type
//! `Number(Some(3.0))`), and code generators replace such expressions with the value. That
//! is only safe when evaluating the expression does nothing else: `f noisy() { print("hi"); 1 }`
//! has a known result, but `noisy()` must still print. [`TyCheck::is_pure`] says when
//! replacing is safe.

use crate::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{ArrayTy, Ty, TypedCaseStep, TypedExpr, TypedMatchCase, TypedStmt},
  TyCheck,
};

impl TyCheck {
  /// True when evaluating `idx` has no side effects and can't stop the program, so it can be
  /// replaced by its compile-time value. Conservative: calls the checker couldn't follow into a body
  /// (builtins like `print`, recursive calls) count as impure, as do dynamic method calls but
  /// those of a trait's method on structs whose every implementation of it is pure.
  pub fn is_pure(&self, idx: &TypedDatabaseIdx) -> bool {
    self.ty_db.is_pure(idx, || self.work_out_pure(idx))
  }

  fn work_out_pure(&self, idx: &TypedDatabaseIdx) -> bool {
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
      TypedExpr::Map { entries, .. } => {
        entries.iter().all(|(k, v)| self.is_pure(k) && self.is_pure(v))
      }
      TypedExpr::Binary { lhs, rhs, .. } => self.is_pure(lhs) && self.is_pure(rhs),
      TypedExpr::Unary { expr, .. } => self.is_pure(expr),
      TypedExpr::Is { subject, .. } => self.is_pure(subject),
      // A conversion can't fail: `as` wraps, and a flexible number was checked to fit.
      TypedExpr::Cast { expr, .. } => self.is_pure(expr),
      TypedExpr::Match { subject, cases, .. } => {
        self.is_pure(subject) && cases.iter().all(|c| self.is_pure_case(c))
      }
      TypedExpr::Block { stmts, .. } => stmts.iter().all(|s| self.is_pure_stmt(s)),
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
      // One out of range stops the program.
      TypedExpr::Index { array, index, .. } => {
        self.is_pure(array) && self.is_pure(index) && self.is_index_in_range(array, index)
      }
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
      // Closing is there for what it does.
      TypedExpr::Closing { .. } => false,
      TypedExpr::DynamicMethodCall {
        receiver,
        method,
        args,
        trait_name: Some(trait_name),
        ..
      } => {
        self.is_pure(receiver)
          && args.iter().all(|a| self.is_pure(a))
          && self.ty_db.expr(receiver).ty().each().iter().all(|m| match m {
            Ty::Instance(name, .., None) => self
              .trait_impl_methods
              .get(&(trait_name.clone(), name.to_string(), method.clone()))
              .is_some_and(|f| self.is_pure_method(f)),
            _ => false,
          })
      }
      TypedExpr::DynamicMethodCall { .. } => false,
      TypedExpr::FunctionCall { def, args, ret, ty } => {
        let callee = self.ty_db.callee(idx);
        if !args.iter().chain(&callee).all(|a| self.is_pure(a)) {
          return false;
        }
        match self.ty_db.expr(def) {
          // Built-in methods (`.length()`, `.push(x)`) only compute a value. (A trait's
          // method on one of these is called as the function it is, not as a field.) But
          // an array holding a number that isn't a byte stops the program at `to_bytes`,
          // so that has to have been worked out.
          TypedExpr::ObjectFieldAccess { object, field, .. }
            if matches!(
              self.ty_db.expr(object).ty(),
              Ty::Array(_) | Ty::String(_) | Ty::Bytes(_) | Ty::Map(..)
            ) =>
          {
            let may_stop = field == "to_bytes" && matches!(self.ty_db.expr(object).ty(), Ty::Array(_));
            self.is_pure(object) && (!may_stop || ty.has_value())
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

  /// Whether calling the trait method implementation `f`, whatever it's given, only computes
  /// its result: its body as checked on its own is pure. One that comes back to itself
  /// (through a call on its fields, say) isn't counted as pure.
  fn is_pure_method(&self, f: &TypedDatabaseIdx) -> bool {
    let TypedExpr::FunctionDef(def) = self.ty_db.expr(f) else {
      return false;
    };
    if !self.pure_methods_in_progress.borrow_mut().insert(*f) {
      return false;
    }
    let pure = self.is_pure(&def.body);
    self.pure_methods_in_progress.borrow_mut().remove(f);
    pure
  }

  fn is_pure_stmt(&self, stmt: &TypedStmt) -> bool {
    match stmt {
      TypedStmt::Expr(e) | TypedStmt::VariableDef { value: e, .. } => self.is_pure(e),
      // Makes the methods that use the block's names, for calls outside it too.
      TypedStmt::ImplDef { methods, .. } => !methods.iter().any(|m| self.uses_block_names(m)),
      _ => true,
    }
  }

  /// A `match` case: its pattern's parts and guard are evaluated to see whether it matches.
  fn is_pure_case(&self, case: &TypedMatchCase) -> bool {
    case.steps.iter().all(|step| match step {
      TypedCaseStep::Let(stmt) => self.is_pure_stmt(stmt),
      TypedCaseStep::Check(check) | TypedCaseStep::Is { check, .. } => self.is_pure(check),
    }) && case.guard.iter().all(|g| self.is_pure(g))
      && self.is_pure(&case.body)
  }

  /// Whether `array[index]` is known to be an element, however the program runs.
  fn is_index_in_range(&self, array: &TypedDatabaseIdx, index: &TypedDatabaseIdx) -> bool {
    let length = match self.ty_db.expr(array).ty() {
      Ty::Array(ArrayTy::Elements(elems)) => elems.len(),
      Ty::Bytes(Some(bytes)) => bytes.len(),
      _ => return false,
    };
    match self.ty_db.expr(index).ty() {
      Ty::Number(_, Some(crate::typed_hir::Num::Int(i))) => i >= 0 && i < length as i128,
      _ => false,
    }
  }
}
