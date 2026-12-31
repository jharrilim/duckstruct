//! Whether evaluating a typed expression can have side effects.
//!
//! The type checker computes values at compile time where it can (`1 + 2` has type
//! `Number(Some(3.0))`), and code generators replace such expressions with the value. That
//! is only safe when evaluating the expression does nothing else: `f noisy() { print("hi"); 1 }`
//! has a known result, but `noisy()` must still print. [`TyCheck::is_pure`] says when
//! replacing is safe.

use crate::typed_hir::HostOp;
use crate::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{
    ArrayTy, BinaryOp, Num, Ty, TypedCaseStep, TypedExpr, TypedMatchCase, TypedStmt, UnaryOp,
    NEGATE,
  },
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
      TypedExpr::Tuple { vals, .. } => vals.iter().all(|v| self.is_pure(v)),
      TypedExpr::Map { entries, .. } => {
        entries.iter().all(|(k, v)| self.is_pure(k) && self.is_pure(v))
      }
      TypedExpr::Binary { op, lhs, rhs, ty } => {
        self.is_pure(lhs)
          && self.is_pure(rhs)
          && !self.may_stop(op, rhs, ty)
          && !self.may_be_own_operator(op.operator(), lhs)
      }
      // Negating an integer is taking it from 0, which may not fit.
      TypedExpr::Unary { op, expr, ty } => {
        let negates = matches!(op, UnaryOp::Neg);
        self.is_pure(expr)
          && !(negates && (may_be_unknown_integer(ty) || self.may_be_own_operator(Some(NEGATE), expr)))
      }
      TypedExpr::Is { subject, .. } => self.is_pure(subject),
      TypedExpr::Unsafe { body, .. } => self.is_pure(body),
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
      TypedExpr::OpenObject { base, fields, .. } => {
        self.is_pure(base) && fields.values().all(|v| self.is_pure(v))
      }
      TypedExpr::ObjectFieldAccess { object, .. } => self.is_pure(object),
      // One out of range stops the program.
      TypedExpr::Index { array, index, .. } => {
        self.is_pure(array) && self.is_pure(index) && self.is_index_in_range(array, index)
      }
      TypedExpr::Range { start, end, .. } => self.is_pure(start) && self.is_pure(end),
      TypedExpr::Interpolated { parts, .. } => parts
        .iter()
        .all(|p| self.is_pure(p) && !self.may_have_own_text(&self.ty_db.expr(p).ty())),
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
          && acc_init.iter().all(|a| self.is_pure(a))
          && match self.ty_db.worked_out(idx) {
            // What ran for each element: `x * 2` fits for each of `[1, 2]`, though it may
            // not for any `x`.
            Some(steps) => steps.iter().all(|s| self.is_pure(s)),
            None => where_clause.iter().all(|w| self.is_pure(w)) && self.is_pure(body),
          }
      }
      // It may never end.
      TypedExpr::While { .. } => false,
      // Closing is there for what it does.
      TypedExpr::Closing { .. } => false,
      // What C does isn't known.
      TypedExpr::Foreign { .. } | TypedExpr::CMemory { .. } => false,
      // Nor what the browser does, or has when it's asked again.
      TypedExpr::Host { op, .. } => matches!(op, HostOp::Global(_)),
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
              .is_some_and(|f| self.is_pure_function(f)),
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
          // call it stopped inlining has a placeholder there instead. So has one that goes by the
          // types its function is written with: that's as its definition is.
          _ => match self.ty_db.expr(ret) {
            TypedExpr::Unresolved if self.is_by_types(def, ret) => self.is_pure_function(def),
            TypedExpr::VariableRef { .. } | TypedExpr::Unresolved => false,
            _ => self.is_pure(ret),
          },
        }
      }
    }
  }

  /// Whether calling the function `f`, whatever it's given, only computes its result: its body as
  /// checked on its own is pure. One that comes back to itself (a trait's method through a call on its
  /// fields, say) isn't counted as pure.
  fn is_pure_function(&self, f: &TypedDatabaseIdx) -> bool {
    let TypedExpr::FunctionDef(def) = self.ty_db.expr(f) else {
      return false;
    };
    if !self.pure_functions_in_progress.borrow_mut().insert(*f) {
      return false;
    }
    let pure = self.is_pure(&def.body);
    self.pure_functions_in_progress.borrow_mut().remove(f);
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

  /// Whether `op` with `rhs` on its right, giving a `ty`, may stop the program: arithmetic
  /// on integers does when its result doesn't fit or it divides by zero, a shift when its
  /// amount is out of range. A known result
  /// was worked out, so it did neither.
  fn may_stop(&self, op: &BinaryOp, rhs: &TypedDatabaseIdx, ty: &Ty) -> bool {
    match op {
      BinaryOp::Add | BinaryOp::Sub | BinaryOp::Mul => may_be_unknown_integer(ty),
      // By a known number, only 0 does, and -1 (the smallest integer by it doesn't fit).
      BinaryOp::Div | BinaryOp::Rem => {
        let divides = matches!(
          self.ty_db.expr(rhs).ty(),
          Ty::Number(_, Some(Num::Int(n))) if n != 0 && n != -1
        );
        !divides && may_be_unknown_integer(ty)
      }
      // An amount out of range stops it: a known one in range was checked.
      BinaryOp::Shl | BinaryOp::Shr => {
        !matches!(self.ty_db.expr(rhs).ty(), Ty::Number(_, Some(_))) && may_be_unknown_integer(ty)
      }
      BinaryOp::BitAnd
      | BinaryOp::BitOr
      | BinaryOp::BitXor
      | BinaryOp::Eq
      | BinaryOp::Neq
      | BinaryOp::Lt
      | BinaryOp::Lte
      | BinaryOp::Gt
      | BinaryOp::Gte
      | BinaryOp::And
      | BinaryOp::Or => false,
    }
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

/// Whether a value of type `ty` may be an integer that isn't known: one of a type not known
/// either may be.
fn may_be_unknown_integer(ty: &Ty) -> bool {
  ty.each().iter().any(|m| match m {
    Ty::Number(t, None) => !t.is_float(),
    Ty::Number(_, Some(_)) | Ty::String(_) | Ty::Bytes(_) | Ty::Array(_) | Ty::Boolean(_) => false,
    _ => true,
  })
}

#[cfg(test)]
mod tests {
  use super::*;

  /// Whether the value of `let a`, the last definition of `source`, is pure. `n` is an
  /// `i32` and `x` an `f64`, neither known.
  fn pure(source: &str) -> bool {
    let source = format!(
      "let n = while s < 7 |0| |s| s + 1\nlet x = while s < 7.5 |0.5| |s| s + 1.0\n{}",
      source
    );
    let parse = parser::parse(&source);
    assert!(parse.errors.is_empty(), "parse errors: {:?}", parse.errors);
    let root = ast::Root::cast(parse.syntax()).expect("root");
    let mut tycheck = TyCheck::new(hir::lower(root));
    tycheck.infer();
    assert!(
      !tycheck.diagnostics.has_errors(),
      "{:?}",
      tycheck.diagnostics.items()
    );
    let value = tycheck.ty_db.definition("a").expect("a definition").value();
    tycheck.is_pure(value)
  }

  #[test]
  fn integer_arithmetic_not_worked_out_may_stop_the_program() {
    for op in [
      "n + 1", "n - 1", "n * 2", "10 / n", "10 % n", "n / -1", "-n",
    ] {
      assert!(!pure(&format!("let a = {}", op)), "{}", op);
    }
    assert!(!pure("f g(m) { let unused = m * 2; 3 }\nlet a = g(n)"));
  }

  #[test]
  fn arithmetic_that_cannot_fail_is_pure() {
    for op in [
      "1 + 2",
      "-3",
      "n / 2",
      "n % 2 == 0",
      "n < 3",
      "x + 1.0",
      "x / 0.0",
      "-x",
      "\"n: \" + n",
    ] {
      assert!(pure(&format!("let a = {}", op)), "{}", op);
    }
  }

  /// A loop over known elements is as pure as what it does for each of them.
  #[test]
  fn loops_worked_out_are_judged_by_each_element() {
    assert!(pure("let a = for i in [1, 2] i * 2"));
    assert!(pure("let a = for i in [1, 2] |0| |acc| acc + i"));
    assert!(pure("let a = for i in [1, 2] where i + 1 > 2 i"));
    assert!(!pure("let a = for i in [1, 2] { let unused = i * n; i }"));
    assert!(!pure("let a = for i in [1, 2] i * n"));
  }
}
