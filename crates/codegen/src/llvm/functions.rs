//! Naming function versions (one per combination of argument kinds and, for closures,
//! captured kinds), and finding what a lambda captures. Lowering (`mir::lower`) decides
//! which versions exist.

use tycheck::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{FunctionDef, TypedExpr, TypedStmt},
};

use super::{Kind, LlvmGenerator};

impl<'tycheck> LlvmGenerator<'tycheck> {
  /// Names a function body refers to (variables, parameters), including inside nested
  /// lambdas. A lambda captures the ones that are locals where it is created.
  pub(crate) fn referenced_names(
    &self,
    idx: &TypedDatabaseIdx,
    out: &mut std::collections::HashSet<String>,
  ) {
    let mut visit = |i: &TypedDatabaseIdx| self.referenced_names(i, out);
    match self.tycheck.ty_db.expr(idx) {
      TypedExpr::VariableRef { var, .. } => {
        out.insert(var.clone());
      }
      TypedExpr::FunctionParameter { name, .. } => {
        out.insert(name.clone());
      }
      TypedExpr::Array { vals, .. } => vals.iter().flatten().for_each(visit),
      TypedExpr::Binary { lhs, rhs, .. } => {
        visit(lhs);
        visit(rhs);
      }
      TypedExpr::Unary { expr, .. }
      | TypedExpr::Await { expr, .. }
      | TypedExpr::Sync { expr, .. } => visit(expr),
      TypedExpr::Is { subject, .. } => visit(subject),
      TypedExpr::Match { subject, cases, .. } => {
        visit(subject);
        for case in cases {
          visit(&case.body);
        }
      }
      TypedExpr::Block { stmts, .. } => {
        for st in stmts {
          match st {
            TypedStmt::Expr(e) | TypedStmt::VariableDef { value: e, .. } => visit(e),
            _ => {}
          }
        }
      }
      // A named function (called by name, as the checker records calls) is referred to by
      // its name too: a lambda calling a function defined in its block captures it.
      TypedExpr::FunctionDef(fd) => {
        if let Some(name) = &fd.name {
          out.insert(name.clone());
        }
        self.referenced_names(&fd.body, out);
      }
      TypedExpr::FunctionCall { def, args, .. } => {
        // A call through a variable holding a function value calls what it holds.
        if let Some(var) = self.tycheck.calls_through_variables.get(idx) {
          visit(var);
        }
        visit(def);
        args.iter().for_each(visit);
      }
      TypedExpr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => {
        visit(condition);
        visit(then_branch);
        visit(else_branch);
      }
      TypedExpr::Object { fields, .. } => fields.values().for_each(visit),
      TypedExpr::ObjectFieldAccess { object, .. } => visit(object),
      TypedExpr::ArrayElement { array, .. }
      | TypedExpr::ArrayElementFromEnd { array, .. }
      | TypedExpr::ArrayRest { array, .. } => visit(array),
      TypedExpr::Index { array, index, .. } => {
        visit(array);
        visit(index);
      }
      TypedExpr::Interpolated { parts, .. } => parts.iter().for_each(&mut visit),
      TypedExpr::Range { start, end, .. } => {
        visit(start);
        visit(end);
      }
      TypedExpr::DynamicMethodCall { receiver, args, .. } => {
        visit(receiver);
        args.iter().for_each(visit);
      }
      TypedExpr::For {
        iterable,
        where_clause,
        acc_init,
        body,
        ..
      } => {
        visit(iterable);
        where_clause.iter().for_each(&mut visit);
        acc_init.iter().for_each(&mut visit);
        visit(body);
      }
      TypedExpr::While {
        condition,
        init,
        body,
        ..
      } => {
        init.iter().for_each(&mut visit);
        visit(condition);
        visit(body);
      }
      _ => {}
    }
  }

  /// `closure`, if it captured anything (a closure that didn't is called like a plain
  /// function).
  pub(crate) fn capturing(&self, closure: Option<usize>) -> Option<usize> {
    closure.filter(|id| !self.func_shape(*id).captures.is_empty())
  }

  /// The LLVM name of `name`'s version for `arg_kinds` (and, for a closure that captured
  /// something, its function shape): `f_name`, `f_name__sn`, `f_name__k3__n`, ...
  pub(crate) fn version_name(
    &self,
    name: &str,
    def: &FunctionDef,
    closure: Option<usize>,
    arg_kinds: &[Kind],
  ) -> String {
    let mut base = format!("f_{}", name.replace('-', "_"));
    // Trait impl methods aren't top-level definitions and can share a name with one (or
    // with each other), so tell them apart by where they are defined.
    let is_top_level = matches!(
      self.tycheck.ty_db.definition_expr(name),
      Some(TypedExpr::FunctionDef(top)) if std::ptr::eq(top, def)
    );
    if !is_top_level {
      base = format!("{}_impl{}", base, u32::from(def.body.into_raw()));
    }
    if let Some(id) = closure {
      base = format!("{}__k{}", base, id);
    }
    if arg_kinds.iter().all(|k| *k == Kind::Number) {
      base
    } else {
      format!(
        "{}__{}",
        base,
        arg_kinds.iter().map(|k| k.code()).collect::<String>()
      )
    }
  }
}
