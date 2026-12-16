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
      TypedExpr::Block { stmts, .. } => {
        for st in stmts {
          match st {
            TypedStmt::Expr(e) | TypedStmt::VariableDef { value: e, .. } => visit(e),
            // (By its body: its name is the block's own.)
            TypedStmt::FunctionDef { value, .. } => match self.tycheck.ty_db.expr(value) {
              TypedExpr::FunctionDef(fd) => visit(&fd.body),
              _ => visit(value),
            },
            _ => {}
          }
        }
      }
      // A trait's method: not by its name, and it has what it uses itself.
      TypedExpr::FunctionDef(_) if self.tycheck.is_method(idx) => {}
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
        match self.tycheck.calls_through_variables.get(idx) {
          Some(var) => visit(var),
          None => visit(def),
        }
        args.iter().for_each(visit);
      }
      // Everything else: what it's made of. (A walk of its own once missed `?`, so a
      // closure using a parameter only inside one didn't capture it.)
      other => other.children().iter().for_each(visit),
    }
  }

  /// `closure`, if it captured anything (a closure that didn't is called like a plain
  /// function).
  pub(crate) fn capturing(&self, closure: Option<usize>) -> Option<usize> {
    closure.filter(|id| !self.func_shape(*id).captures.is_empty())
  }

  /// The LLVM name of `name`'s version for `arg_kinds` (and, for a closure that captured
  /// something, its function shape): `f_name`, `f_name__sn`, `f_name__kc…__n`, ... A
  /// function that isn't a top-level one is told apart by where it's written
  /// (`f_lambda_impl…`, see `site_label`).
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
      base = format!("{}_impl{}", base, self.site_label(def));
    }
    if let Some(id) = closure {
      base = format!("{}__k{}", base, self.code(Kind::Func(id)));
    }
    if arg_kinds.iter().all(|k| *k == Kind::Number) {
      base
    } else {
      format!(
        "{}__{}",
        base,
        arg_kinds.iter().map(|k| self.code(*k)).collect::<String>()
      )
    }
  }
}
