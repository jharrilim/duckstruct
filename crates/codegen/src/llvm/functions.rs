//! Naming function versions (one per combination of argument kinds and, for closures,
//! captured kinds), and finding what a lambda captures. Lowering (`mir::lower`) decides
//! which versions exist.

use std::collections::HashSet;

use tycheck::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{FunctionDef, TypedCaseStep, TypedExpr, TypedMatchCase, TypedStmt},
};

use super::{Kind, LlvmGenerator};

impl<'tycheck> LlvmGenerator<'tycheck> {
  /// Names an expression refers to (variables, parameters) that aren't its own, including inside nested
  /// lambdas. A lambda captures the ones that are locals where it is created. (It may give one that is its
  /// own, where a function uses a name its block gives further down.)
  pub(crate) fn referenced_names(&self, idx: &TypedDatabaseIdx, out: &mut HashSet<String>) {
    let mut visit = |i: &TypedDatabaseIdx| self.referenced_names(i, out);
    match self.tycheck.ty_db.expr(idx) {
      TypedExpr::VariableRef { var, .. } => {
        out.insert(var.clone());
      }
      TypedExpr::FunctionParameter { name, .. } => {
        out.insert(name.clone());
      }
      // From the last statement to the first: a name is the block's from where it's given one.
      TypedExpr::Block { stmts, .. } => {
        let mut names = HashSet::new();
        let mut functions = Vec::new();
        for st in stmts.iter().rev() {
          match st {
            TypedStmt::Expr(e) => self.referenced_names(e, &mut names),
            TypedStmt::VariableDef { name, value, .. } => {
              names.remove(name);
              self.referenced_names(value, &mut names);
            }
            // (By its body: its name is the block's own, also before it.)
            TypedStmt::FunctionDef { name, value, .. } => {
              functions.push(name);
              match self.tycheck.ty_db.expr(value) {
                TypedExpr::FunctionDef(fd) => self.names_in_function(fd, &mut names),
                _ => self.referenced_names(value, &mut names),
              }
            }
            _ => {}
          }
        }
        for name in functions {
          names.remove(name);
        }
        out.extend(names);
      }
      TypedExpr::For {
        binding,
        iterable,
        where_clause,
        acc_init,
        fold_acc,
        fold_index,
        body,
        ..
      } => {
        visit(iterable);
        acc_init.iter().for_each(visit);
        let mut names = HashSet::new();
        for inside in where_clause.iter().chain([body]) {
          self.referenced_names(inside, &mut names);
        }
        for own in [Some(binding), fold_acc.as_ref(), fold_index.as_ref()] {
          own.map(|own| names.remove(own));
        }
        out.extend(names);
      }
      TypedExpr::While {
        condition,
        state,
        init,
        body,
        ..
      } => {
        init.iter().for_each(visit);
        let mut names = HashSet::new();
        for inside in [condition, body] {
          self.referenced_names(inside, &mut names);
        }
        state.as_ref().map(|own| names.remove(own));
        out.extend(names);
      }
      TypedExpr::Match { subject, cases, .. } => {
        visit(subject);
        for case in cases {
          out.extend(self.names_in_case(case));
        }
      }
      // A trait's method: not by its name, and it has what it uses itself.
      TypedExpr::FunctionDef(_) if self.tycheck.is_method(idx) => {}
      // A named function (called by name, as the checker records calls) is referred to by
      // its name too: a lambda calling a function defined in its block captures it.
      TypedExpr::FunctionDef(fd) => {
        if let Some(name) = &fd.name {
          out.insert(name.clone());
          // One of the program's own functions uses no local of any other.
          if self.is_top_level(name, fd) {
            return;
          }
        }
        self.names_in_function(fd, out);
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

  /// `referenced_names` of a `match` case, but for those its pattern gives.
  fn names_in_case(&self, case: &TypedMatchCase) -> HashSet<String> {
    let mut names = HashSet::new();
    for inside in case.guard.iter().chain([&case.body]) {
      self.referenced_names(inside, &mut names);
    }
    // (From the last step to the first, as a block's statements.)
    for step in case.steps.iter().rev() {
      match step {
        TypedCaseStep::Let(stmt) => {
          if let TypedStmt::VariableDef { name, .. } = stmt {
            names.remove(name);
          }
          self.referenced_names(stmt.value(), &mut names);
        }
        TypedCaseStep::Check(check) | TypedCaseStep::Is { check, .. } => {
          self.referenced_names(check, &mut names)
        }
      }
    }
    for literal in &case.literals {
      self.referenced_names(literal, &mut names);
    }
    if let Some(binding) = &case.binding {
      names.remove(binding);
    }
    names
  }

  /// `referenced_names` of a function's body, but for its parameters.
  fn names_in_function(&self, def: &FunctionDef, out: &mut HashSet<String>) {
    let mut names = HashSet::new();
    self.referenced_names(&def.body, &mut names);
    out.extend(
      names
        .into_iter()
        .filter(|n| !def.params.contains_key(n.as_str())),
    );
  }

  /// Whether `def`, called `name`, is defined at the top of a file.
  fn is_top_level(&self, name: &str, def: &FunctionDef) -> bool {
    matches!(
      self.tycheck.ty_db.definition_expr(name),
      Some(TypedExpr::FunctionDef(top)) if std::ptr::eq(top, def)
    )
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
    if !self.is_top_level(name, def) {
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
