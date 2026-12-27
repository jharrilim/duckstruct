//! What a declared `Set<T>` says of the literals a set is made from: `let s: Set<u8> =
//! [2, 1].to_set()` is a set of `u8`s, as `let xs: [u8] = [2, 1]` is an array of them. The
//! type is worked out before the value is checked, and given to its array literals: once
//! `to_set`'s body has been checked with them, they're what they are.

use super::methods::MethodTarget;
use super::*;

/// An array literal a set is made from, and how many arrays the set itself is in (`[[1]
/// .to_set()]`, 1), where a type is wanted.
type SetLiteral = (DatabaseIdx, usize);

impl TyCheck {
  /// `value` is written where a `ty` is wanted.
  pub(super) fn want_written(
    &mut self,
    value: &DatabaseIdx,
    ty: &hir::ty::TypeExpr,
    module_map: Option<&ModuleMap<'_>>,
  ) {
    let wanted = self.resolve_quietly(ty, module_map);
    self.want_any_number(value, &wanted);
    // (Only something generic has a channel of what the call says.)
    if matches!(
      self.hir_db.get_expr(value),
      Expr::FunctionCall { .. }
        | Expr::Array { .. }
        | Expr::Block { .. }
        | Expr::Conditional { .. }
        | Expr::Match { .. }
        | Expr::Tuple { .. }
    ) {
      let wanted = match self.resolve_quietly(ty, module_map) {
        Ty::Task(ty) => *ty,
        ty => ty,
      };
      if self.has_channel(&wanted, module_map) {
        self.want_result(value, &wanted, &mut Vec::new());
      }
    }
    let literals = self.set_literals(value);
    if !literals.is_empty() {
      // (An async function's body gives its task's value.)
      match self.resolve_quietly(ty, module_map) {
        Ty::Task(ty) => self.want(&literals, &ty),
        ty => self.want(&literals, &ty),
      };
    }
  }

  /// `value` is wanted to be a `ty`.
  pub(super) fn want_type(
    &mut self,
    value: &DatabaseIdx,
    ty: &Ty,
    module_map: Option<&ModuleMap<'_>>,
  ) {
    self.want_any_number(value, ty);
    if self.has_channel(ty, module_map) {
      self.want_result(value, ty, &mut Vec::new());
    }
    let literals = self.set_literals(value);
    self.want(&literals, ty);
  }

  /// What a call of `callee` wants of its arguments, for those being checked. Returns the
  /// literals that were given a type, for [`TyCheck::unwant`]: the same call can be of
  /// another function when it's checked again (a parameter's).
  pub(super) fn want_arguments(
    &mut self,
    scope: &Scope,
    callee_hir: &DatabaseIdx,
    callee: TypedDatabaseIdx,
    args: &[DatabaseIdx],
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Vec<DatabaseIdx> {
    let literals: Vec<Vec<SetLiteral>> = args.iter().map(|a| self.set_literals(a)).collect();
    let calls = |a: &DatabaseIdx| matches!(self.hir_db.get_expr(a), Expr::FunctionCall { .. });
    // What may put numbers of different types together.
    let makes = |a: &DatabaseIdx| {
      !matches!(
        self.hir_db.get_expr(a),
        Expr::Number { .. }
          | Expr::String { .. }
          | Expr::VariableRef { .. }
          | Expr::ObjectFieldAccess { .. }
          | Expr::Interpolated { .. }
          | Expr::Boolean { .. }
      )
    };
    let any = |of: &dyn Fn(&DatabaseIdx) -> bool| args.iter().any(of);
    if literals.iter().all(Vec::is_empty) && !any(&calls) && !any(&makes) {
      return Vec::new();
    }
    let params = self.wanted_by(scope, callee_hir, callee, args.len(), module_map);
    let mut given = Vec::new();
    for (i, (literals, written)) in literals.iter().zip(ast.arguments()).enumerate() {
      let param = match &written.name {
        Some(token) => params
          .iter()
          .find(|(n, _)| n.as_deref() == Some(token.text())),
        None => params.get(i),
      };
      if let Some((_, ty)) = param {
        given.extend(self.want(literals, ty));
        given.extend(self.want_any_number(&args[i], ty));
        if self.has_channel(ty, module_map) {
          self.want_result(&args[i], ty, &mut given);
        }
      }
    }
    given
  }

  pub(super) fn unwant(&mut self, given: Vec<DatabaseIdx>) {
    for literal in given {
      self.wanted_elements.remove(&literal);
      self.wanted_results.remove(&literal);
      self.holds_any_number.remove(&literal);
    }
  }

  /// The parameters of what `callee` calls (but a method's receiver), with their names where
  /// they have one: none if it isn't known.
  fn wanted_by(
    &mut self,
    scope: &Scope,
    callee_hir: &DatabaseIdx,
    callee: TypedDatabaseIdx,
    count: usize,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Vec<(Option<String>, Ty)> {
    let unnamed = |params: Vec<Ty>| params.into_iter().map(|t| (None, t)).collect();
    if let TypedExpr::ObjectFieldAccess { object, field, .. } = self.ty_db.expr(&callee) {
      let (object, field) = (*object, field.clone());
      let receiver = self.ty_db.expr(&object).ty();
      // Another set of what this one holds.
      if self.set_element(&receiver).is_some() && takes_a_set(&field) {
        return vec![(None, receiver)];
      }
      return match self.resolve_method(scope, object, &field, count, module_map) {
        MethodTarget::StaticTrait {
          impl_fn,
          include_receiver,
        } => {
          let mut params = self.params_wanted(impl_fn);
          if include_receiver && !params.is_empty() {
            params.remove(0);
          }
          params
        }
        MethodTarget::Field(function) => self.params_wanted(function),
        MethodTarget::Builtin { params, .. }
        | MethodTarget::TraitSignature { params, .. }
        | MethodTarget::FieldSignature { params, .. } => unnamed(params),
        _ => Vec::new(),
      };
    }
    if let Expr::VariableRef { var, .. } = self.hir_db.get_expr(callee_hir) {
      // One defined further down, or whose own body this is.
      if let Some(later) = scope.without_definition(var) {
        let value = match later.pending.as_ref().map(|p| &p.stmt) {
          Some(Stmt::FunctionDef { value, .. } | Stmt::VariableDef { value, .. }) => Some(*value),
          Some(_) => None,
          None => self
            .defining
            .iter()
            .rev()
            .find(|(n, ..)| n == var)
            .map(|(_, _, value)| *value),
        };
        let Some(Expr::Function {
          params,
          param_types,
          ..
        }) = value.map(|v| self.hir_db.get_expr(&v).clone())
        else {
          return Vec::new();
        };
        return params
          .into_iter()
          .zip(param_types)
          .map(|(name, ty)| {
            let ty = ty.map_or(Ty::Generic, |t| self.resolve_quietly(&t, module_map));
            (Some(name), ty)
          })
          .collect();
      }
    }
    let function = self.referent_of(scope, callee).unwrap_or(callee);
    match self.ty_db.expr(&function).ty() {
      Ty::Function { params, .. }
        if !matches!(self.ty_db.expr(&function), TypedExpr::FunctionDef(_)) =>
      {
        unnamed(params)
      }
      _ => self.params_wanted(function),
    }
  }

  fn params_wanted(&self, function: TypedDatabaseIdx) -> Vec<(Option<String>, Ty)> {
    match self.ty_db.expr(&function) {
      TypedExpr::FunctionDef(f) => f
        .params
        .iter()
        .map(|(name, param)| (Some(name.clone()), self.ty_db.expr(param).ty()))
        .collect(),
      _ => Vec::new(),
    }
  }

  /// `ty` as a type, saying nothing of what's wrong with it: that's said where it's checked.
  fn resolve_quietly(&mut self, ty: &hir::ty::TypeExpr, module_map: Option<&ModuleMap<'_>>) -> Ty {
    let reported = self.diagnostics.bundle.items.len();
    let ty = self.resolve_type(ty, module_map);
    self.diagnostics.bundle.items.truncate(reported);
    ty
  }

  /// Gives `literals`, of a value wanted to be a `ty`, the number type its sets hold.
  /// Returns those given one.
  fn want(&mut self, literals: &[SetLiteral], ty: &Ty) -> Vec<DatabaseIdx> {
    let mut given = Vec::new();
    for (literal, depth) in literals {
      let mut wanted = vec![ty.clone()];
      for _ in 0..*depth {
        wanted = wanted
          .iter()
          .flat_map(Ty::members)
          .filter_map(|t| match t {
            Ty::Array(a) => Some(a.element()),
            _ => None,
          })
          .collect();
      }
      let element = wanted
        .iter()
        .flat_map(Ty::members)
        .find_map(|t| self.set_element(&t));
      if let Some(element) = element {
        self.wanted_elements.insert(*literal, element);
        given.push(*literal);
      }
    }
    given
  }

  /// What a set of type `ty` holds, if it's a set of a number type, or of tuples with one:
  /// `number` is any.
  fn set_element(&self, ty: &Ty) -> Option<Ty> {
    fn has_number(ty: &Ty) -> bool {
      match ty {
        Ty::Number(t, _) => !matches!(t, NumTy::Any),
        Ty::Tuple(tys) => tys.iter().any(has_number),
        _ => false,
      }
    }
    match ty {
      Ty::Instance(name, args, _) if name.as_str() == self.hir_db.prelude_name("Set") => {
        args.first().filter(|t| has_number(t)).cloned()
      }
      _ => None,
    }
  }

  /// The array literals that `value`, if it's a set (or an array of them), is made from.
  fn set_literals(&self, value: &DatabaseIdx) -> Vec<SetLiteral> {
    let mut out = Vec::new();
    self.collect_set_literals(value, 0, &mut out);
    out
  }

  fn collect_set_literals(&self, value: &DatabaseIdx, depth: usize, out: &mut Vec<SetLiteral>) {
    let is_array = |e: &DatabaseIdx| matches!(self.hir_db.get_expr(e), Expr::Array { .. });
    match self.hir_db.get_expr(value) {
      Expr::Array { vals, .. } => vals
        .iter()
        .for_each(|v| self.collect_set_literals(v, depth + 1, out)),
      Expr::Conditional {
        then_branch,
        else_branch,
        ..
      } => {
        self.collect_set_literals(then_branch, depth, out);
        self.collect_set_literals(else_branch, depth, out);
      }
      Expr::Match { cases, .. } => cases
        .iter()
        .for_each(|c| self.collect_set_literals(&c.body, depth, out)),
      Expr::Block { stmts, .. } => {
        if let Some(Stmt::Expr(last)) = stmts.last() {
          self.collect_set_literals(last, depth, out);
        }
      }
      Expr::Unsafe { body, .. } => self.collect_set_literals(body, depth, out),
      Expr::FunctionCall { func, args, .. } => match self.hir_db.get_expr(func) {
        // `[2, 1].to_set()`, and what's made from one.
        Expr::ObjectFieldAccess { object, field, .. } => {
          if field == "to_set" && args.is_empty() && is_array(object) {
            out.push((*object, depth));
          } else if gives_a_set(field) {
            self.collect_set_literals(object, depth, out);
            if takes_a_set(field) {
              args
                .iter()
                .for_each(|a| self.collect_set_literals(a, depth, out));
            }
          }
        }
        // `Set::of([2, 1])`.
        Expr::PathRef { path, .. } => self.collect_set_of(&path.join("::"), args, depth, out),
        Expr::VariableRef { var, .. } => self.collect_set_of(var, args, depth, out),
        _ => {}
      },
      _ => {}
    }
  }

  fn collect_set_of(
    &self,
    function: &str,
    args: &[DatabaseIdx],
    depth: usize,
    out: &mut Vec<SetLiteral>,
  ) {
    let of_a_set = function
      .strip_suffix("::of")
      .is_some_and(|set| set == self.hir_db.prelude_name("Set"));
    if let (true, [xs]) = (of_a_set, args) {
      if matches!(self.hir_db.get_expr(xs), Expr::Array { .. }) {
        out.push((*xs, depth));
      }
    }
  }
}

/// Whether a set's method `name` gives a set of what it holds.
fn gives_a_set(name: &str) -> bool {
  matches!(
    name,
    "add" | "remove" | "union" | "intersect" | "difference"
  )
}

/// Whether a set's method `name` takes another set.
fn takes_a_set(name: &str) -> bool {
  matches!(name, "union" | "intersect" | "difference" | "is_subset")
}
