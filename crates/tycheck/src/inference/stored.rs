//! Functions that are put where a type says what they're called with: a struct's field
//! (`Kept { by: f(x) = x * 2.5 }`, with `by: f(i32): i32`), an argument that holds one
//! (`Option::Some(f(x) = ...)` for an `Option<f(i32): i32>`), or the value of a `let` or a function
//! that says its type.
//!
//! A call through one of those goes by the written type, and doesn't look into the function. One
//! that leaves out its parameters' types fits any, so it's checked for the written ones where it's put.

use super::*;

/// How deep in a value functions are looked for.
const MOST_DEEP: usize = 8;

impl TyCheck {
  /// Whether each function that `value` is or holds does for the type `wanted` of the place it's put
  /// in. What's wrong in a body is reported. That it gives something else is for the caller to say.
  pub(super) fn stored_functions_do(
    &mut self,
    scope: &Scope,
    value: TypedDatabaseIdx,
    wanted: &Ty,
    module_map: Option<&ModuleMap<'_>>,
  ) -> bool {
    self.stored_do(scope, value, wanted, module_map, 0)
  }

  fn stored_do(
    &mut self,
    scope: &Scope,
    value: TypedDatabaseIdx,
    wanted: &Ty,
    module_map: Option<&ModuleMap<'_>>,
    depth: usize,
  ) -> bool {
    let holds_function = wanted.any_part(&|part| matches!(part, Ty::Function { .. }));
    if depth > MOST_DEEP || !holds_function {
      return true;
    }
    // What a block comes to, and what a name stands for.
    let mut at = self.value_of(value);
    if let TypedExpr::VariableRef { .. } = self.ty_db.expr(&at) {
      match self.referent_of(scope, at).filter(|def| *def != at) {
        Some(def) => at = self.value_of(def),
        None => return true,
      }
    }
    // (Each is looked at, as what's wrong in any of them is said.)
    let mut all_do = true;
    let parts = self.stored_parts(at, wanted, module_map);
    if !parts.is_empty() {
      for (part, ty) in parts {
        all_do &= self.stored_do(scope, part, &ty, module_map, depth + 1);
      }
      return all_do;
    }
    // (One of several types is a function of one of those, and which may not be known.)
    let Ty::Function { params, ret } = wanted else {
      return true;
    };
    // (Nothing's known of a parameter, say, but its type.)
    for def in self.function_defs_of(scope, at, 0).unwrap_or_default() {
      all_do &= self.does_for(scope, def, params, ret.as_deref(), module_map);
    }
    all_do
  }

  /// The parts of `value` that functions may be in, each with the type its place has in a `wanted`.
  fn stored_parts(
    &self,
    value: TypedDatabaseIdx,
    wanted: &Ty,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Vec<(TypedDatabaseIdx, Ty)> {
    match self.ty_db.expr(&value) {
      TypedExpr::Conditional {
        then_branch,
        else_branch,
        ..
      } => vec![
        (*then_branch, wanted.clone()),
        (*else_branch, wanted.clone()),
      ],
      TypedExpr::Match { cases, .. } => {
        let bodies = cases.iter().map(|case| (case.body, wanted.clone()));
        bodies.collect()
      }
      TypedExpr::Array {
        vals: Some(vals), ..
      } => match one_of(wanted, |ty| matches!(ty, Ty::Array(_))) {
        Some(Ty::Array(ArrayTy::Of(element))) => {
          vals.iter().map(|val| (*val, (**element).clone())).collect()
        }
        Some(Ty::Array(ArrayTy::Elements(elements))) => {
          vals.iter().copied().zip(elements.iter().cloned()).collect()
        }
        _ => Vec::new(),
      },
      TypedExpr::Map { entries, .. } => match one_of(wanted, |ty| matches!(ty, Ty::Map(..))) {
        Some(Ty::Map(_, of)) => entries
          .iter()
          .map(|(_, val)| (*val, (**of).clone()))
          .collect(),
        _ => Vec::new(),
      },
      TypedExpr::Tuple { vals, .. } => match one_of(wanted, |ty| matches!(ty, Ty::Tuple(_))) {
        Some(Ty::Tuple(tys)) => vals.iter().copied().zip(tys.iter().cloned()).collect(),
        _ => Vec::new(),
      },
      TypedExpr::Object { fields, .. } => match one_of(wanted, |ty| matches!(ty, Ty::Object(_))) {
        Some(Ty::Object(Some(tys))) => {
          let given = tys
            .iter()
            .filter_map(|(name, ty)| Some((*fields.get(name)?, ty.clone())));
          given.collect()
        }
        _ => Vec::new(),
      },
      TypedExpr::StructInstance { name, fields, .. } => {
        let is_it = |ty: &Ty| matches!(ty, Ty::Instance(of, ..) if **of == **name);
        let Some(Ty::Instance(_, args, _)) = one_of(wanted, is_it) else {
          return Vec::new();
        };
        // What its type parameters stand for here. A field that names none was checked where the
        // struct was made.
        let params = self.params_of(name, module_map);
        let bindings: FxIndexMap<String, Ty> =
          params.into_iter().zip(args.iter().cloned()).collect();
        let declared = self.struct_fields_of(name, module_map).unwrap_or_default();
        let of_params = (declared.iter()).filter(|(_, ty)| Self::mentions_param(ty));
        let given = of_params
          .filter_map(|(field, ty)| Some((*fields.get(field)?, Self::substitute(ty, &bindings))));
        given.collect()
      }
      _ => Vec::new(),
    }
  }

  /// Reports what's wrong with a call, with arguments of types `arg_tys`, of the function `callee` comes to,
  /// if that's known to be one that can't take them. (Where it may be another, that may be why it's called.)
  pub(super) fn report_called(
    &mut self,
    scope: &Scope,
    callee: TypedDatabaseIdx,
    arg_tys: &[Ty],
    module_map: Option<&ModuleMap<'_>>,
  ) {
    if let Some([def]) = self.function_defs_of(scope, callee, 0).as_deref() {
      self.result_or_errors(scope, *def, arg_tys, module_map);
    }
  }

  /// Whether the function `def`, called with arguments of the types `params`, gives a `wanted`.
  fn does_for(
    &mut self,
    scope: &Scope,
    def: TypedDatabaseIdx,
    params: &[Ty],
    wanted: Option<&Ty>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> bool {
    let TypedExpr::FunctionDef(FunctionDef { params: own, .. }) = self.ty_db.expr(&def) else {
      return true;
    };
    // One that says what it takes was checked for that where it's written. And a type that leaves
    // something out doesn't say what to check it for.
    let is_said = own.values().all(|p| self.annotated_params.contains(p));
    let is_open = |ty: &Ty| ty.has_unknown() || Self::mentions_param(ty);
    if is_said || params.iter().any(is_open) {
      return true;
    }
    let reported = self.diagnostics.bundle.items.len();
    let errors = self.diagnostics.errors_found;
    let gives = self.result_or_errors(scope, def, params, module_map);
    // It's called later, when what it uses may have a value: that's no mistake here.
    let found = &self.diagnostics.bundle.items[reported..];
    if found
      .iter()
      .any(|d| d.code == "type::used_before_definition")
    {
      self.diagnostics.bundle.items.truncate(reported);
      self.diagnostics.errors_found = errors;
      return true;
    }
    match (gives, wanted) {
      // (Not worked out, or reported already.)
      (None | Some(Ty::Error), _) | (_, None) => true,
      (Some(gives), Some(wanted)) => self.conforms(&gives, wanted, module_map),
    }
  }
}

/// The one of `ty`'s types that's as `is` says, if only one is.
fn one_of(ty: &Ty, is: impl Fn(&Ty) -> bool) -> Option<&Ty> {
  let mut those = ty.each().iter().filter(|member| is(member));
  those.next().filter(|_| those.next().is_none())
}
