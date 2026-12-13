use super::*;
use diagnostics::Diagnostic;

impl TyCheck {
  pub(super) fn receiver_type_key(ty: &Ty) -> Option<String> {
    match ty {
      Ty::Instance(name, _) => Some(name.clone()),
      Ty::Number(_) => Some("number".to_string()),
      Ty::String(_) => Some("string".to_string()),
      Ty::Boolean(_) => Some("boolean".to_string()),
      Ty::Array(_) => Some("array".to_string()),
      Ty::Object(_) => Some("object".to_string()),
      _ => None,
    }
  }

  pub(super) fn is_allowed_trait_impl_target(&self, scope: &Scope, for_type: &str) -> bool {
    const PRIMITIVES: &[&str] = &["number", "string", "boolean", "array", "object"];
    if PRIMITIVES.contains(&for_type) {
      return true;
    }
    // An enum: each of its variants.
    if self.struct_names.contains(for_type) || self.enum_variants.contains_key(for_type) {
      return true;
    }
    scope
      .def(for_type)
      .is_some_and(|idx| matches!(self.ty_db.expr(&idx), TypedExpr::StructConstructor { .. }))
  }

  pub(super) fn validate_trait_impl(
    &mut self,
    scope: &mut Scope,
    trait_name: &str,
    for_type: &str,
    methods: &[hir::stmt::ImplMethod],
    module_map: Option<&ModuleMap<'_>>,
  ) {
    let fallback_span = methods
      .first()
      .and_then(|m| match self.hir_db.get_expr(&m.value) {
        Expr::Function { ast, .. } => Some(ast.span()),
        _ => None,
      })
      .unwrap_or_else(|| TextRange::empty(TextSize::from(0)));
    let impl_key = (trait_name.to_string(), for_type.to_string());
    if self.impl_registry.contains(&impl_key) {
      self.diagnostics.push_labeled(
        "type::duplicate_impl",
        format!("`{for_type}` already implements `{trait_name}`"),
        fallback_span,
        "a second implementation".to_string(),
      );
      return;
    }
    self.impl_registry.insert(impl_key);
    // An impl for an enum is one for each of its variants (each a struct at runtime).
    let targets: Vec<String> = match self.enum_variants.get(for_type) {
      Some(variants) => variants.clone(),
      None => vec![for_type.to_string()],
    };
    for target in &targets {
      self
        .impl_registry
        .insert((trait_name.to_string(), target.clone()));
    }

    if !self.is_allowed_trait_impl_target(scope, for_type) {
      self.diagnostics.push(
        Diagnostic::error(
          "type::impl_target",
          format!("cannot implement `{trait_name}` for `{for_type}`"),
          fallback_span,
        )
        .with_primary_label(format!("`{for_type}` is not a struct or a primitive type"))
        .with_help("implement traits for structs, `number`, `string` or `boolean`".to_string()),
      );
      return;
    }

    let Some(required_methods) = self.trait_requirements.get(trait_name).cloned() else {
      self.diagnostics.push_labeled(
        "type::undefined",
        format!("cannot find trait `{trait_name}` in this scope"),
        fallback_span,
        "in this impl".to_string(),
      );
      return;
    };

    let mut impl_signatures = FxIndexMap::default();
    let mut method_spans: FxIndexMap<String, TextRange> = FxIndexMap::default();
    let mut impl_method_idxs = FxIndexMap::default();
    for method in methods {
      let (type_params, params, param_types, ret, body, ast) =
        match self.hir_db.get_expr(&method.value).clone() {
          Expr::Function {
            name: _,
            type_params,
            params,
            param_types,
            ret,
            body,
            ast,
          } => (type_params, params, param_types, ret, body, ast),
          _ => continue,
        };
      // The impl inherits the trait's annotations where it doesn't write its own; where
      // both annotate, they must agree.
      let (param_types, ret) =
        self.merge_trait_annotations(trait_name, &method.name, &params, param_types, ret, &ast);
      let fn_idx = self.infer_function(
        scope,
        &Some(method.name.clone()),
        &type_params,
        &params,
        &param_types,
        &ret,
        &body,
        &ast,
        module_map,
      );
      impl_signatures.insert(method.name.clone(), params.len());
      method_spans.insert(method.name.clone(), ast.span());
      impl_method_idxs.insert(method.name.clone(), fn_idx);
    }

    for (required_name, required_arity) in required_methods {
      let mut valid_for_dispatch = false;
      match impl_signatures.get(&required_name) {
        Some(arity) if *arity == required_arity => {
          valid_for_dispatch = true;
        }
        Some(arity) => {
          let n = |k: usize| format!("{} parameter{}", k, if k == 1 { "" } else { "s" });
          self.diagnostics.push_labeled(
            "type::arity",
            format!(
              "method `{required_name}` takes {}, but `{trait_name}` declares it with {}",
              n(*arity),
              n(required_arity)
            ),
            method_spans
              .get(&required_name)
              .copied()
              .unwrap_or(fallback_span),
            format!("expected {}, found {}", n(required_arity), arity),
          );
        }
        None => {
          self.diagnostics.push(
            Diagnostic::error(
              "type::missing_method",
              format!("the impl of `{trait_name}` for `{for_type}` is missing `{required_name}`"),
              fallback_span,
            )
            .with_primary_label(format!("`{required_name}` isn't defined in this impl"))
            .with_help(format!(
              "`{trait_name}` requires `{required_name}`: add `f {required_name}(...) {{ ... }}`"
            )),
          );
        }
      }
      if valid_for_dispatch {
        if let Some(fn_idx) = impl_method_idxs.get(&required_name) {
          for target in &targets {
            self.trait_impl_methods.insert(
              (
                trait_name.to_string(),
                target.clone(),
                required_name.clone(),
              ),
              *fn_idx,
            );
          }
        }
      }
    }
  }

  pub(super) fn make_dynamic_method_call(
    &mut self,
    receiver: TypedDatabaseIdx,
    method: &str,
    args: &[TypedDatabaseIdx],
  ) -> TypedDatabaseIdx {
    self.ty_db.alloc(TypedExpr::DynamicMethodCall {
      receiver,
      method: method.to_string(),
      args: args.to_vec(),
      ty: Ty::Generic,
    })
  }

  /// Returns impl function index and whether to inject the receiver as arg0.
  pub(super) fn lookup_static_trait_method(
    &self,
    receiver_ty: &Ty,
    method: &str,
    arg_count: usize,
  ) -> Option<(TypedDatabaseIdx, bool)> {
    let for_type = Self::receiver_type_key(receiver_ty)?;
    let mut found: Option<(TypedDatabaseIdx, bool)> = None;
    for (trait_name, reqs) in &self.trait_requirements {
      let Some(required_arity) = reqs.get(method) else {
        continue;
      };
      let Some(fn_idx) =
        self
          .trait_impl_methods
          .get(&(trait_name.clone(), for_type.clone(), method.to_string()))
      else {
        continue;
      };
      let include_receiver = *required_arity > 0;
      let expected_args = if include_receiver {
        required_arity.saturating_sub(1)
      } else {
        0
      };
      if expected_args != arg_count {
        continue;
      }
      if found.is_some() {
        return None;
      }
      found = Some((*fn_idx, include_receiver));
    }
    found
  }
}

impl TyCheck {
  /// An impl method's annotations combined with its trait's: the trait's type wherever the
  /// impl writes none, and an error wherever both write one and they disagree.
  fn merge_trait_annotations(
    &mut self,
    trait_name: &str,
    method: &str,
    params: &[String],
    param_types: Vec<Option<hir::ty::TypeExpr>>,
    ret: Option<hir::ty::TypeExpr>,
    ast: &ast::expr::Function,
  ) -> (Vec<Option<hir::ty::TypeExpr>>, Option<hir::ty::TypeExpr>) {
    let Some(sig) = self
      .trait_signatures
      .get(trait_name)
      .and_then(|sigs| sigs.get(method))
      .cloned()
    else {
      return (param_types, ret);
    };
    let mut merged = Vec::with_capacity(params.len());
    for (i, param) in params.iter().enumerate() {
      let own = param_types.get(i).cloned().flatten();
      let declared = sig.param_types.get(i).cloned().flatten();
      merged.push(self.merge_one(
        own,
        declared,
        trait_name,
        &format!("parameter `{}` of `{}`", param, method),
        ast,
      ));
    }
    let ret = self.merge_one(
      ret,
      sig.ret,
      trait_name,
      &format!("the return type of `{}`", method),
      ast,
    );
    (merged, ret)
  }

  fn merge_one(
    &mut self,
    own: Option<hir::ty::TypeExpr>,
    declared: Option<hir::ty::TypeExpr>,
    trait_name: &str,
    what: &str,
    ast: &ast::expr::Function,
  ) -> Option<hir::ty::TypeExpr> {
    match (own, declared) {
      (Some(own), Some(declared)) => {
        let own_ty = self.resolve_type(&own, None);
        let declared_ty = self.resolve_type(&declared, None);
        if own_ty != declared_ty {
          self.diagnostics.push_labeled(
            "type::mismatch",
            format!("{} doesn't match trait `{}`", what, trait_name),
            ast.span(),
            format!(
              "expected `{}`, found `{}`",
              declared_ty.written(),
              own_ty.written()
            ),
          );
        }
        Some(own)
      }
      (own, declared) => own.or(declared),
    }
  }
}

/// What code generators need to know about traits: which implementations exist, so a call
/// on a value whose type is only known at runtime (or per function version) can be sent to
/// the right one.
impl TyCheck {
  /// Every trait method implementation: (type key, method, the impl function, whether the
  /// receiver is passed as its first argument, the trait). Type keys are struct names,
  /// `number`, `string`, `boolean` and `array`. Sorted, so output is stable.
  pub fn trait_impls(&self) -> Vec<(String, String, TypedDatabaseIdx, bool, String)> {
    let mut out: Vec<(String, String, TypedDatabaseIdx, bool, String)> = self
      .trait_impl_methods
      .iter()
      .map(|((trait_name, for_type, method), fn_idx)| {
        let arity = self
          .trait_requirements
          .get(trait_name)
          .and_then(|m| m.get(method))
          .copied()
          .unwrap_or(0);
        (
          for_type.clone(),
          method.clone(),
          *fn_idx,
          arity > 0,
          trait_name.clone(),
        )
      })
      .collect();
    out.sort_by(|a, b| (&a.0, &a.1).cmp(&(&b.0, &b.1)));
    out
  }

  /// Every trait and its method names, sorted, so output is stable.
  pub fn trait_methods_by_name(&self) -> Vec<(String, Vec<String>)> {
    let mut out: Vec<(String, Vec<String>)> = self
      .trait_requirements
      .iter()
      // A prelude trait (`Error`) that nothing here implements isn't needed at runtime.
      .filter(|(name, _)| {
        !self.hir_db.is_prelude(name) || self.impl_registry.iter().any(|(t, _)| t == *name)
      })
      .map(|(name, methods)| (name.clone(), methods.keys().cloned().collect()))
      .collect();
    out.sort();
    out
  }

  /// Whether type key `for_type` (a struct name, `number`, ...) has an impl of `trait_name`.
  pub fn has_impl(&self, trait_name: &str, for_type: &str) -> bool {
    self
      .impl_registry
      .contains(&(trait_name.to_string(), for_type.to_string()))
  }

  /// Whether some trait declares a method called `method`.
  pub fn is_trait_method(&self, method: &str) -> bool {
    self
      .trait_requirements
      .values()
      .any(|methods| methods.contains_key(method))
  }

  /// Whether type key `for_type` (a struct name, `number`, ...) implements any trait.
  pub fn has_trait_impls(&self, for_type: &str) -> bool {
    self.impl_registry.iter().any(|(_, t)| t == for_type)
  }

  /// The implementation of `method` for type key `for_type`, and whether the receiver is
  /// passed as its first argument. `None` when there's none, or more than one trait
  /// provides it.
  pub fn trait_impl_for(&self, for_type: &str, method: &str) -> Option<(TypedDatabaseIdx, bool)> {
    let mut found = self
      .trait_impls()
      .into_iter()
      .filter(|(t, m, ..)| t == for_type && m == method);
    let first = found.next()?;
    if found.next().is_some() {
      return None;
    }
    Some((first.2, first.3))
  }
}
