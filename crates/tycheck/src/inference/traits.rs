use super::*;
use crate::vectors::{mask_type, vector_type};
use diagnostics::Diagnostic;

/// What a trait method call on a type calls (see `TyCheck::lookup_trait_method`).
pub(super) enum TraitLookup {
  /// The impl's function, whether the receiver is its first argument, and the trait.
  Found(TypedDatabaseIdx, bool, String),
  /// Only a trait the code doesn't import gives the type the method.
  NotInScope(String),
  /// Several traits in scope give the type the method.
  Clash(Vec<String>),
  /// No trait gives the type the method.
  None,
}

/// The methods of an impl, and how each is declared.
pub(super) fn declared_methods(
  hir_db: &hir::Database,
  methods: &[hir::stmt::ImplMethod],
) -> FxIndexMap<String, DeclaredMethod> {
  let declared = methods
    .iter()
    .filter_map(|m| match hir_db.get_expr(&m.value) {
      Expr::Function {
        param_types,
        type_params,
        ret,
        ..
      } => {
        let gives = ret.clone().filter(|_| type_params.is_empty());
        let params = param_types.clone();
        Some((m.name.clone(), DeclaredMethod { params, gives }))
      }
      _ => None,
    });
  declared.collect()
}

impl TyCheck {
  pub(super) fn receiver_type_key(ty: &Ty) -> Option<String> {
    match ty {
      Ty::Instance(name, _, _) => Some(name.to_string()),
      Ty::Number(..) => Some("number".to_string()),
      Ty::String(_) => Some("string".to_string()),
      Ty::Bytes(_) => Some("bytes".to_string()),
      Ty::Boolean(_) => Some("boolean".to_string()),
      Ty::Array(_) => Some("array".to_string()),
      Ty::Map(..) => Some(super::maps::IMPL_KEY.to_string()),
      Ty::Channel(_) => Some(hir::CHANNEL.to_string()),
      Ty::Object(_) => Some("object".to_string()),
      _ => None,
    }
  }

  pub(super) fn is_allowed_trait_impl_target(&self, scope: &Scope, for_type: &str) -> bool {
    const PRIMITIVES: &[&str] = &[
      "number",
      "string",
      "bytes",
      "boolean",
      "array",
      super::maps::IMPL_KEY,
      hir::CHANNEL,
      "object",
    ];
    PRIMITIVES.contains(&for_type) || self.is_own_type(scope, for_type)
  }

  /// Whether `for_type` is a struct or an enum.
  fn is_own_type(&self, scope: &Scope, for_type: &str) -> bool {
    // An enum: each of its variants.
    if self.struct_names.contains(for_type) || self.enum_variants.contains_key(for_type) {
      return true;
    }
    scope
      .def(for_type)
      .is_some_and(|idx| matches!(self.ty_db.expr(&idx), TypedExpr::StructConstructor { .. }))
  }

  /// Checks an impl, and gives its methods' functions.
  pub(super) fn validate_trait_impl(
    &mut self,
    scope: &mut Scope,
    trait_name: &str,
    for_type: &str,
    methods: &[hir::stmt::ImplMethod],
    module_map: Option<&ModuleMap<'_>>,
  ) -> Vec<TypedDatabaseIdx> {
    // As it's written.
    let shown_type = if for_type == super::maps::IMPL_KEY {
      "Map"
    } else if for_type == hir::CHANNEL {
      "Channel"
    } else {
      for_type
    };
    let fallback_span = methods
      .first()
      .and_then(|m| match self.hir_db.get_expr(&m.value) {
        Expr::Function { ast, .. } => Some(ast.span()),
        _ => None,
      })
      .unwrap_or_else(|| TextRange::empty(TextSize::from(0)));
    let impl_key = (trait_name.to_string(), for_type.to_string());
    // The same one, in the body of a function that's checked again for a call: what its check in the
    // definition found stands.
    let written_at = methods.first().map(|m| m.value);
    // (One without methods says nothing of where it is, so only a second in a block goes unreported.)
    let known = written_at.is_some() || scope.depth() > 1;
    let made = self.impls_made.get(&(impl_key.clone(), written_at));
    if let Some(made) = made.filter(|_| known) {
      return made.clone();
    }
    if self.impl_registry.contains(&impl_key) {
      self.diagnostics.push_labeled(
        "type::duplicate_impl",
        format!("`{shown_type}` already implements `{trait_name}`"),
        fallback_span,
        "a second implementation".to_string(),
      );
      return Vec::new();
    }
    self.impl_registry.insert(impl_key.clone());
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
      // `impl T { f g(self) }`: methods of the type's own.
      if hir::own_trait_type(trait_name).is_some() {
        let number = crate::typed_hir::NumTy::from_name(for_type).is_some();
        self.diagnostics.push(
          Diagnostic::error(
            "type::impl_target",
            format!("`{shown_type}` can't have methods of its own"),
            fallback_span,
          )
          .with_primary_label(if number {
            "a method is for every number type alike".to_string()
          } else {
            format!("`{shown_type}` is not a struct, an enum or a built-in type")
          })
          .with_help(if number {
            "write them in `impl number { .. }`".to_string()
          } else {
            "give methods to structs, enums, `number`, `string`, `bytes`, `boolean` or `array`"
              .to_string()
          }),
        );
        return Vec::new();
      }
      self.diagnostics.push(
        Diagnostic::error(
          "type::impl_target",
          format!("cannot implement `{trait_name}` for `{for_type}`"),
          fallback_span,
        )
        .with_primary_label(format!("`{for_type}` is not a struct or a primitive type"))
        .with_help("implement traits for structs, `number`, `string` or `boolean`".to_string()),
      );
      return Vec::new();
    }

    // `impl Add for number`: a number's `+` is its own.
    let is_own = self.is_own_type(scope, for_type)
      && vector_type(for_type).is_none()
      && mask_type(for_type).is_none();
    if self.is_operator_trait(trait_name) && !is_own {
      let own = hir::own_name(trait_name);
      self.diagnostics.push(
        Diagnostic::error(
          "type::impl_target",
          format!("cannot implement `{own}` for `{shown_type}`"),
          fallback_span,
        )
        .with_primary_label(format!("`{shown_type}` is a built-in type"))
        .with_help(
          "an operator can be given to a struct or an enum, which is then its left side: `v * 2` is `Mul` for `v`'s type"
            .to_string(),
        ),
      );
      return Vec::new();
    }

    // `impl ToString for array`: only the prelude says how built-in types are written.
    let from_prelude = methods.iter().any(|m| self.hir_db.is_from_prelude(m.value));
    if self.is_text_trait(trait_name) && !is_own && !from_prelude {
      let own = hir::own_name(trait_name);
      self.diagnostics.push(
        Diagnostic::error(
          "type::impl_target",
          format!("cannot implement `{own}` for `{shown_type}`"),
          fallback_span,
        )
        .with_primary_label(format!("`{shown_type}` is a built-in type"))
        .with_help("a struct or an enum can say how it's written".to_string()),
      );
      return Vec::new();
    }

    let is_plain = is_own
      && targets
        .iter()
        .all(|target| self.params_of(target, module_map).is_empty());

    let Some(required_methods) = self.trait_requirements.get(trait_name).cloned() else {
      self.diagnostics.push_labeled(
        "type::undefined",
        format!("cannot find trait `{trait_name}` in this scope"),
        fallback_span,
        "in this impl".to_string(),
      );
      return Vec::new();
    };

    let mut impl_signatures = FxIndexMap::default();
    let mut method_spans: FxIndexMap<String, TextRange> = FxIndexMap::default();
    let mut impl_method_idxs = FxIndexMap::default();
    let declared = declared_methods(&self.hir_db, methods);
    self
      .impls_making
      .push((trait_name.to_string(), targets.clone(), declared));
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
            ..
          } => (type_params, params, param_types, ret, body, ast),
          _ => continue,
        };
      // The impl inherits the trait's annotations where it doesn't write its own; where
      // both annotate, they must agree.
      let (mut param_types, ret) =
        self.merge_trait_annotations(trait_name, &method.name, &params, param_types, ret, &ast);
      // `self` is one of the type, if its name is all there is to say of which.
      if let (true, Some(unsaid @ None), Some("self")) = (
        is_plain,
        param_types.first_mut(),
        params.first().map(String::as_str),
      ) {
        *unsaid = Some(hir::ty::TypeExpr::Named {
          path: vec![for_type.to_string()],
          args: Vec::new(),
          span: ast.span(),
        });
      }
      let has_try = self.hir_db.try_body(&body).is_some();
      self.methods_checked.push(MethodChecked {
        name: method.name.clone(),
        types: targets.clone(),
        depth: self.try_scopes.len() + 1,
        // (One with an `await` in a function made in it is taken for async, which says less.)
        is_async: ast.awaits(),
        has_try,
        calls_itself: false,
      });
      let fn_idx = self.infer_function(
        scope,
        &Some(method.name.clone()),
        // It's called as a method: its name alone isn't it, in its body or anywhere.
        None,
        &type_params,
        &params,
        &param_types,
        &ret,
        &body,
        &ast,
        module_map,
      );
      self.methods_checked.pop();
      if let (None, TypedExpr::FunctionDef(def)) = (&ret, self.ty_db.expr(&fn_idx)) {
        let typed = def.body;
        if self.is_endless_method(&method.name, &targets, &body, &typed)
          && self.endless_results.insert(body)
        {
          self.report_endless_result(Some(&method.name), &body, &typed, &ast, true);
        }
      }
      self.impl_method_sources.insert(fn_idx, method.value);
      // Any name written in it counts, though it may be one of its own.
      if ast.identifiers().any(|name| scope.is_in_block(name.text())) {
        self.block_methods.insert(fn_idx);
      }
      impl_signatures.insert(method.name.clone(), params.len());
      method_spans.insert(method.name.clone(), ast.span());
      impl_method_idxs.insert(method.name.clone(), fn_idx);
    }
    self.impls_making.pop();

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
              format!("the impl of `{trait_name}` for `{shown_type}` is missing `{required_name}`"),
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
    let made: Vec<TypedDatabaseIdx> = impl_method_idxs.into_values().collect();
    if self.is_text_trait(trait_name) && is_own {
      if let [def] = made[..] {
        let module = self.owner.clone();
        self.own_texts.push((def, for_type.to_string(), module));
      }
    }
    self.impls_made.insert((impl_key, written_at), made.clone());
    made
  }

  /// Whether `method` is one that an impl gives the type `name`, that one of an impl being checked may
  /// call though it isn't known yet what it gives: it's one beside it, or further down. It takes `args`,
  /// if that's said, besides those with a default.
  pub(super) fn is_being_made(&self, name: &str, method: &str, args: Option<usize>) -> bool {
    if self.impls_making.is_empty() {
      return false;
    }
    let ahead = self.impls_ahead.get(name).into_iter().flatten();
    let its = ahead.filter(|(trait_name, m, takes, _)| {
      if m != method || *takes == 0 {
        return false;
      }
      let defaults = self.method_defaults(trait_name, method);
      let can_be_left_out = defaults.iter().flatten().count();
      args.is_none_or(|n| n < *takes && n + 1 + can_be_left_out >= *takes)
    });
    let first = its.map(|(.., place)| *place).min();
    self.note_first_place(first.into_iter());
    first.is_some()
  }

  /// Whether `method` of `object`, in an impl that's being checked, may be the one that an impl of
  /// `trait_name` gives it, beside it or further down.
  pub(super) fn may_be_made(
    &self,
    object: TypedDatabaseIdx,
    trait_name: &str,
    method: &str,
  ) -> bool {
    let Some((_, making, _)) = self.impls_making.last() else {
      return false;
    };
    let gives = |name: &str| {
      let ahead = self.impls_ahead.get(name).into_iter().flatten();
      let its = ahead.filter(|(of, m, takes, _)| of == trait_name && m == method && *takes > 0);
      let first = its.map(|(.., place)| *place).min();
      self.note_first_place(first.into_iter());
      first.is_some()
    };
    match self.ty_db.expr(&object) {
      // (A `self` that has no type yet is one of the innermost impl's.)
      TypedExpr::FunctionParameter { name, ty } if name == "self" && !is_instance(ty) => {
        making.iter().all(|name| gives(name))
      }
      object => object.ty().each().iter().all(|member| match member {
        Ty::Instance(name, ..) => gives(name),
        _ => false,
      }),
    }
  }

  /// The methods of the impls for the type `name` that are being checked, each with its trait.
  pub(super) fn methods_being_made<'a>(
    &'a self,
    name: &'a str,
  ) -> impl Iterator<Item = (&'a String, &'a String)> {
    let making = self.impls_making.iter();
    let making = making.filter(move |(_, types, _)| types.iter().any(|t| t == name));
    making.flat_map(|(trait_name, _, methods)| methods.keys().map(move |m| (trait_name, m)))
  }

  /// Whether an impl of `trait_name` for the type `name` is being checked.
  pub(super) fn is_making(&self, trait_name: &str, name: &str) -> bool {
    let mut making = self.impls_making.iter();
    making.any(|(of, types, _)| of == trait_name && types.iter().any(|t| t == name))
  }

  /// What `method`, in the innermost impl of `trait_name` that's being checked, is declared to give
  /// there.
  pub(super) fn being_made_gives(
    &mut self,
    trait_name: &str,
    method: &str,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Ty> {
    let mut making = self.impls_making.iter().rev();
    let (_, _, methods) = making.find(|(of, ..)| of == trait_name)?;
    let gives = methods.get(method)?.gives.clone()?;
    Some(self.resolve_type(&gives, module_map))
  }

  /// A call of a method that's picked when the program runs. If it's of one in an impl that's being
  /// checked, what it gives is what it's declared to.
  pub(super) fn make_call_beside(
    &mut self,
    object: TypedDatabaseIdx,
    method: &str,
    args: &[TypedDatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let declared = self.declared_beside(object, method).cloned();
    self.note_call_beside(object, method, declared.as_ref(), args, module_map);
    let gives = declared.and_then(|method| method.gives);
    let gives = gives.map(|ty| self.resolve_type(&ty, module_map));
    let call = self.make_dynamic_method_call(object, method, args, None);
    if let (Some(gives), TypedExpr::DynamicMethodCall { ty, .. }) =
      (gives, self.ty_db.expr_mut(&call))
    {
      *ty = gives;
    } else {
      self.note_own_call(call);
    }
    call
  }

  /// Notes that `call`, of a method that's picked when the program runs, is of the one whose body it's
  /// in, if it is: what that gives is what the method's other branches do.
  pub(super) fn note_own_call(&mut self, call: TypedDatabaseIdx) {
    let TypedExpr::DynamicMethodCall {
      receiver,
      method,
      ty: Ty::Generic,
      ..
    } = self.ty_db.expr(&call)
    else {
      return;
    };
    let Some(checked) = self.methods_checked.last() else {
      return;
    };
    // (One with a `?` gives a `Result` of what its branches do.)
    if checked.name != *method || checked.depth != self.try_scopes.len() || checked.has_try {
      return;
    }
    let of_impl = match self.ty_db.expr(receiver) {
      // (A generic struct's `self` has no type yet.)
      TypedExpr::FunctionParameter { name, ty } if name == "self" && !is_instance(ty) => true,
      receiver => receiver.ty().each().iter().all(|member| match member {
        Ty::Instance(name, ..) => checked.types.iter().any(|t| **t == **name),
        _ => false,
      }),
    };
    if of_impl {
      let is_async = checked.is_async;
      self.own_calls.insert(call, is_async);
      if let Some(checked) = self.methods_checked.last_mut() {
        checked.calls_itself = true;
      }
    }
  }

  /// How `method` of `object` is declared by an impl being checked: for each type that `object` may be, the
  /// same one.
  fn declared_beside(&self, object: TypedDatabaseIdx, method: &str) -> Option<&DeclaredMethod> {
    let object = self.ty_db.expr(&object);
    // A generic struct's `self` has no type yet. It's one of the innermost impl's.
    if matches!(object, TypedExpr::FunctionParameter { name, .. } if name == "self") {
      let (_, _, methods) = self.impls_making.last()?;
      return methods.get(method);
    }
    let object_ty = object.ty();
    let members = object_ty.members();
    let impl_of = |member: &Ty| {
      let Ty::Instance(name, ..) = member else {
        return None;
      };
      let mut making = self.impls_making.iter().rev();
      making.position(|(_, types, methods)| {
        methods.contains_key(method) && types.iter().any(|t| **t == **name)
      })
    };
    let first = impl_of(members.first()?)?;
    if members.iter().any(|m| impl_of(m) != Some(first)) {
      return None;
    }
    let (_, _, methods) = self.impls_making.iter().rev().nth(first)?;
    methods.get(method)
  }

  pub(super) fn make_dynamic_method_call(
    &mut self,
    receiver: TypedDatabaseIdx,
    method: &str,
    args: &[TypedDatabaseIdx],
    trait_name: Option<String>,
  ) -> TypedDatabaseIdx {
    let trait_name = trait_name.or_else(|| self.trait_besides_hidden(method));
    self.ty_db.alloc(TypedExpr::DynamicMethodCall {
      receiver,
      method: method.to_string(),
      args: args.to_vec(),
      ty: Ty::Generic,
      trait_name,
    })
  }

  /// The trait a call of `method` on a value of any type is of, when a prelude trait the
  /// program can't use has a method of that name besides: the one in scope here, so the
  /// other's implementation isn't what runs.
  fn trait_besides_hidden(&self, method: &str) -> Option<String> {
    let having = || {
      self
        .trait_requirements
        .iter()
        .filter(|(_, methods)| methods.contains_key(method))
        .map(|(name, _)| name)
    };
    having().find(|name| {
      let hides = self.hir_db.hides_trait(self.origin.as_deref(), name);
      hides.is_some()
    })?;
    let mut here = having().filter(|name| self.hir_db.in_scope(self.origin.as_deref(), name));
    match (here.next(), here.next()) {
      (Some(name), None) => Some(name.clone()),
      _ => None,
    }
  }

  /// The trait method a call on `receiver_ty` calls. Only traits in scope in the code
  /// being checked count: its own, the prelude's, and those it imports (Rust's rule),
  /// besides an opaque type's own (`opaque.rs`).
  pub(super) fn lookup_trait_method(
    &self,
    receiver_ty: &Ty,
    method: &str,
    arg_count: usize,
  ) -> TraitLookup {
    let Some(for_type) = Self::receiver_type_key(receiver_ty) else {
      return TraitLookup::None;
    };
    self.note_type(&for_type);
    let mut in_scope: Vec<(&String, TypedDatabaseIdx, bool)> = Vec::new();
    let mut elsewhere: Option<&String> = None;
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
      if self.hir_db.in_scope(self.origin.as_deref(), trait_name)
        || self.comes_with_type(trait_name, &for_type)
        || hir::own_trait_type(trait_name).is_some()
      {
        in_scope.push((trait_name, *fn_idx, include_receiver));
      } else {
        elsewhere.get_or_insert(trait_name);
      }
    }
    // A type's own method comes before a trait's of the same name.
    if let Some(at) = in_scope
      .iter()
      .position(|(t, ..)| hir::own_trait_type(t).is_some())
    {
      in_scope.swap(0, at);
      in_scope.truncate(1);
    }
    match (in_scope.as_slice(), elsewhere) {
      ([(t, idx, include_receiver)], _) => {
        TraitLookup::Found(*idx, *include_receiver, (*t).clone())
      }
      ([], Some(trait_name)) => TraitLookup::NotInScope(trait_name.clone()),
      ([], None) => TraitLookup::None,
      (several, _) => TraitLookup::Clash(several.iter().map(|(t, ..)| (*t).clone()).collect()),
    }
  }

  /// The error for a method call `lookup` refuses, on a value of type `ty`: its code,
  /// message, label and help. `None` when there's nothing to refuse.
  pub(super) fn trait_lookup_refusal(
    &self,
    lookup: &TraitLookup,
    ty: &Ty,
    method: &str,
  ) -> Option<(&'static str, String, String, String)> {
    match lookup {
      TraitLookup::NotInScope(trait_name) => {
        let own = hir::own_name(trait_name);
        if let Some(hides) = self.hir_db.hides_trait(self.origin.as_deref(), trait_name) {
          let label = if hides == own {
            format!("this file's own `{}` hides that trait", own)
          } else {
            format!(
              "it gives the prelude's `{0}`, which this file's own `{0}` hides",
              hides
            )
          };
          return Some((
            "type::trait_not_in_scope",
            format!(
              "`{}` comes from the prelude's trait `{}`, which isn't in scope",
              method, own
            ),
            label,
            format!("to use it, give this file's `{}` another name", hides),
          ));
        }
        let module = hir::module_of_item(trait_name)
          .map(|m| m.replace('/', "::"))
          .unwrap_or_default();
        Some((
          "type::trait_not_in_scope",
          format!(
            "`{}` comes from trait `{}`, which isn't in scope",
            method, own
          ),
          format!("`{}` isn't imported here", own),
          format!("import the trait: `use {}::{{ {} }}`", module, own),
        ))
      }
      TraitLookup::Clash(traits) => {
        let names: Vec<String> = traits
          .iter()
          .map(|t| format!("`{}`", hir::own_name(t)))
          .collect();
        Some((
          "type::method_clash",
          format!(
            "`{}` has more than one method `{}`, from {}",
            ty.written(),
            method,
            crate::english::and_list(&names)
          ),
          "which one is meant isn't clear".to_string(),
          // Imported traits can be left out; the file's own (or the prelude's) can't.
          if traits.iter().any(|t| {
            let owner = hir::module_of_item(t).map(|m| m.replace('/', "::"));
            owner.is_some() && owner.as_deref() != self.origin.as_deref()
          }) {
            "import only one of these traits in this file".to_string()
          } else {
            "give the method a different name in one of the traits".to_string()
          },
        ))
      }
      _ => None,
    }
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
      (Some(own), None) => Some(own),
      (None, declared) => {
        let mut declared = declared?;
        // The prelude's text isn't the program's, for an error to point at.
        if self.hir_db.is_prelude(trait_name) {
          declared.forget_place();
        }
        Some(declared)
      }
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
    out.sort_by(|a, b| (&a.0, &a.1, &a.4).cmp(&(&b.0, &b.1, &b.4)));
    out
  }

  /// For each parameter of `trait_name`'s `method`, the function that gives its default, if
  /// it has one. A call on a value whose type isn't known leaves out the arguments it
  /// leaves to them, as it isn't known whose they are: whatever picks the implementation
  /// fills them in.
  pub fn method_defaults(&self, trait_name: &str, method: &str) -> &[Option<String>] {
    self
      .trait_signatures
      .get(trait_name)
      .and_then(|methods| methods.get(method))
      .map_or(&[], |signature| &signature.defaults)
  }

  /// Whether the trait method `method` may use names of a block its impl is in, so that it
  /// can only be made there.
  pub fn uses_block_names(&self, method: &TypedDatabaseIdx) -> bool {
    self.block_methods.contains(method)
  }

  /// What gives the default of parameter `i` of `def`, an impl's method, if its trait's
  /// has one.
  pub fn impl_default(&self, def: &TypedDatabaseIdx, i: usize) -> Option<&str> {
    let ((trait_name, _, method), _) = self.trait_impl_methods.iter().find(|(_, d)| *d == def)?;
    self.method_defaults(trait_name, method).get(i)?.as_deref()
  }

  /// Whether `def` is a trait method's function.
  pub fn is_method(&self, def: &TypedDatabaseIdx) -> bool {
    self.impl_method_sources.contains_key(def)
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

  /// Whether type key `for_type` (a struct name, `number`, ...) has an impl of `trait_name`, or
  /// has the operator it's for built in.
  pub fn has_impl(&self, trait_name: &str, for_type: &str) -> bool {
    let key = (trait_name.to_string(), for_type.to_string());
    self.impl_registry.contains(&key)
      || self.built_in_with(trait_name).contains(&for_type)
      || (vector_type(for_type).is_some() && self.is_vector_operator(trait_name))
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
  /// The impl of `method` for `for_type`, from `trait_name` when that's known; `None` if
  /// there's none, or (with no trait given) more than one.
  pub fn trait_impl_for(
    &self,
    for_type: &str,
    method: &str,
    trait_name: Option<&str>,
  ) -> Option<(TypedDatabaseIdx, bool)> {
    let mut found = self.trait_impls().into_iter().filter(|(t, m, _, _, tr)| {
      t == for_type && m == method && trait_name.is_none_or(|n| n == tr)
    });
    let first = found.next()?;
    if found.next().is_some() {
      return None;
    }
    Some((first.2, first.3))
  }
}

/// Whether `ty` is a struct, or any of an enum's variants.
fn is_instance(ty: &Ty) -> bool {
  ty.each().iter().all(|m| matches!(m, Ty::Instance(..)))
}
