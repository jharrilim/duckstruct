//! Method calls, `receiver.name(args)`: first *resolving* what `name` is on the receiver
//! (a built-in, a trait method, a field holding a function, ...), then checking and
//! typing the call the way that kind of method needs.

use super::traits::TraitLookup;
use super::*;
use crate::primitive_methods::EvaluateFn;

/// What a method call calls.
pub(super) enum MethodTarget {
  /// A built-in method of a primitive receiver (an array's `push`): checked against its
  /// signature, and computed at compile time when `evaluate` can.
  Builtin {
    params: Vec<Ty>,
    /// How many of `params` are required (the rest may be left out).
    required: usize,
    ret: Ty,
    evaluate: Option<EvaluateFn>,
  },
  /// A trait impl found from the receiver's type, called with the receiver as its first
  /// argument when `include_receiver`.
  StaticTrait {
    impl_fn: TypedDatabaseIdx,
    include_receiver: bool,
  },
  /// A method of a trait-typed parameter, typed by the trait's signature and dispatched on
  /// the value's type when the program runs.
  TraitSignature {
    trait_name: String,
    params: Vec<Ty>,
    ret: Ty,
  },
  /// A field holding a function, which the call follows into.
  Field(TypedDatabaseIdx),
  /// A field whose type is a function type (a struct's `handle: f(Request): Response`, or
  /// an object's known field): checked against that type, and called when the program
  /// runs. `field` names it in messages.
  FieldSignature {
    field: String,
    params: Vec<Ty>,
    ret: Ty,
  },
  /// A method of a parameter whose type is being learned: the call teaches it.
  Learned,
  /// Known only when the program runs.
  Dynamic,
  /// A trait method, whose impl is picked when the program runs by the value's type:
  /// within the trait, when that's known. The impl for the first type, for go to
  /// definition.
  Dispatch(Option<String>, TypedDatabaseIdx),
  /// No such method.
  Missing { title: String, label: String },
  /// A trait method the call can't use: its trait isn't in scope, or several traits in
  /// scope give it. The error's code, message, label and help.
  Refused((&'static str, String, String, String)),
}

impl TyCheck {
  /// What `object.method(...)` calls, with `arg_count` arguments. In order: a built-in
  /// method, a trait impl for the receiver's type, a trait-typed parameter's method, then
  /// what the receiver expression is (an annotated or learned parameter, a variable holding
  /// an object, an object literal).
  pub(super) fn resolve_method(
    &mut self,
    scope: &Scope,
    object: TypedDatabaseIdx,
    method: &str,
    arg_count: usize,
    module_map: Option<&ModuleMap<'_>>,
  ) -> MethodTarget {
    let object_ty = self.ty_db.expr(&object).ty();
    if let Some(desc) = self.lookup_primitive_descriptor(&object_ty, method) {
      if let Some(Ty::Function { params, ret }) = (desc.signature)(&object_ty) {
        return MethodTarget::Builtin {
          params,
          required: desc.arity,
          ret: ret.map(|r| *r).unwrap_or(Ty::Generic),
          evaluate: desc.evaluate,
        };
      }
    }
    if !matches!(object_ty, Ty::Object(_)) {
      let lookup = self.lookup_trait_method(&object_ty, method, arg_count);
      if let TraitLookup::Found(impl_fn, include_receiver, _) = lookup {
        return MethodTarget::StaticTrait {
          impl_fn,
          include_receiver,
        };
      }
      if let Some(refusal) = self.trait_lookup_refusal(&lookup, &object_ty, method) {
        return MethodTarget::Refused(refusal);
      }
      // What it gives is known when what calls it is checked for a call.
      let made = |ty: &Ty| match ty {
        Ty::Instance(name, ..) => self.is_being_made(name, method, Some(arg_count)),
        _ => false,
      };
      if object_ty.members().iter().all(made) {
        return MethodTarget::Dynamic;
      }
    }
    // A union (an enum's variants) whose every member implements the method: which impl
    // runs is decided when the program runs.
    if let Ty::Union(members) = &object_ty {
      let lookups: Vec<(TraitLookup, &Ty)> = members
        .iter()
        .map(|m| (self.lookup_trait_method(m, method, arg_count), m))
        .collect();
      let found: Vec<(&String, TypedDatabaseIdx)> = lookups
        .iter()
        .filter_map(|(l, _)| match l {
          TraitLookup::Found(idx, _, t) => Some((t, *idx)),
          _ => None,
        })
        .collect();
      if !found.is_empty() && found.len() == lookups.len() {
        // All from one trait (an impl for the enum), which the call is dispatched within.
        let one = found.windows(2).all(|w| w[0].0 == w[1].0);
        return MethodTarget::Dispatch(one.then(|| found[0].0.clone()), found[0].1);
      }
      // Some are known only as the trait (`NetError | Error`, of a function with a `?` on each), and
      // the others implement it: the trait's method.
      let as_trait = members.iter().find_map(|m| match m {
        Ty::Trait(name) => Some(name),
        _ => None,
      });
      if let Some(trait_name) = as_trait {
        let all = lookups.iter().all(|(lookup, m)| match (lookup, m) {
          (_, Ty::Trait(name)) => name == trait_name,
          (TraitLookup::Found(_, _, t), _) => **trait_name == **t,
          _ => false,
        });
        let declared = self.trait_methods(trait_name, module_map);
        let signature = declared.into_iter().find(|(m, _)| m == method);
        if let (true, Some((_, Ty::Function { params, ret }))) = (all, signature) {
          return MethodTarget::TraitSignature {
            trait_name: trait_name.to_string(),
            params,
            ret: ret.map(|r| *r).unwrap_or(Ty::Generic),
          };
        }
      }
      // Every member has it, but from a trait that isn't in scope, or several.
      if lookups.iter().all(|(l, _)| !matches!(l, TraitLookup::None)) {
        if let Some(refusal) = lookups
          .iter()
          .find_map(|(l, m)| self.trait_lookup_refusal(l, m, method))
        {
          return MethodTarget::Refused(refusal);
        }
      }
    }
    // A struct whose declared field of that name is a function, or an object whose type
    // has one: whatever the receiver expression is, the type says what the call takes and
    // gives. (An object literal's own function is followed into instead, below.)
    let typed_field = match &object_ty {
      Ty::Instance(name, type_args, _) => self
        .instance_field(name, type_args, method, module_map)
        .map(|ty| (format!("`{}`'s field `{}`", name, method), ty)),
      Ty::Object(Some(fields)) if !self.is_object_literal(scope, object) => fields
        .get(method)
        .map(|ty| (format!("field `{}`", method), ty.clone())),
      _ => None,
    };
    // What an earlier call taught a parameter (`v.get(1)`, then `v.get(0)`) is what that one gave
    // it, and not what the method takes: this call teaches it more. Such a call says nothing of
    // what the method gives.
    let is_taught = matches!(&typed_field, Some((_, Ty::Function { ret, .. }))
      if matches!(ret.as_deref(), None | Some(Ty::Generic)))
      && self.is_learned_parameter(&object);
    let typed_field = typed_field.filter(|_| !is_taught);
    if let Some((field, Ty::Function { params, ret })) = typed_field {
      return MethodTarget::FieldSignature {
        field,
        params,
        ret: ret.map(|r| *r).unwrap_or(Ty::Generic),
      };
    }
    let unknown = |title: String, label: String| MethodTarget::Missing { title, label };
    let object_fields = |fields: &FxIndexMap<String, TypedDatabaseIdx>| match fields.get(method) {
      Some(field) => MethodTarget::Field(*field),
      None => unknown(
        format!("this object has no method `{}`", method),
        Self::fields_label(fields.keys()),
      ),
    };
    let receiver = self.ty_db.expr(&object).clone();
    if matches!(receiver, TypedExpr::VariableRef { .. }) {
      // Followed by its name, below, whatever its type.
      let own = |idx: TypedDatabaseIdx| u32::from(idx.into_raw()) >= self.repeats.body_from;
      let inside = own(object) && self.referent(scope, object).is_none_or(own);
      if !inside {
        self.repeats.note_one_off();
      }
    }
    match &receiver {
      // A trait-typed parameter: only the trait's methods.
      TypedExpr::FunctionParameter {
        name,
        ty: Ty::Trait(trait_name),
      } if self.annotated_params.contains(&object) => {
        match self
          .trait_methods(trait_name, module_map)
          .into_iter()
          .find(|(m, _)| m == method)
        {
          Some((_, Ty::Function { params, ret })) => MethodTarget::TraitSignature {
            trait_name: trait_name.to_string(),
            params,
            ret: ret.map(|r| *r).unwrap_or(Ty::Generic),
          },
          _ => unknown(
            format!("`{}` has no method `{}`", trait_name, method),
            format!("`{}` is declared `{}`", name, trait_name),
          ),
        }
      }
      // An annotated parameter's methods are the function-typed fields its type declares;
      // nothing is learned from the call.
      TypedExpr::FunctionParameter { name, ty } if self.annotated_params.contains(&object) => {
        let declares = matches!(ty, Ty::Object(Some(fields)) if fields.contains_key(method));
        if declares || matches!(ty, Ty::Generic | Ty::Error) {
          MethodTarget::Dynamic
        } else {
          unknown(
            format!("`{}` has no method `{}`", ty.written(), method),
            format!("`{}` is declared `{}`", name, ty.written()),
          )
        }
      }
      // A built-in's name (`s.length()`) teaches nothing: the parameter may be a string or
      // an array, and the call is dispatched when the program runs.
      TypedExpr::FunctionParameter { .. } if self.is_builtin_method_name(method) => {
        MethodTarget::Dynamic
      }
      TypedExpr::FunctionParameter { .. } => MethodTarget::Learned,
      // Any other value known only as a trait (an `Error` from a function type's result):
      // the trait's methods.
      _ if matches!(object_ty, Ty::Trait(_)) => {
        let Ty::Trait(trait_name) = &object_ty else {
          unreachable!()
        };
        match self
          .trait_methods(trait_name, module_map)
          .into_iter()
          .find(|(m, _)| m == method)
        {
          Some((_, Ty::Function { params, ret })) => MethodTarget::TraitSignature {
            trait_name: trait_name.to_string(),
            params,
            ret: ret.map(|r| *r).unwrap_or(Ty::Generic),
          },
          _ => unknown(
            format!("`{}` has no method `{}`", trait_name, method),
            format!("this is {}", crate::english::a(trait_name)),
          ),
        }
      }
      TypedExpr::VariableRef { var, ty } => {
        match self.referent(scope, object).map(|d| self.ty_db.expr(&d)) {
          Some(TypedExpr::Object { fields, .. }) => object_fields(fields),
          Some(
            TypedExpr::Unresolved
            | TypedExpr::VariableRef { .. }
            | TypedExpr::FunctionParameter { .. },
          )
          | None => MethodTarget::Dynamic,
          // Its type isn't known (`let y = await x` with `x` an unannotated parameter): it
          // may have the method, so the call is dispatched when the program runs.
          Some(_) if matches!(ty, Ty::Generic) => MethodTarget::Dynamic,
          Some(_) => unknown(
            format!("`{}` has no method `{}`", ty.written(), method),
            format!("`{}` is {}", var, crate::english::a(ty.written())),
          ),
        }
      }
      TypedExpr::Object { fields, .. } => object_fields(fields),
      // Anything else (a field read, a call's result): a type that can't have the method
      // is an error; one that may is dispatched when the program runs.
      _ if self.lacks_method(&object_ty, method, module_map) => unknown(
        format!("`{}` has no method `{}`", object_ty.written(), method),
        format!("this is {}", crate::english::a(object_ty.written())),
      ),
      _ => MethodTarget::Dynamic,
    }
  }

  /// Whether some value of `ty` can't have method `method`: a member is a primitive, an
  /// array, a function or a task without it as a built-in, or a struct instance without
  /// a field of that name. An unknown type, an object or a trait may have it.
  fn lacks_method(&self, ty: &Ty, method: &str, module_map: Option<&ModuleMap<'_>>) -> bool {
    let members = ty.members();
    // Each member may have it as a built-in (`length` on `string | [number]`).
    if members
      .iter()
      .all(|m| self.lookup_primitive_descriptor(m, method).is_some())
    {
      return false;
    }
    members.iter().any(|m| match m {
      Ty::Number(..)
      | Ty::String(_)
      | Ty::Boolean(_)
      | Ty::Array(_)
      | Ty::Function { .. }
      | Ty::Task(_)
      | Ty::Map(..)
      | Ty::Channel(_)
      | Ty::Void => self.lookup_primitive_descriptor(m, method).is_none(),
      Ty::Instance(name, args, _) => self
        .instance_fields(name, args, module_map)
        .is_some_and(|fields| fields.iter().all(|(n, _)| n != method)),
      _ => false,
    })
  }

  /// Records the method call `ast` as calling `impl_fn`, when it's the checked file's own
  /// code (a linked module's spans are in its own file).
  fn record_method_call(&mut self, ast: &ast::expr::FunctionCall, impl_fn: TypedDatabaseIdx) {
    if self.origin.is_some() {
      return;
    }
    if let Some(ast::Expr::ObjectFieldAccess(access)) = ast.func() {
      if let Some(span) = access.field_span() {
        self.note_method_call(span, impl_fn);
      }
    }
  }

  /// `object.method(args)` (the callee `callee`, an `ObjectFieldAccess`), calling `target`.
  #[allow(clippy::too_many_arguments)]
  pub(super) fn call_method(
    &mut self,
    scope: &mut Scope,
    callee: &TypedDatabaseIdx,
    object: TypedDatabaseIdx,
    method: &str,
    target: MethodTarget,
    args: &Vec<TypedDatabaseIdx>,
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    match target {
      MethodTarget::Builtin {
        params,
        required,
        ret,
        evaluate,
      } => {
        if args.len() < required || args.len() > params.len() {
          let what = format!("method `{}`", method);
          if required == params.len() {
            self.push_arity(&what, params.len(), args.len(), ast.span());
          } else {
            self.push_arity_between(&what, required, params.len(), args.len(), ast.span());
          }
          return self.ty_db.alloc(TypedExpr::Error);
        }
        let (object, callee) = match method {
          "dot" => match self.check_dot(object, *callee, &args[0], ast) {
            Some(both) => both,
            None => return self.ty_db.alloc(TypedExpr::Error),
          },
          _ => (object, *callee),
        };
        let callee = &callee;
        // (As they are for what `check_dot` made of it.)
        let (params, ret) = match method {
          "dot" => {
            let own = self.ty_db.expr(&object).ty();
            let of_own = self.lookup_primitive_descriptor(&own, method);
            match of_own.and_then(|d| (d.signature)(&own)) {
              Some(Ty::Function {
                params,
                ret: Some(r),
              }) => (params, *r),
              _ => (params, ret),
            }
          }
          _ => (params, ret),
        };
        let (params, widened) =
          self.params_held(scope, callee, object, method, params, args, module_map);
        let spans: Vec<TextRange> = ast.args().map(|a| a.span()).collect();
        let args: Vec<TypedDatabaseIdx> = args
          .iter()
          .zip(&params)
          .enumerate()
          .map(|(i, (arg, param))| {
            let span = spans.get(i).copied().unwrap_or_else(|| ast.span());
            self.convert_element(*arg, param, span)
          })
          .collect();
        let args = &args;
        let shown = super::access::shown_method(method);
        let fit = self.check_positional_args(scope, shown, &params, args, ast, module_map);
        // The product of two arrays, one of which doesn't say what it holds, is what the other
        // holds.
        let other = match method {
          "dot" => args.first(),
          "__dot_at" => args.get(1),
          _ => None,
        };
        let ret = match (&ret, other.map(|o| self.ty_db.expr(o).ty())) {
          (Ty::Generic, Some(Ty::Array(of))) if of.element().num_ty().is_some() => {
            of.element().deconst()
          }
          _ => ret,
        };
        // Computed now when the receiver and arguments are known.
        let object_ty = self.ty_db.expr(&object).ty();
        let arg_tys: Vec<Ty> = args.iter().map(|a| self.ty_db.expr(a).ty()).collect();
        if matches!((&object_ty, method), (Ty::Array(_), "set" | "__emptied"))
          && !self.check_index_given(&object_ty, &arg_tys[0], ast)
        {
          return self.ty_db.alloc(TypedExpr::Error);
        }
        let object_ty = match widened {
          Some(holding) if fit => holding,
          _ => object_ty,
        };
        let ty = evaluate
          .and_then(|eval| eval(&object_ty, &arg_tys))
          .unwrap_or(ret);
        let ty = if let Ty::Map(..) = object_ty {
          if fit && !self.check_keys_given(method, &arg_tys, ast) {
            return self.ty_db.alloc(TypedExpr::Error);
          }
          self.with_whole_enums(ty)
        } else {
          ty
        };
        let ret_idx = self.ty_db.alloc(TypedExpr::Unresolved);
        self.ty_db.alloc(TypedExpr::FunctionCall {
          args: args.clone(),
          def: *callee,
          ret: ret_idx,
          ty,
        })
      }
      MethodTarget::StaticTrait {
        impl_fn,
        include_receiver,
      } => {
        self.record_method_call(ast, impl_fn);
        let mut call_args = Vec::with_capacity(args.len() + usize::from(include_receiver));
        if include_receiver {
          call_args.push(object);
        }
        call_args.extend(args.iter().copied());
        if include_receiver {
          let holds = self.held_by(scope, callee, object);
          self.held.given = holds.map(|holds| (0, holds)).into_iter().collect();
        }
        let call = self.infer_function_call_impl(scope, &impl_fn, &call_args, ast, module_map);
        self.held.given.clear();
        call
      }
      MethodTarget::TraitSignature {
        trait_name,
        params,
        ret,
      } => {
        if params.len() != args.len() {
          self.push_arity(
            &format!("method `{}` of `{}`", method, trait_name),
            params.len(),
            args.len(),
            ast.span(),
          );
          return self.ty_db.alloc(TypedExpr::Error);
        }
        let ret = match ret {
          Ty::Generic => {
            let gives = self.dispatch_gives(scope, &trait_name, method, args, module_map);
            gives.unwrap_or(Ty::Generic)
          }
          ret => ret,
        };
        let call = self.make_dynamic_method_call(object, method, args, Some(trait_name));
        if let TypedExpr::DynamicMethodCall { ty, .. } = self.ty_db.expr_mut(&call) {
          *ty = ret;
        }
        call
      }
      MethodTarget::Field(field) => {
        self.infer_function_call_impl(scope, &field, args, ast, module_map)
      }
      MethodTarget::FieldSignature { field, params, ret } => {
        if params.len() != args.len() {
          self.push_arity(&field, params.len(), args.len(), ast.span());
          return self.ty_db.alloc(TypedExpr::Error);
        }
        if !self.check_positional_args(scope, method, &params, args, ast, module_map) {
          return self.ty_db.alloc(TypedExpr::Error);
        }
        let call = self.make_dynamic_method_call(object, method, args, None);
        if let TypedExpr::DynamicMethodCall { ty, .. } = self.ty_db.expr_mut(&call) {
          *ty = ret;
        }
        call
      }
      MethodTarget::Learned => {
        if let Err(message) =
          self.refine_function_parameter_method_from_call(&object, method, args, ast)
        {
          self
            .diagnostics
            .push_error("type::arity", message, ast.span());
          return self.ty_db.alloc(TypedExpr::Error);
        }
        self.make_call_beside(object, method, args, module_map)
      }
      MethodTarget::Dynamic => self.make_call_beside(object, method, args, module_map),
      MethodTarget::Dispatch(trait_name, first_impl) => {
        self.record_method_call(ast, first_impl);
        // Typed by the trait's signature, which every impl's result fits, when it declares
        // one: unknown, a `match` arm's type would be taken for another arm's (a `None`).
        let ret = trait_name.as_ref().and_then(|t| {
          self
            .trait_methods(t, module_map)
            .into_iter()
            .find(|(m, _)| m == method)
            .and_then(|(_, ty)| match ty {
              Ty::Function { ret: Some(ret), .. } if !matches!(*ret, Ty::Generic) => Some(*ret),
              _ => None,
            })
        });
        let ret = match &trait_name {
          Some(of) if ret.is_none() => self
            .dispatch_gives(scope, of, method, args, module_map)
            .or_else(|| self.members_give(scope, object, method, args, module_map)),
          _ => ret,
        };
        let call = self.make_dynamic_method_call(object, method, args, trait_name);
        if let (Some(ret), TypedExpr::DynamicMethodCall { ty, .. }) =
          (ret, self.ty_db.expr_mut(&call))
        {
          *ty = ret;
        }
        call
      }
      MethodTarget::Refused((code, title, label, help)) => {
        self.diagnostics.push(
          diagnostics::Diagnostic::error(code, title, ast.span())
            .with_primary_label(label)
            .with_help(help),
        );
        self.ty_db.alloc(TypedExpr::Error)
      }
      // The prelude's use of a built-in method, checked without knowing of any.
      MethodTarget::Missing { .. }
        if self.primitive_methods.is_none() && method.starts_with("__")
          || self.trusts_builtins() =>
      {
        self.make_dynamic_method_call(object, method, args, None)
      }
      MethodTarget::Missing { title, label } => {
        self
          .diagnostics
          .push_labeled("type::unknown_method", title, ast.span(), label);
        self.ty_db.alloc(TypedExpr::Error)
      }
    }
  }
  /// Checks `args` against parameter types `params`, which have no names (a built-in
  /// method's, or a function type's): reports each argument that doesn't fit, by its
  /// position. Whether all fit.
  pub(super) fn check_positional_args(
    &mut self,
    scope: &Scope,
    method: &str,
    params: &[Ty],
    args: &[TypedDatabaseIdx],
    ast: &ast::expr::FunctionCall,
    module_map: Option<&ModuleMap<'_>>,
  ) -> bool {
    let count = params.len();
    let mut all_fit = true;
    for (i, ((formal, arg_idx), arg_ast)) in
      params.iter().zip(args.iter()).zip(ast.args()).enumerate()
    {
      // A value fits by its own type: a struct a parameter of its type (`ps.push(P { x: 1 })`,
      // `ps: [P]`), which its fields alone don't say, and a number one of `number` even
      // when `number` has trait methods.
      let own = self.ty_db.expr(arg_idx).ty();
      let fits = self.conforms(&own, formal, module_map) || self.may_be_given(arg_idx, formal);
      if fits && self.stored_functions_do(scope, *arg_idx, formal, module_map) {
        continue;
      }
      // Otherwise a shape-typed parameter sees its fields and trait methods.
      let actual = if matches!(formal, Ty::Object(_)) {
        self.structural_view(&own, module_map)
      } else {
        own
      };
      let object_label = Self::argument_object_label(&arg_ast);
      let param = match (count, i) {
        (1, _) => format!("`{}`'s parameter", method),
        (_, 0) => format!("`{}`'s first parameter", method),
        (_, 1) => format!("`{}`'s second parameter", method),
        _ => format!("`{}`'s parameter {}", method, i + 1),
      };
      if let Some((title, label)) =
        Ty::parameter_argument_constraint_message(&actual, formal, &object_label, Some(&param))
      {
        self
          .diagnostics
          .push_labeled("type::argument", title, arg_ast.span(), label);
        all_fit = false;
      }
    }
    all_fit
  }
  /// Whether `object` is an object literal, or a variable defined as one: its functions
  /// are followed into (`MethodTarget::Field`), which sees more than their types.
  fn is_object_literal(&self, scope: &Scope, object: TypedDatabaseIdx) -> bool {
    match self.ty_db.expr(&object) {
      TypedExpr::Object { .. } => true,
      TypedExpr::VariableRef { .. } => matches!(
        self.referent(scope, object).map(|d| self.ty_db.expr(&d)),
        Some(TypedExpr::Object { .. })
      ),
      _ => false,
    }
  }
}
