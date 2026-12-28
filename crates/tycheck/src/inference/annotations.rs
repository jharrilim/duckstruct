//! Type annotations: turning written types into `Ty`, and struct field types.
//! See docs/design/type-annotations.md.

use hir::ty::TypeExpr;

use super::*;

impl TyCheck {
  /// Enum `name` as a type (with type arguments `args`, which its variants share): the
  /// union of its variants.
  pub fn enum_ty(&self, name: &str, args: &[Ty]) -> Ty {
    Ty::union(
      self
        .enum_variants
        .get(name)
        .into_iter()
        .flatten()
        .map(|v| Ty::Instance(v.into(), args.to_vec(), None))
        .collect::<Vec<_>>(),
    )
  }

  /// The type parameters of struct (or enum variant) `name`, here or in a dependency.
  pub(super) fn params_of(&self, name: &str, module_map: Option<&ModuleMap<'_>>) -> Vec<String> {
    if let Some(params) = self.struct_params.get(name) {
      return params.clone();
    }
    module_map
      .and_then(|m| {
        m.values()
          .find_map(|dep| dep.struct_params.get(name).cloned())
      })
      .unwrap_or_default()
  }

  /// `args` written for `name`, which takes `params`: reported when the counts differ
  /// (then none, so nothing is assumed about them).
  fn checked_args(&mut self, name: &str, params: usize, args: Vec<Ty>, span: TextRange) -> Vec<Ty> {
    if args.is_empty() || args.len() == params {
      return args;
    }
    let message = if params == 0 {
      format!("`{}` takes no type arguments", name)
    } else {
      format!(
        "`{}` takes {} type argument{}, but {} {} given",
        name,
        params,
        if params == 1 { "" } else { "s" },
        args.len(),
        if args.len() == 1 { "was" } else { "were" }
      )
    };
    self.diagnostics.push_labeled(
      "type::type_arguments",
      message,
      span,
      format!("expected {}", params),
    );
    Vec::new()
  }

  /// `ty` with each type parameter replaced by its argument in `bindings` (unknown when
  /// it has none). For backends laying out generic structs.
  pub fn substitute_params(ty: &Ty, bindings: &FxIndexMap<String, Ty>) -> Ty {
    Self::substitute(ty, bindings)
  }

  /// `ty` with each type parameter replaced by its argument in `bindings` (unknown when
  /// it has none).
  pub(super) fn substitute(ty: &Ty, bindings: &FxIndexMap<String, Ty>) -> Ty {
    let sub = |t: &Ty| Self::substitute(t, bindings);
    match ty {
      Ty::Param(name) => bindings.get(name.as_str()).cloned().unwrap_or(Ty::Generic),
      Ty::Instance(name, args, _) => Ty::Instance(*name, args.iter().map(sub).collect(), None),
      Ty::Array(ArrayTy::Of(e)) => Ty::array_of(sub(e)),
      Ty::Array(ArrayTy::Elements(es)) => Ty::array_elements(es.iter().map(sub).collect()),
      Ty::Tuple(parts) => Ty::Tuple(parts.iter().map(sub).collect()),
      Ty::Object(Some(fields)) => Ty::Object(Some(
        fields.iter().map(|(k, v)| (k.clone(), sub(v))).collect(),
      )),
      Ty::Function { params, ret } => Ty::Function {
        params: params.iter().map(sub).collect(),
        ret: ret.as_ref().map(|r| Box::new(sub(r))),
      },
      Ty::Union(members) => {
        let subbed: Vec<Ty> = members.iter().map(sub).collect();
        // `T | [T]` with `T` unknown takes anything: a union would drop the unknown member
        // and leave only the array.
        let unknown = members
          .iter()
          .zip(&subbed)
          .any(|(m, s)| matches!((m, s), (Ty::Param(_), Ty::Generic)));
        if unknown {
          Ty::Generic
        } else {
          Ty::union(subbed)
        }
      }
      Ty::Task(t) => Ty::Task(Box::new(sub(t))),
      Ty::Channel(t) => Ty::Channel(Box::new(sub(t))),
      Ty::Map(k, v) => Ty::Map(Box::new(sub(k)), Box::new(sub(v))),
      other => other.clone(),
    }
  }

  /// The fields of an instance of `name` with type arguments `args`: the declared fields
  /// with the struct's type parameters replaced by them.
  pub(super) fn instance_fields(
    &self,
    name: &str,
    args: &[Ty],
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Vec<(String, Ty)>> {
    let fields = self.struct_fields_of(name, module_map)?;
    let params = self.params_of(name, module_map);
    if params.is_empty() {
      return Some(fields);
    }
    let bindings: FxIndexMap<String, Ty> = params
      .into_iter()
      .zip(args.iter().cloned().chain(std::iter::repeat(Ty::Generic)))
      .collect();
    Some(
      fields
        .into_iter()
        .map(|(n, t)| (n, Self::substitute(&t, &bindings)))
        .collect(),
    )
  }

  /// Whether a value of type `ty` can't have an array in it, at any depth: `false` when it isn't
  /// known. (Not a type that's in itself, which isn't followed for long.)
  pub fn holds_no_array(&self, ty: &Ty) -> bool {
    self.without_arrays(ty, 4)
  }

  fn without_arrays(&self, ty: &Ty, depth: usize) -> bool {
    let Some(deeper) = depth.checked_sub(1) else {
      return false;
    };
    match ty {
      Ty::Number(..) | Ty::String(_) | Ty::Boolean(_) => true,
      Ty::Object(Some(fields)) => fields.values().all(|t| self.without_arrays(t, deeper)),
      Ty::Tuple(parts) => parts.iter().all(|t| self.without_arrays(t, deeper)),
      Ty::Union(members) => members.iter().all(|t| self.without_arrays(t, deeper)),
      Ty::Instance(name, args, _) => self
        .instance_fields(name, args, None)
        .is_some_and(|fields| fields.iter().all(|(_, t)| self.without_arrays(t, deeper))),
      _ => false,
    }
  }

  /// [`TyCheck::instance_fields`]'s field `field`.
  pub(super) fn instance_field(
    &self,
    name: &str,
    args: &[Ty],
    field: &str,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Ty> {
    let Some(fields) = self.declared_fields(name) else {
      let fields = self.instance_fields(name, args, module_map)?;
      return fields.into_iter().find(|(n, _)| n == field).map(|f| f.1);
    };
    let (_, ty) = fields.iter().find(|(n, _)| n == field)?;
    let params = self.params_of(name, module_map);
    if params.is_empty() || !Self::mentions_param(ty) {
      return Some(ty.clone());
    }
    let bindings = params
      .into_iter()
      .zip(args.iter().cloned().chain(std::iter::repeat(Ty::Generic)))
      .collect();
    Some(Self::substitute(ty, &bindings))
  }

  /// `E::X` where enum `E` has no variant `X`.
  pub(super) fn push_no_variant(&mut self, enum_name: &str, variant: &str, span: TextRange) {
    let variants: Vec<String> = self
      .enum_variants
      .get(enum_name)
      .into_iter()
      .flatten()
      .map(|v| format!("`{}`", v))
      .collect();
    self.diagnostics.push(
      Diagnostic::error(
        "type::unknown_variant",
        format!("enum `{}` has no variant `{}`", enum_name, variant),
        span,
      )
      .with_primary_label("not one of its variants".to_string())
      .with_help(format!("its variants are {}", variants.join(", "))),
    );
  }

  /// A written name (`Point`, `shapes::Point`, `Pair<A, B>`, `E::V`, a type parameter) as
  /// a type, with its type arguments already resolved.
  fn resolve_named(
    &mut self,
    path: &[String],
    args: Vec<Ty>,
    span: TextRange,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Ty {
    match path {
      [name] => match name.as_str() {
        // `number` (any number type), `i32`, `f64`, ...
        n if crate::typed_hir::NumTy::from_name(n).is_some() => {
          Ty::num(crate::typed_hir::NumTy::from_name(n).unwrap_or(crate::typed_hir::NumTy::Any))
        }
        "string" => Ty::String(None),
        "bytes" => Ty::Bytes(None),
        "boolean" => Ty::Boolean(None),
        "array" => Ty::any_array(),
        "object" => Ty::Object(None),
        // A part the annotation doesn't say (`f(_): boolean`): worked out, as for a
        // parameter without one.
        "_" => Ty::Generic,
        // `Task<T>`: what calling an async function gives.
        // (Unless the program has a `Task` of its own.)
        "Task" if !self.struct_names.contains(name) && !self.enum_variants.contains_key(name) => {
          let args = self.checked_args(name, 1, args, span);
          Ty::Task(Box::new(args.into_iter().next().unwrap_or(Ty::Generic)))
        }
        // A type parameter, in the body of the function that has it.
        _ if self.body_type_params.contains_key(name) => self.body_type_params[name].clone(),
        // A type parameter of the declaration being checked.
        _ if self.type_param_scope.contains(name) => Ty::Param(name.into()),
        _ if self.struct_names.contains(name) => {
          let params = self.params_of(name, module_map).len();
          let args = self.checked_args(name, params, args, span);
          Ty::Instance(name.into(), args, None)
        }
        // An enum: any of its variants, which share its type parameters.
        _ if self.enum_variants.contains_key(name) => {
          let params = self.enum_variants[name]
            .first()
            .map(|v| self.params_of(v, module_map).len())
            .unwrap_or(0);
          let args = self.checked_args(name, params, args, span);
          self.enum_ty(name, &args)
        }
        // A trait: any value whose type implements it.
        _ if self.trait_names.contains(name) || self.trait_requirements.contains_key(name) => {
          Ty::Trait(name.into())
        }
        // `Map<K, V>`, unless the program has a `Map` of its own.
        "Map" | hir::MAP => {
          let mut args = self.checked_args("Map", 2, args, span).into_iter();
          let mut next = || args.next().unwrap_or(Ty::Generic);
          let (key, value) = (next(), next());
          if !self.check_map_key(&key, span) {
            return Ty::Error;
          }
          Ty::Map(Box::new(key), Box::new(value))
        }
        // `Channel<T>`, unless the program has a `Channel` of its own.
        "Channel" | hir::CHANNEL => {
          let args = self.checked_args("Channel", 1, args, span);
          Ty::Channel(Box::new(args.into_iter().next().unwrap_or(Ty::Generic)))
        }
        _ if self.host_alias(name).is_some() => {
          self.checked_args(name, 0, args, span);
          let ty = self.host_alias(name).unwrap_or(TypeExpr::Missing);
          self.resolve_type(&ty, module_map)
        }
        _ if self.host_named(name).is_some() => {
          self.checked_args(name, 0, args, span);
          self.host_named(name).unwrap_or(Ty::Error)
        }
        _ => {
          self.diagnostics.push_labeled(
            "type::unknown_type",
            format!("cannot find type `{}` in this scope", name),
            span,
            "not a type, struct or trait name".to_string(),
          );
          Ty::Error
        }
      },
      // `E::A`: an enum's variant.
      [enum_name, variant]
        if self
          .struct_names
          .contains(&format!("{}::{}", enum_name, variant)) =>
      {
        let name = format!("{}::{}", enum_name, variant);
        let params = self.params_of(&name, module_map).len();
        let args = self.checked_args(&name, params, args, span);
        Ty::Instance(name.into(), args, None)
      }
      [enum_name, variant] if self.enum_variants.contains_key(enum_name) => {
        self.push_no_variant(enum_name, variant, span);
        Ty::Error
      }
      [module @ .., name] => {
        let mod_key = module.join("::");
        match module_map.and_then(|m| m.get(&mod_key)) {
          Some(dep) if dep.struct_fields.contains_key(name) => {
            let params = dep.struct_params.get(name).map(Vec::len).unwrap_or(0);
            let args = self.checked_args(name, params, args, span);
            Ty::Instance(name.into(), args, None)
          }
          Some(_) => {
            self.diagnostics.push_labeled(
              "type::unknown_type",
              format!("module `{}` has no struct `{}`", mod_key, name),
              span,
              "not found in the module".to_string(),
            );
            Ty::Error
          }
          None => {
            self.diagnostics.push_labeled(
              "type::undefined",
              format!("cannot find module `{}`", mod_key),
              span,
              "not found".to_string(),
            );
            Ty::Error
          }
        }
      }
      [] => Ty::Error,
    }
  }

  /// The `Ty` a written type stands for. Unknown names are reported and become `Ty::Error`.
  ///
  /// `[T]` checks `T` but becomes "any array" (`Ty::Array(None)`): `Ty` can describe an
  /// array's elements one by one, not "every element is `T`".
  pub(super) fn resolve_type(&mut self, ty: &TypeExpr, module_map: Option<&ModuleMap<'_>>) -> Ty {
    match ty {
      TypeExpr::Missing => Ty::Generic,
      TypeExpr::Named { path, args, span } => {
        let args: Vec<Ty> = args
          .iter()
          .map(|a| self.resolve_type(a, module_map))
          .collect();
        self.resolve_named(path, args, *span, module_map)
      }
      // `[T]`: an array whose every element is `T`.
      TypeExpr::Array(elem) => Ty::array_of(self.resolve_type(elem, module_map)),
      // `(A, B)`: so many elements, of these types.
      TypeExpr::Tuple(elements) => Ty::Tuple(
        elements
          .iter()
          .map(|t| self.resolve_type(t, module_map))
          .collect(),
      ),
      // `A | B`: a value of either.
      TypeExpr::Union(members) => Ty::union(
        members
          .iter()
          .map(|m| self.resolve_type(m, module_map))
          .collect::<Vec<_>>(),
      ),
      TypeExpr::Shape(fields) => Ty::Object(Some(
        fields
          .iter()
          .map(|(name, t)| (name.clone(), self.resolve_type(t, module_map)))
          .collect(),
      )),
      // (A C function pointer's, outside a C function's parameters, was reported where it's
      // written: its parameters but `context`.)
      TypeExpr::Function { params, ret } | TypeExpr::CFunction { params, ret, .. } => {
        Ty::Function {
          params: params
            .iter()
            .filter(|t| !t.is_context())
            .map(|t| self.resolve_type(t, module_map))
            .collect(),
          ret: Some(Box::new(
            ret
              .as_ref()
              .map(|t| self.resolve_type(t, module_map))
              .unwrap_or(Ty::Generic),
          )),
        }
      }
    }
  }

  /// Where to report a problem with a struct field: its type's span, when it has one.
  pub(super) fn struct_field_span(&self, ty: &TypeExpr) -> TextRange {
    match ty {
      TypeExpr::Named { span, .. } => *span,
      _ => TextRange::default(),
    }
  }

  /// The declared fields of struct `name`, here or in a dependency module.
  pub(super) fn struct_fields_of(
    &self,
    name: &str,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Vec<(String, Ty)>> {
    if let Some(fields) = self.declared_fields(name) {
      return Some(fields.clone());
    }
    module_map?
      .values()
      .find_map(|dep| dep.struct_fields.get(name).cloned())
  }

  /// Whether a value of type `actual` fits declared type `declared`. A struct-typed slot
  /// takes that struct (by name); a shape-typed one takes any value with those fields,
  /// struct instances included.
  pub(super) fn conforms(
    &self,
    actual: &Ty,
    declared: &Ty,
    module_map: Option<&ModuleMap<'_>>,
  ) -> bool {
    if Self::mentions_trait(declared) {
      return self.fits(actual, declared);
    }
    if self.is_any_js(declared) {
      return true;
    }
    Ty::assignable_from(actual, declared)
      || (matches!(declared, Ty::Object(_))
        && Ty::assignable_from(&self.structural_view(actual, module_map), declared))
  }

  /// The trait methods implemented for type key `for_type` (a struct name, `number`, ...),
  /// as function types of the right arity.
  pub(super) fn implemented_methods(&self, for_type: &str) -> Vec<(String, Ty)> {
    self.note_type(for_type);
    let mut methods: Vec<(String, Ty)> = self
      .trait_impl_methods
      .keys()
      .filter(|(_, t, _)| t == for_type)
      .map(|(trait_name, _, method)| (trait_name, method))
      // And those of an impl that's being checked, which may call them on others of its type.
      .chain(self.methods_being_made(for_type))
      .map(|(trait_name, method)| {
        let arity = self
          .trait_requirements
          .get(trait_name)
          .and_then(|m| m.get(method))
          .copied()
          .unwrap_or(1);
        // One with defaults takes fewer arguments too, which no function type says.
        let defaults = self.method_defaults(trait_name, method);
        if defaults.iter().any(Option::is_some) {
          return (method.clone(), Ty::Generic);
        }
        (method.clone(), Self::loose_method_ty(arity))
      })
      .collect();
    methods.sort_by(|a, b| a.0.cmp(&b.0));
    methods.dedup_by(|a, b| a.0 == b.0);
    methods
  }

  /// A method of `arity` parameters (the receiver among them) as a function type of
  /// unknown parameter and return types, for duck-typed checks.
  fn loose_method_ty(arity: usize) -> Ty {
    Ty::Function {
      params: vec![Ty::Generic; arity.saturating_sub(1)],
      ret: Some(Box::new(Ty::Generic)),
    }
  }

  /// Whether `ty` has a trait type in it (directly, in a union or as an array element),
  /// so checking against it needs `fits`.
  pub(super) fn mentions_trait(ty: &Ty) -> bool {
    match ty {
      Ty::Trait(_) => true,
      Ty::Union(ms) => ms.iter().any(Self::mentions_trait),
      Ty::Array(ArrayTy::Of(elem)) => Self::mentions_trait(elem),
      _ => false,
    }
  }

  /// Whether `ty` has a trait type anywhere in it: inside a function's parameters or
  /// result, a type argument, a task, a field.
  pub(super) fn mentions_trait_anywhere(ty: &Ty) -> bool {
    match ty {
      Ty::Trait(_) => true,
      Ty::Union(ms) => ms.iter().any(Self::mentions_trait_anywhere),
      Ty::Array(ArrayTy::Of(elem)) => Self::mentions_trait_anywhere(elem),
      Ty::Array(ArrayTy::Elements(es)) => es.iter().any(Self::mentions_trait_anywhere),
      Ty::Function { params, ret } => {
        params.iter().any(Self::mentions_trait_anywhere)
          || ret.as_deref().is_some_and(Self::mentions_trait_anywhere)
      }
      Ty::Instance(_, args, _) => args.iter().any(Self::mentions_trait_anywhere),
      Ty::Task(t) | Ty::Channel(t) => Self::mentions_trait_anywhere(t),
      Ty::Map(k, v) => Self::mentions_trait_anywhere(k) || Self::mentions_trait_anywhere(v),
      Ty::Object(Some(fields)) => fields.values().any(Self::mentions_trait_anywhere),
      _ => false,
    }
  }

  /// When `actual` fits `required` but for a trait type inside it: the first type that
  /// doesn't implement the trait it's in the place of, and the trait.
  pub(super) fn trait_misfit(&self, actual: &Ty, required: &Ty) -> Option<(Ty, String)> {
    let first: std::cell::RefCell<Option<(Ty, String)>> = std::cell::RefCell::new(None);
    let fits = Ty::assignable_with(actual, required, &|a, name| {
      let ok = self.implements(a, name);
      if !ok && first.borrow().is_none() {
        *first.borrow_mut() = Some((a.clone(), name.to_string()));
      }
      ok
    });
    if fits {
      None
    } else {
      first.into_inner()
    }
  }

  /// Whether `ty`'s type implements trait `name`: a struct or primitive (`number`,
  /// `string`, `boolean`) needs an `impl` of it, or, where it's an operator's, that operator; a
  /// union, every member; a value of that trait type does. Objects are duck-typed, as
  /// everywhere: an object type fits (its own methods are called), since the checker can't tell
  /// an object literal from the type it has learned for a duck-typed parameter, whose real type
  /// is checked at each call.
  pub(super) fn implements(&self, ty: &Ty, name: &str) -> bool {
    match ty {
      Ty::Generic | Ty::Error | Ty::Object(_) => true,
      Ty::Trait(t) => t == name,
      Ty::Union(ms) => ms.iter().all(|m| self.implements(m, name)),
      other => Self::receiver_type_key(other).is_some_and(|key| {
        self.note_type(&key);
        self.has_impl(name, &key)
      }),
    }
  }

  /// Whether a value of type `actual` fits `required` when `required` may have trait types
  /// in it: `Ty::assignable_from`, with trait types checked against the impls wherever
  /// they are.
  pub(super) fn fits(&self, actual: &Ty, required: &Ty) -> bool {
    match (required, actual) {
      (_, Ty::Generic | Ty::Error) => true,
      (Ty::Trait(name), a) => self.implements(a, name),
      (r, Ty::Union(ams)) => ams.iter().all(|a| self.fits(a, r)),
      (Ty::Union(rs), a) => rs.iter().any(|r| self.fits(a, r)),
      // Trait types anywhere inside (a function's result, a type argument): checked
      // against the impls too.
      _ => Ty::assignable_with(actual, required, &|a, name| self.implements(a, name)),
    }
  }

  /// The methods of trait `name` as function types (parameters after the receiver, and
  /// the return type, from the trait's annotations where it has them).
  pub(super) fn trait_methods(
    &mut self,
    name: &str,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Vec<(String, Ty)> {
    let arities = self
      .trait_requirements
      .get(name)
      .cloned()
      .unwrap_or_default();
    let sigs = self.trait_signatures.get(name).cloned().unwrap_or_default();
    arities
      .into_iter()
      .map(|(method, arity)| {
        let sig = sigs.get(&method);
        let params = (1..arity)
          .map(|i| {
            sig
              .and_then(|s| s.param_types.get(i).cloned().flatten())
              .map(|t| self.resolve_type(&t, module_map))
              .unwrap_or(Ty::Generic)
          })
          .collect();
        let ret = sig
          .and_then(|s| s.ret.clone())
          .map(|t| self.resolve_type(&t, module_map))
          .unwrap_or(Ty::Generic);
        (
          method,
          Ty::Function {
            params,
            ret: Some(Box::new(ret)),
          },
        )
      })
      .collect()
  }

  /// Where to report a problem with an annotation: its span, when the type has one.
  pub(super) fn type_span(&self, ty: &TypeExpr) -> TextRange {
    self.struct_field_span(ty)
  }

  /// Whether some trait impl for struct `name` provides a method called `method`.
  pub(super) fn struct_has_trait_method(&self, name: &str, method: &str) -> bool {
    self.note_type(name);
    self
      .trait_impl_methods
      .keys()
      .any(|(_, for_type, m)| for_type == name && m == method)
  }

  /// `actual` as [`TyCheck::structural_view`] shows it, and so too each of its fields that
  /// `required`, a learned duck type, reads a field of (`p.pos.x` makes `p` a
  /// `{ pos: { x: _ } }`, which a struct whose `pos` is a `Point` meets). A field that
  /// isn't an object or a struct is left to the function's body, checked with it, to
  /// judge: it's shown as what's required. A value that may be of several types (an enum's
  /// variants) is shown as one of them where each has what's required, and else as it is.
  pub(super) fn structural_view_as(
    &self,
    actual: &Ty,
    required: &Ty,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Ty {
    if let Ty::Union(members) = actual {
      let mut views = members
        .iter()
        .map(|member| self.structural_view_as(member, required, module_map));
      let first = views.next().filter(|v| Ty::assignable_from(v, required));
      return match first {
        Some(view) if views.all(|v| Ty::assignable_from(&v, required)) => view,
        _ => actual.clone(),
      };
    }
    let view = self.structural_view(actual, module_map);
    let (Ty::Object(Some(required)), Ty::Object(Some(mut fields))) = (required, view.clone())
    else {
      return view;
    };
    for (name, required) in required {
      if let (Ty::Object(Some(_)), Some(field)) = (required, fields.get_mut(name)) {
        *field = match field {
          Ty::Object(Some(_)) | Ty::Instance(..) => {
            self.structural_view_as(field, required, module_map)
          }
          _ => required.clone(),
        };
      }
    }
    Ty::Object(Some(fields))
  }

  /// `ty` as the object of what it provides, so duck-typed checks ("must provide `x`") see
  /// it: a struct instance shows its declared fields, and an array its built-in methods
  /// (`length`, `push`) with their signatures, so `f last(xs) { xs.length() }` takes an
  /// array. Other types are unchanged.
  pub(super) fn structural_view(&self, ty: &Ty, module_map: Option<&ModuleMap<'_>>) -> Ty {
    match ty {
      // A struct's fields, plus the trait methods it implements.
      Ty::Instance(name, args, _) => match self.instance_fields(name, args, module_map) {
        Some(fields) => {
          let mut all: FxIndexMap<String, Ty> = fields.into_iter().collect();
          all.extend(self.implemented_methods(name));
          Ty::Object(Some(all))
        }
        None => ty.clone(),
      },
      // A primitive with trait impls: its trait methods.
      Ty::Number(..) | Ty::String(_) | Ty::Boolean(_) => {
        let key = Self::receiver_type_key(ty).expect("a primitive has a key");
        let methods = self.implemented_methods(&key);
        if methods.is_empty() {
          ty.clone()
        } else {
          Ty::Object(Some(methods.into_iter().collect()))
        }
      }
      // A trait-typed value: its trait's methods.
      Ty::Trait(name) => Ty::Object(Some(
        self
          .trait_requirements
          .get(name.as_str())
          .map(|methods| {
            methods
              .iter()
              .map(|(m, arity)| {
                let defaults = self.method_defaults(name, m);
                match defaults.iter().any(Option::is_some) {
                  true => (m.clone(), Ty::Generic),
                  false => (m.clone(), Self::loose_method_ty(*arity)),
                }
              })
              .collect()
          })
          .unwrap_or_default(),
      )),
      // An array's built-in methods, then those trait impls for `array` add. And a map's.
      Ty::Array(_) | Ty::Map(..) | Ty::Channel(_) => {
        let (kind, key) = match ty {
          Ty::Map(..) => (PrimitiveReceiverKind::Map, super::maps::IMPL_KEY),
          Ty::Channel(_) => (PrimitiveReceiverKind::Channel, hir::CHANNEL),
          _ => (PrimitiveReceiverKind::Array, "array"),
        };
        let mut methods: FxIndexMap<String, Ty> = self
          .primitive_methods
          .iter()
          .flat_map(|all| all.iter())
          .filter(|d| d.receiver == kind)
          .filter_map(|d| (d.signature)(ty).map(|sig| (d.name.to_string(), sig)))
          .collect();
        for (name, method) in self.implemented_methods(key) {
          methods.entry(name).or_insert(method);
        }
        Ty::Object(Some(methods))
      }
      _ => ty.clone(),
    }
  }
}
