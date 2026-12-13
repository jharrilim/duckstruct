//! Type annotations: turning written types into `Ty`, and struct field types.
//! See docs/design/type-annotations.md.

use hir::ty::TypeExpr;

use super::*;

impl TyCheck {
  /// Enum `name` as a type: the union of its variants.
  pub(super) fn enum_ty(&self, name: &str) -> Ty {
    Ty::union(
      self
        .enum_variants
        .get(name)
        .into_iter()
        .flatten()
        .map(|v| Ty::Instance(v.clone()))
        .collect::<Vec<_>>(),
    )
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

  /// The `Ty` a written type stands for. Unknown names are reported and become `Ty::Error`.
  ///
  /// `[T]` checks `T` but becomes "any array" (`Ty::Array(None)`): `Ty` can describe an
  /// array's elements one by one, not "every element is `T`".
  pub(super) fn resolve_type(&mut self, ty: &TypeExpr, module_map: Option<&ModuleMap<'_>>) -> Ty {
    match ty {
      TypeExpr::Missing => Ty::Generic,
      TypeExpr::Named { path, span } => match path.as_slice() {
        [name] => match name.as_str() {
          "number" => Ty::Number(None),
          "string" => Ty::String(None),
          "boolean" => Ty::Boolean(None),
          "array" => Ty::any_array(),
          "object" => Ty::Object(None),
          _ if self.struct_names.contains(name) => Ty::Instance(name.clone()),
          // An enum: any of its variants.
          _ if self.enum_variants.contains_key(name) => self.enum_ty(name),
          // A trait: any value whose type implements it.
          _ if self.trait_names.contains(name) || self.trait_requirements.contains_key(name) => {
            Ty::Trait(name.clone())
          }
          _ => {
            self.diagnostics.push_labeled(
              "type::unknown_type",
              format!("cannot find type `{}` in this scope", name),
              *span,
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
          Ty::Instance(format!("{}::{}", enum_name, variant))
        }
        [enum_name, variant] if self.enum_variants.contains_key(enum_name) => {
          self.push_no_variant(enum_name, variant, *span);
          Ty::Error
        }
        [module @ .., name] => {
          let mod_key = module.join("::");
          match module_map.and_then(|m| m.get(&mod_key)) {
            Some(dep) if dep.struct_fields.contains_key(name) => Ty::Instance(name.clone()),
            Some(_) => {
              self.diagnostics.push_labeled(
                "type::unknown_type",
                format!("module `{}` has no struct `{}`", mod_key, name),
                *span,
                "not found in the module".to_string(),
              );
              Ty::Error
            }
            None => {
              self.diagnostics.push_labeled(
                "type::undefined",
                format!("cannot find module `{}`", mod_key),
                *span,
                "not found".to_string(),
              );
              Ty::Error
            }
          }
        }
        [] => Ty::Error,
      },
      // `[T]`: an array whose every element is `T`.
      TypeExpr::Array(elem) => Ty::array_of(self.resolve_type(elem, module_map)),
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
      TypeExpr::Function { params, ret } => Ty::Function {
        params: params
          .iter()
          .map(|t| self.resolve_type(t, module_map))
          .collect(),
        ret: Some(Box::new(
          ret
            .as_ref()
            .map(|t| self.resolve_type(t, module_map))
            .unwrap_or(Ty::Generic),
        )),
      },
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
    if let Some(fields) = self.struct_fields.get(name) {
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
    Ty::assignable_from(actual, declared)
      || (matches!(declared, Ty::Object(_))
        && Ty::assignable_from(&self.structural_view(actual, module_map), declared))
  }

  /// The trait methods implemented for type key `for_type` (a struct name, `number`, ...),
  /// as function types of the right arity.
  fn implemented_methods(&self, for_type: &str) -> Vec<(String, Ty)> {
    let mut methods: Vec<(String, Ty)> = self
      .trait_impl_methods
      .keys()
      .filter(|(_, t, _)| t == for_type)
      .map(|(trait_name, _, method)| {
        let arity = self
          .trait_requirements
          .get(trait_name)
          .and_then(|m| m.get(method))
          .copied()
          .unwrap_or(1);
        (method.clone(), Self::loose_method_ty(arity))
      })
      .collect();
    methods.sort_by(|a, b| a.0.cmp(&b.0));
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

  /// Whether `ty`'s type implements trait `name`: a struct or primitive (`number`,
  /// `string`, `boolean`) needs an `impl` of it; a union, every member; a value of that
  /// trait type does. Objects are duck-typed, as everywhere: an object type fits (its own
  /// methods are called), since the checker can't tell an object literal from the type it
  /// has learned for a duck-typed parameter, whose real type is checked at each call.
  pub(super) fn implements(&self, ty: &Ty, name: &str) -> bool {
    match ty {
      Ty::Generic | Ty::Error | Ty::Object(_) => true,
      Ty::Trait(t) => t == name,
      Ty::Union(ms) => ms.iter().all(|m| self.implements(m, name)),
      other => Self::receiver_type_key(other)
        .is_some_and(|key| self.impl_registry.contains(&(name.to_string(), key))),
    }
  }

  /// Whether a value of type `actual` fits `required` when `required` may have trait types
  /// in it: `Ty::assignable_from`, with trait types checked against the impls.
  pub(super) fn fits(&self, actual: &Ty, required: &Ty) -> bool {
    match (required, actual) {
      (_, Ty::Generic | Ty::Error) => true,
      (Ty::Trait(name), a) => self.implements(a, name),
      (r, Ty::Union(ams)) => ams.iter().all(|a| self.fits(a, r)),
      (Ty::Union(rs), a) => rs.iter().any(|r| self.fits(a, r)),
      (Ty::Array(ArrayTy::Of(r)), Ty::Array(a)) => match a {
        ArrayTy::Elements(es) => es.iter().all(|e| self.fits(e, r)),
        ArrayTy::Of(e) => self.fits(e, r),
      },
      _ => Ty::assignable_from(actual, required),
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
    self
      .trait_impl_methods
      .keys()
      .any(|(_, for_type, m)| for_type == name && m == method)
  }

  /// `ty` as the object of what it provides, so duck-typed checks ("must provide `x`") see
  /// it: a struct instance shows its declared fields, and an array its built-in methods
  /// (`length`, `push`) with their signatures, so `f last(xs) { xs.length() }` takes an
  /// array. Other types are unchanged.
  pub(super) fn structural_view(&self, ty: &Ty, module_map: Option<&ModuleMap<'_>>) -> Ty {
    match ty {
      // A struct's fields, plus the trait methods it implements.
      Ty::Instance(name) => match self.struct_fields_of(name, module_map) {
        Some(fields) => {
          let mut all: FxIndexMap<String, Ty> = fields.into_iter().collect();
          all.extend(self.implemented_methods(name));
          Ty::Object(Some(all))
        }
        None => ty.clone(),
      },
      // A primitive with trait impls: its trait methods.
      Ty::Number(_) | Ty::String(_) | Ty::Boolean(_) => {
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
          .get(name)
          .map(|methods| {
            methods
              .iter()
              .map(|(m, arity)| (m.clone(), Self::loose_method_ty(*arity)))
              .collect()
          })
          .unwrap_or_default(),
      )),
      Ty::Array(_) => {
        let methods = self
          .primitive_methods
          .iter()
          .flat_map(|all| all.iter())
          .filter(|d| d.receiver == PrimitiveReceiverKind::Array)
          .filter_map(|d| (d.signature)(ty).map(|sig| (d.name.to_string(), sig)))
          .collect();
        Ty::Object(Some(methods))
      }
      _ => ty.clone(),
    }
  }
}
