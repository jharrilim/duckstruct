//! Type annotations: turning written types into `Ty`, and struct field types.
//! See docs/design/type-annotations.md.

use hir::ty::TypeExpr;

use super::*;

impl TyCheck {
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
          _ => {
            self.diagnostics.push_error(
              "type::unknown_type",
              format!("unknown type `{}`", name),
              *span,
            );
            Ty::Error
          }
        },
        [module @ .., name] => {
          let mod_key = module.join("::");
          match module_map.and_then(|m| m.get(&mod_key)) {
            Some(dep) if dep.struct_fields.contains_key(name) => Ty::Instance(name.clone()),
            Some(_) => {
              self.diagnostics.push_error(
                "type::unknown_type",
                format!("module `{}` has no struct `{}`", mod_key, name),
                *span,
              );
              Ty::Error
            }
            None => {
              self.diagnostics.push_error(
                "type::unknown_type",
                format!("unknown module `{}`", mod_key),
                *span,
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
    Ty::assignable_from(actual, declared)
      || (matches!(declared, Ty::Object(_))
        && Ty::assignable_from(&self.structural_view(actual, module_map), declared))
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
      Ty::Instance(name) => match self.struct_fields_of(name, module_map) {
        Some(fields) => Ty::Object(Some(fields.into_iter().collect())),
        None => ty.clone(),
      },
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
