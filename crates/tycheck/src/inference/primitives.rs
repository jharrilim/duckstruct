use super::*;

impl TyCheck {
  pub(super) fn lookup_primitive_descriptor(
    &self,
    receiver_ty: &Ty,
    field: &str,
  ) -> Option<&'static PrimitiveMethodDescriptor> {
    let slice = self.primitive_methods.as_ref()?;
    let kind = match receiver_ty {
      Ty::Array(_) => PrimitiveReceiverKind::Array,
      Ty::String(_) => PrimitiveReceiverKind::String,
      Ty::Bytes(_) => PrimitiveReceiverKind::Bytes,
      Ty::Map(..) => PrimitiveReceiverKind::Map,
      Ty::Channel(_) => PrimitiveReceiverKind::Channel,
      _ => return None,
    };
    slice.iter().find(|d| d.receiver == kind && d.name == field)
  }

  /// Whether some primitive type has a built-in method `name` (`length`, `slice`, ...).
  /// A parameter whose type is being learned learns nothing from using one: it may be a
  /// string or an array, so the call is dispatched when the program runs.
  pub(super) fn is_builtin_method_name(&self, name: &str) -> bool {
    self.trusts_builtins()
      || self
        .primitive_methods
        .is_some_and(|methods| methods.iter().any(|d| d.name == name))
  }

  /// A parameter without an annotation: its type is learned from how it's used.
  pub(super) fn is_learned_parameter(&self, idx: &TypedDatabaseIdx) -> bool {
    matches!(self.ty_db.expr(idx), TypedExpr::FunctionParameter { .. })
      && !self.annotated_params.contains(idx)
  }

  pub(super) fn is_primitive_builtin_field(
    &self,
    typed_object: &TypedDatabaseIdx,
    field: &str,
  ) -> bool {
    let ty = self.ty_db.expr(typed_object).ty_ref();
    self.lookup_primitive_descriptor(&ty, field).is_some()
  }
}
