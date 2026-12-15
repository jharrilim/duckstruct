//! Which built-in methods (`PRIMITIVE_METHODS` in the standard library) the LLVM backend
//! implements. Array methods are lowered in `method_call`; string and bytes methods are
//! generated functions (`string_methods`, `bytes_methods`).

use tycheck::primitive_methods::PrimitiveReceiverKind;

/// The built-in methods of arrays.
pub(crate) const ARRAY_METHODS: &[&str] = &["length", "push", "to_bytes", "join"];

/// Whether the LLVM backend implements built-in `method` of `receiver`.
pub fn implements(receiver: PrimitiveReceiverKind, method: &str) -> bool {
  match receiver {
    PrimitiveReceiverKind::Array => ARRAY_METHODS.contains(&method),
    PrimitiveReceiverKind::String => super::string_methods::StrMethod::from_name(method).is_some(),
    PrimitiveReceiverKind::Bytes => super::bytes_methods::BytesMethod::from_name(method).is_some(),
  }
}

/// Whether some receiver has a built-in `method` (a call of it is lowered by kind).
pub(crate) fn is_builtin_name(method: &str) -> bool {
  implements(PrimitiveReceiverKind::Array, method)
    || implements(PrimitiveReceiverKind::String, method)
    || implements(PrimitiveReceiverKind::Bytes, method)
}
