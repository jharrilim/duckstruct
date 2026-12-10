//! Which built-in methods (`PRIMITIVE_METHODS` in the standard library) the LLVM backend
//! implements. The implementations are in the MIR lowering (`method_call`).

use tycheck::primitive_methods::PrimitiveReceiverKind;

/// The built-in methods of arrays.
pub(crate) const ARRAY_METHODS: &[&str] = &["length", "push"];

/// Whether the LLVM backend implements built-in `method` of `receiver`.
pub fn implements(receiver: PrimitiveReceiverKind, method: &str) -> bool {
  match receiver {
    PrimitiveReceiverKind::Array => ARRAY_METHODS.contains(&method),
  }
}
