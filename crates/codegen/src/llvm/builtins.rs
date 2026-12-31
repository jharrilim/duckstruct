//! Which built-in methods (`PRIMITIVE_METHODS` in the standard library) the LLVM backend
//! implements. Array methods are lowered in `method_call`; string and bytes methods are
//! generated functions (`string_methods`, `bytes_methods`).

use tycheck::primitive_methods::PrimitiveReceiverKind;

/// The built-in methods of arrays.
pub(crate) const ARRAY_METHODS: &[&str] = &[
  "length",
  "push",
  "set",
  "dot",
  "__dot_at",
  "__fetch",
  "__matmul",
  "__laid",
  "to_bytes",
  "to_le_bytes",
  "to_be_bytes",
  "join",
  "__order",
  "__sorted",
  "__emptied",
];

/// The built-in methods of maps.
pub(crate) const MAP_METHODS: &[&str] = &[
  "length",
  "has",
  "get_or",
  "set",
  "remove",
  "keys",
  "values",
  "entries",
  "__emptied",
];

/// The built-in methods of channels.
pub(crate) const CHANNEL_METHODS: &[&str] = &[
  "length",
  "__send",
  "__claim",
  "__take",
  "__closed",
  "__close",
  "__wait",
  "__read",
  "__done_reading",
  "__change",
  "__done_changing",
  "__peek",
];

/// Whether the LLVM backend implements built-in `method` of `receiver`.
pub fn implements(receiver: PrimitiveReceiverKind, method: &str) -> bool {
  match receiver {
    PrimitiveReceiverKind::Array => ARRAY_METHODS.contains(&method),
    PrimitiveReceiverKind::String => super::string_methods::StrMethod::from_name(method).is_some(),
    PrimitiveReceiverKind::Bytes => {
      super::bytes_methods::BytesMethod::from_name(method).is_some()
        || tycheck::primitive_methods::numbers_read_by(method).is_some()
        || tycheck::primitive_methods::number_read_by(method).is_some()
    }
    PrimitiveReceiverKind::Map => MAP_METHODS.contains(&method),
    PrimitiveReceiverKind::Channel => CHANNEL_METHODS.contains(&method),
  }
}

/// Whether some receiver has a built-in `method` (a call of it is lowered by kind).
pub(crate) fn is_builtin_name(method: &str) -> bool {
  implements(PrimitiveReceiverKind::Array, method)
    || implements(PrimitiveReceiverKind::String, method)
    || implements(PrimitiveReceiverKind::Bytes, method)
    || implements(PrimitiveReceiverKind::Map, method)
}
