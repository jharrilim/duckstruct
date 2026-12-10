//! The built-in methods (`PRIMITIVE_METHODS` in the standard library describes what each
//! is) as JavaScript: each method's code, and the runtime file it needs, if any.

use tycheck::primitive_methods::PrimitiveReceiverKind;

/// `Duckstruct.Lib.Primitive.List`: array methods whose meaning differs from JavaScript's.
pub const LIST_RUNTIME_ID: &str = "primitive_list";

/// `recv.method(args)` for the built-in `method` of a `receiver`, written in JavaScript
/// (`recv` and `args` already are): the code, and the id of the runtime file it calls into.
/// `None` if there's no such built-in.
pub fn call(
  receiver: PrimitiveReceiverKind,
  method: &str,
  recv: &str,
  args: &[String],
) -> Option<(String, Option<&'static str>)> {
  use PrimitiveReceiverKind::*;
  Some(match (receiver, method) {
    (Array, "length") => (format!("{}.length", recv), None),
    // Duckstruct's `push` returns a new array, unlike JavaScript's.
    (Array, "push") => (
      format!(
        "Duckstruct.Lib.Primitive.List.push({}, {})",
        recv,
        args.join(", ")
      ),
      Some(LIST_RUNTIME_ID),
    ),
    _ => return None,
  })
}

/// Whether the JavaScript backend implements built-in `method` of `receiver`.
pub fn implements(receiver: PrimitiveReceiverKind, method: &str) -> bool {
  call(receiver, method, "recv", &[]).is_some()
}
