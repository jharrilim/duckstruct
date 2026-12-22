//! Built-in methods on primitive types: what each one is (its signature, and its result at
//! compile time when the values are known). Add a method by writing a `signature` (and
//! optionally an `evaluate`) and an entry in `PRIMITIVE_METHODS`, then implementing it in
//! both backends (`tests/builtins.rs` checks they do).

mod array;
pub mod bytes;
mod channel;
mod map;
mod string;

use tycheck::primitive_methods::{PrimitiveMethodDescriptor, PrimitiveReceiverKind};

const fn method(
  receiver: PrimitiveReceiverKind,
  name: &'static str,
  arity: usize,
  signature: fn(&tycheck::typed_hir::Ty) -> Option<tycheck::typed_hir::Ty>,
  evaluate: tycheck::primitive_methods::EvaluateFn,
) -> PrimitiveMethodDescriptor {
  PrimitiveMethodDescriptor {
    receiver,
    name,
    arity,
    signature,
    evaluate: Some(evaluate),
  }
}

use PrimitiveReceiverKind::{Array, Bytes, Channel, Map, String as Str};

/// Table passed to `TyCheck::infer_with_modules(..., Some(PRIMITIVE_METHODS))`. `arity` is
/// how many arguments are required; a signature's parameters after those are optional.
pub static PRIMITIVE_METHODS: &[PrimitiveMethodDescriptor] = &[
  method(
    Array,
    "length",
    0,
    array::array_length_signature,
    array::array_length_evaluate,
  ),
  method(
    Array,
    "push",
    1,
    array::array_push_signature,
    array::array_push_evaluate,
  ),
  method(
    Array,
    "join",
    1,
    array::array_join_signature,
    array::array_join_evaluate,
  ),
  method(
    Array,
    "__order",
    1,
    array::array_order_signature,
    array::array_order_evaluate,
  ),
  method(
    Array,
    "__sorted",
    1,
    array::array_sorted_signature,
    array::array_sorted_evaluate,
  ),
  method(
    Str,
    "__is_decimal",
    0,
    string::is_decimal_signature,
    string::is_decimal_evaluate,
  ),
  method(
    Str,
    "__to_number",
    0,
    string::to_number_signature,
    string::to_number_evaluate,
  ),
  method(
    Str,
    "length",
    0,
    string::length_signature,
    string::length_evaluate,
  ),
  method(
    Str,
    "slice",
    1,
    string::slice_signature,
    string::slice_evaluate,
  ),
  method(
    Str,
    "index_of",
    1,
    string::index_of_signature,
    string::index_of_evaluate,
  ),
  method(
    Str,
    "contains",
    1,
    string::test_signature,
    string::contains_evaluate,
  ),
  method(
    Str,
    "starts_with",
    1,
    string::test_signature,
    string::starts_with_evaluate,
  ),
  method(
    Str,
    "ends_with",
    1,
    string::test_signature,
    string::ends_with_evaluate,
  ),
  method(
    Str,
    "split",
    1,
    string::split_signature,
    string::split_evaluate,
  ),
  method(
    Str,
    "chars",
    0,
    string::chars_signature,
    string::chars_evaluate,
  ),
  method(
    Str,
    "trim",
    0,
    string::trim_signature,
    string::trim_evaluate,
  ),
  method(
    Str,
    "trim_start",
    0,
    string::trim_signature,
    string::trim_start_evaluate,
  ),
  method(
    Str,
    "trim_end",
    0,
    string::trim_signature,
    string::trim_end_evaluate,
  ),
  method(
    Str,
    "to_uppercase",
    0,
    string::to_uppercase_signature,
    string::to_uppercase_evaluate,
  ),
  method(
    Str,
    "to_lowercase",
    0,
    string::to_lowercase_signature,
    string::to_lowercase_evaluate,
  ),
  method(
    Str,
    "repeat",
    1,
    string::repeat_signature,
    string::repeat_evaluate,
  ),
  method(
    Bytes,
    "length",
    0,
    bytes::length_signature,
    bytes::length_evaluate,
  ),
  method(
    Bytes,
    "slice",
    1,
    bytes::slice_signature,
    bytes::slice_evaluate,
  ),
  method(
    Bytes,
    "index_of",
    1,
    bytes::index_of_signature,
    bytes::index_of_evaluate,
  ),
  method(
    Bytes,
    "contains",
    1,
    bytes::test_signature,
    bytes::contains_evaluate,
  ),
  method(
    Bytes,
    "starts_with",
    1,
    bytes::test_signature,
    bytes::starts_with_evaluate,
  ),
  method(
    Bytes,
    "ends_with",
    1,
    bytes::test_signature,
    bytes::ends_with_evaluate,
  ),
  method(
    Bytes,
    "split",
    1,
    bytes::split_signature,
    bytes::split_evaluate,
  ),
  method(
    Bytes,
    "to_text_lossy",
    0,
    bytes::to_text_lossy_signature,
    bytes::to_text_lossy_evaluate,
  ),
  method(
    Bytes,
    "__text_error_at",
    0,
    bytes::text_error_at_signature,
    bytes::text_error_at_evaluate,
  ),
  method(
    Bytes,
    "to_array",
    0,
    bytes::to_array_signature,
    bytes::to_array_evaluate,
  ),
  method(
    Bytes,
    "to_hex",
    0,
    bytes::to_hex_signature,
    bytes::to_hex_evaluate,
  ),
  method(
    Str,
    "to_bytes",
    0,
    bytes::string_to_bytes_signature,
    bytes::string_to_bytes_evaluate,
  ),
  method(
    Array,
    "to_bytes",
    0,
    bytes::array_to_bytes_signature,
    bytes::array_to_bytes_evaluate,
  ),
  method(Map, "length", 0, map::length_signature, map::unknown),
  method(Map, "has", 1, map::has_signature, map::has_evaluate),
  method(
    Map,
    "get_or",
    2,
    map::get_or_signature,
    map::get_or_evaluate,
  ),
  method(Map, "set", 2, map::set_signature, map::set_evaluate),
  method(Map, "remove", 1, map::remove_signature, map::unknown),
  method(Map, "keys", 0, map::keys_signature, map::unknown),
  method(Map, "values", 0, map::values_signature, map::unknown),
  method(Map, "entries", 0, map::entries_signature, map::unknown),
  method(Map, "__emptied", 1, map::emptied_signature, map::unknown),
  method(
    Channel,
    "length",
    0,
    channel::length_signature,
    channel::unknown,
  ),
  method(
    Channel,
    "__send",
    1,
    channel::send_signature,
    channel::unknown,
  ),
  method(
    Channel,
    "__take",
    0,
    channel::take_signature,
    channel::unknown,
  ),
  method(
    Channel,
    "__claim",
    0,
    channel::claim_signature,
    channel::unknown,
  ),
  method(
    Channel,
    "__closed",
    0,
    channel::closed_signature,
    channel::unknown,
  ),
  method(
    Channel,
    "__close",
    0,
    channel::close_signature,
    channel::unknown,
  ),
  method(
    Channel,
    "__wait",
    0,
    channel::wait_signature,
    channel::unknown,
  ),
];
