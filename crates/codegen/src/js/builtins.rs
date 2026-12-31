//! The built-in methods (`PRIMITIVE_METHODS` in the standard library describes what each
//! is) as JavaScript: each method's code, and the runtime file it needs, if any.

use tycheck::primitive_methods::PrimitiveReceiverKind;

/// `Duckstruct.Lib.Primitive.List`: array methods whose meaning differs from JavaScript's.
pub const LIST_RUNTIME_ID: &str = "primitive_list";
/// `Duckstruct.Lib.Primitive.Str`: string methods counting characters.
pub const STRING_RUNTIME_ID: &str = "primitive_string";
/// `Duckstruct.Lib.Primitive.Bytes`: bytes methods, and making bytes.
pub const BYTES_RUNTIME_ID: &str = "primitive_bytes";

/// `Duckstruct.Lib.Primitive.Map`: maps and their methods.
pub const MAP_RUNTIME_ID: &str = "primitive_map";

/// `Duckstruct.Lib.Primitive.Channel`: channels and their methods.
pub const CHANNEL_RUNTIME_ID: &str = "primitive_channel";

/// `Duckstruct.Lib.Primitive.Bytes.<name>(recv, args...)`.
fn bytes_call(name: &str, recv: &str, args: &[String]) -> (String, Option<&'static str>) {
  (
    format!(
      "Duckstruct.Lib.Primitive.Bytes.{}({})",
      name,
      std::iter::once(recv.to_string())
        .chain(args.iter().cloned())
        .collect::<Vec<_>>()
        .join(", ")
    ),
    Some(BYTES_RUNTIME_ID),
  )
}

/// `recv.join(sep)` of an array of bytes, as [`call`] gives it.
pub fn join_bytes(recv: &str, args: &[String]) -> (String, Option<&'static str>) {
  bytes_call("join", recv, args)
}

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
    // An array of strings: the same as JavaScript's.
    (Array, "join") => (format!("{}.join({})", recv, args.join(", ")), None),
    (Array, "__sorted") => (
      format!(
        "Duckstruct.Lib.Values.sorted({}, {})",
        recv,
        args.join(", ")
      ),
      Some(super::VALUES_RUNTIME_ID),
    ),
    (Array, "__order") => (
      format!("Duckstruct.Lib.Values.order({}, {})", recv, args.join(", ")),
      Some(super::VALUES_RUNTIME_ID),
    ),
    // (In the file with what `xs[i]` checks.)
    (Array, "set") => (
      format!("Duckstruct.Lib.Values.set({}, {})", recv, args.join(", ")),
      Some(super::VALUES_RUNTIME_ID),
    ),
    // (With the type its elements are, which each step is rounded to.)
    (Array, "dot") => (
      format!("Duckstruct.Lib.Values.dot({}, {})", recv, args.join(", ")),
      Some(super::VALUES_RUNTIME_ID),
    ),
    (Array, "__dot_at") => (
      format!("Duckstruct.Lib.Values.dotAt({}, {})", recv, args.join(", ")),
      Some(super::VALUES_RUNTIME_ID),
    ),
    (Array, "__matmul") => (
      format!(
        "Duckstruct.Lib.Values.matmul({}, {})",
        recv,
        args.join(", ")
      ),
      Some(super::VALUES_RUNTIME_ID),
    ),
    (Array, "__laid") => (
      format!("Duckstruct.Lib.Values.laid({}, {})", recv, args.join(", ")),
      Some(super::VALUES_RUNTIME_ID),
    ),
    // (JavaScript has no way to ask for memory.)
    (Array, "__fetch") => ("true".to_string(), None),
    (Array, "__emptied") => (format!("({}, {})", args.join(", "), recv), None),
    // Duckstruct's `push` returns a new array, unlike JavaScript's.
    (Array, "push") => (
      format!(
        "Duckstruct.Lib.Primitive.List.push({}, {})",
        recv,
        args.join(", ")
      ),
      Some(LIST_RUNTIME_ID),
    ),
    // The same as JavaScript's: no positions involved.
    (String, "contains") => (format!("{}.includes({})", recv, args.join(", ")), None),
    (String, "starts_with") => (format!("{}.startsWith({})", recv, args.join(", ")), None),
    (String, "ends_with") => (format!("{}.endsWith({})", recv, args.join(", ")), None),
    // Counting characters, or rules of their own.
    (
      String,
      m @ ("length" | "slice" | "index_of" | "split" | "chars" | "trim" | "trim_start" | "trim_end"
      | "repeat" | "to_uppercase" | "to_lowercase" | "__is_decimal" | "__to_number"),
    ) => (
      format!(
        "Duckstruct.Lib.Primitive.Str.{}({})",
        m,
        std::iter::once(recv.to_string())
          .chain(args.iter().cloned())
          .collect::<Vec<_>>()
          .join(", ")
      ),
      Some(STRING_RUNTIME_ID),
    ),
    (String, "to_bytes") => bytes_call("from_string", recv, args),
    (Array, "to_bytes") => bytes_call("from_array", recv, args),
    // (With the type its elements are. Where that isn't known, they're `f64`s: a function has a
    // version for each other type it's given.)
    (Array, m @ ("to_le_bytes" | "to_be_bytes")) => (
      format!(
        "Duckstruct.Lib.Values.toNumberBytes({}, {}, {})",
        recv,
        args.first().map_or("\"f64\"", |t| t.as_str()),
        m == "to_be_bytes"
      ),
      Some(super::VALUES_RUNTIME_ID),
    ),
    (Bytes, m) if tycheck::primitive_methods::numbers_read_by(m).is_some() => {
      let (ty, big) = tycheck::primitive_methods::numbers_read_by(m)?;
      (
        format!(
          "Duckstruct.Lib.Values.ofNumberBytes({}, {}, \"{}\", {})",
          recv,
          args.join(", "),
          ty,
          big
        ),
        Some(super::VALUES_RUNTIME_ID),
      )
    }
    (Bytes, m) if tycheck::primitive_methods::number_read_by(m).is_some() => {
      bytes_call(m, recv, args)
    }
    (Bytes, "length") => (format!("{}.length", recv), None),
    (
      Bytes,
      m @ ("slice" | "index_of" | "contains" | "starts_with" | "ends_with" | "split"
      | "to_text_lossy" | "__text_error_at" | "to_array" | "to_hex" | "__from_hex"),
    ) => bytes_call(m, recv, args),
    (
      Map,
      m @ ("length" | "has" | "get_or" | "set" | "remove" | "keys" | "values" | "entries"
      | "__emptied"),
    ) => (
      format!(
        "Duckstruct.Lib.Primitive.Map.{}({})",
        m,
        std::iter::once(recv.to_string())
          .chain(args.iter().cloned())
          .collect::<Vec<_>>()
          .join(", ")
      ),
      Some(MAP_RUNTIME_ID),
    ),
    (
      Channel,
      m @ ("length" | "__send" | "__claim" | "__take" | "__closed" | "__close" | "__wait"
      | "__read" | "__done_reading" | "__change" | "__done_changing" | "__peek"),
    ) => (
      format!(
        "Duckstruct.Lib.Primitive.Channel.{}({})",
        m,
        std::iter::once(recv.to_string())
          .chain(args.iter().cloned())
          .collect::<Vec<_>>()
          .join(", ")
      ),
      Some(CHANNEL_RUNTIME_ID),
    ),
    _ => return None,
  })
}

/// Whether the JavaScript backend implements built-in `method` of `receiver`.
pub fn implements(receiver: PrimitiveReceiverKind, method: &str) -> bool {
  call(receiver, method, "recv", &[]).is_some()
}
