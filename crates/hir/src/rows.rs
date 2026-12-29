//! Reading a `sqlite` row into a struct, `Duck::from_row(row)`: a function written in
//! Duckstruct from the struct's declaration, linked into the program as if the `sqlite`
//! module had it, as `decode` does for JSON (see docs/design/sqlite.md).
//!
//! Each field is read from the column of its name (the first, if several have it). A row
//! is flat, so a field is a `number`, a `string`, a `boolean` (a number, `0` being
//! `false`), `bytes`, or an `Option` of one, where `NULL` and a missing column are
//! `Option::None`. Other columns are ignored.

use data_structures::FxHashMap;

use crate::decode::{Decoders, StructInfo};
use crate::link::own_name;
use crate::ty::{are_positional, StructField, TypeExpr};

/// The method a struct is read from a row with.
pub(crate) const METHOD: &str = "from_row";

/// The types a column is read as: each one's name, what a column must hold for it, and
/// the cases reading it.
const COLUMNS: [(&str, &str, &str); 4] = [
  (
    "number",
    "a number",
    "Value::Number { value } => Result::Ok { value }",
  ),
  (
    "string",
    "text",
    "Value::Text { value } => Result::Ok { value }",
  ),
  (
    "boolean",
    "0 or 1",
    "Value::Number { value } => Result::Ok { value: value != 0 }",
  ),
  (
    "bytes",
    "bytes",
    "Value::Bytes { value } => Result::Ok { value }",
  ),
];

/// What every reader uses: what's found where something else is expected.
const HELPERS: &str = r#"
pub f __ds_row_found(v: Value): string = match v {
  Value::Null => "NULL",
  Value::Number { value } => "a number",
  Value::Text { value } => "text",
  Value::Bytes { value } => "bytes",
}
pub f __ds_row_fail(column: string, expected: string, found: string) =
  Result::Err { error: SqliteError::Mismatch { column, expected, found } }
"#;

/// Readers for `requests`, the structs' names in the linked program, and for each that
/// can't be read from a row, why. `option` is what the prelude's `Option` is called there.
pub(crate) fn generate(
  db: &[StructInfo],
  option: &str,
  requests: &[String],
) -> (Decoders, Vec<(String, String)>) {
  let mut source = String::from(HELPERS);
  for (ty, expected, case) in COLUMNS {
    source += &format!(
      r#"
pub f __ds_row_{ty}(row: Row, column: string): Result<{ty}, SqliteError> = match row.get(column) {{
  Option::Some {{ value: v }} => match v {{
    {case},
    _ => __ds_row_fail(column, "{expected}", __ds_row_found(v)),
  }},
  Option::None => __ds_row_fail(column, "{expected}", "no such column"),
}}
pub f __ds_row_maybe_{ty}(row: Row, column: string): Result<Option<{ty}>, SqliteError> = match row.get(column) {{
  Option::Some {{ value: v }} => match v {{
    Value::Null => Result::Ok {{ value: Option::None }},
    _ => match __ds_row_{ty}(row, column) {{
      Result::Ok {{ value }} => Result::Ok {{ value: Option::Some {{ value }} }},
      Result::Err {{ error }} => Result::Err {{ error }},
    }},
  }},
  Option::None => Result::Ok {{ value: Option::None }},
}}
"#
    );
  }
  let mut types = FxHashMap::default();
  let mut entries = FxHashMap::default();
  let mut problems = Vec::new();
  // Named after the type, so another type read from a row leaves the names as they were.
  let mut ids = crate::stable_ids::StableIds::default();
  for ty in requests {
    let (k, _) = ids.id(ty);
    match reads(db, option, ty) {
      Ok(reads) => {
        let name = format!("__ds_row_of{}", k);
        let lets: String = reads
          .iter()
          .map(|(field, reader)| {
            format!("  let __ds_f_{field} = __ds_row_{reader}(row, \"{field}\")?\n")
          })
          .collect();
        let made: Vec<String> = reads
          .iter()
          .map(|(field, _)| format!("{field}: __ds_f_{field}"))
          .collect();
        source += &format!(
          "\npub f {name}(row: Row): Result<__ds_rt{k}, SqliteError> = {{\n{lets}  __ds_rt{k} {{ {} }}\n}}\n",
          made.join(", ")
        );
        types.insert(format!("__ds_rt{}", k), ty.clone());
        entries.insert((ty.clone(), METHOD.to_string()), name);
      }
      Err(reason) => problems.push((ty.clone(), reason)),
    }
  }
  (
    Decoders {
      source,
      types,
      entries,
    },
    problems,
  )
}

/// Each field of the struct named `name`, and the helper (`__ds_row_...`) reading it; or
/// why a row can't be read into it.
fn reads(db: &[StructInfo], option: &str, name: &str) -> Result<Vec<(String, String)>, String> {
  let own = own_name(name);
  let Some((_, type_params, fields, opaque)) = db.iter().find(|(n, ..)| n == name) else {
    return Err(format!("`{}` isn't a struct", own));
  };
  if *opaque {
    return Err(format!("`{}` is opaque: only its module can make one", own));
  }
  if !type_params.is_empty() {
    return Err(format!("`{}` has type parameters", own));
  }
  if fields.is_empty() {
    return Err(format!("`{}` has no fields to read", own));
  }
  if are_positional(fields) {
    return Err(format!("`{}`'s fields have no names, as columns do", own));
  }
  fields
    .iter()
    .map(
      |StructField {
         name: field, ty, ..
       }| {
        let reader = match ty {
          TypeExpr::Named { path, args, .. } if path == &[option] && args.len() == 1 => {
            column(&args[0]).map(|c| format!("maybe_{}", c))
          }
          ty => column(ty).map(str::to_string),
        };
        reader
          .map(|r| (field.clone(), r))
          .ok_or_else(|| format!("field `{}` of `{}` isn't a type a column holds", field, own))
      },
    )
    .collect()
}

/// The type of [`COLUMNS`] that `ty` is, if it's one.
fn column(ty: &TypeExpr) -> Option<&'static str> {
  match ty {
    TypeExpr::Named { path, args, .. } if args.is_empty() => {
      let [name] = path.as_slice() else {
        return None;
      };
      COLUMNS
        .iter()
        .map(|(column, ..)| *column)
        .find(|column| column == name)
    }
    _ => None,
  }
}
