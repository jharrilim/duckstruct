//! An array of a struct as a table, `Duck::to_table(ducks)`, and back, `Duck::from_table(table)`:
//! functions written in Duckstruct from the struct's declaration, linked into the program as if
//! the `dataframe` module had them, as `from_row` is for `sqlite` (see docs/design/dataframe.md).
//!
//! Each field is the column of its name: a number type goes in the one of `i64` and `f64` that
//! holds all its values, and an `Option` is a column with some missing. Other columns are
//! ignored, and a missing one is `Option::None`.

use data_structures::FxHashMap;

use crate::decode::{Decoders, StructInfo};
use crate::link::own_name;
use crate::ty::{are_positional, StructField, TypeExpr};

/// The method an array of structs is made a table with, and the one that reads a table.
pub(crate) const TO: &str = "to_table";
pub(crate) const METHODS: [&str; 2] = [TO, "from_table"];

/// How a field is kept in a column.
struct Kept {
  field: String,
  /// The field's type, or what its `Option` is of.
  ty: String,
  /// What the column's called in the module's functions: `f64s`, `Column::f64s`.
  column: &'static str,
  /// The number type that the column holds, if that isn't the field's.
  held: Option<&'static str>,
  /// The least and greatest value of a type of whole number that holds fewer than the column.
  range: Option<(i64, i64)>,
  optional: bool,
}

/// The functions for `requests`, each a struct's name in the linked program with the method, and
/// for each struct that can't be kept in a table, why. `option` is what the prelude's `Option` is
/// called there.
pub(crate) fn generate(
  db: &[StructInfo],
  option: &str,
  requests: &[(String, String)],
) -> (Decoders, Vec<(String, String)>) {
  let mut source = String::new();
  let mut types = FxHashMap::default();
  let mut entries = FxHashMap::default();
  let mut problems: Vec<(String, String)> = Vec::new();
  // Named after the type, so another type kept in a table leaves the names as they were.
  let mut ids = crate::stable_ids::StableIds::default();
  for (ty, method) in requests {
    let (k, _) = ids.id(ty);
    let kept = match kept(db, option, ty) {
      Ok(kept) => kept,
      Err(reason) => {
        if problems.iter().all(|(t, _)| t != ty) {
          problems.push((ty.clone(), reason));
        }
        continue;
      }
    };
    let name = format!("__ds_{method}{k}");
    source += &match method == TO {
      true => to_table(&name, &format!("__ds_tt{k}"), &kept),
      false => from_table(&name, &format!("__ds_tt{k}"), &kept),
    };
    types.insert(format!("__ds_tt{k}"), ty.clone());
    entries.insert((ty.clone(), method.clone()), name);
  }
  let made = Decoders {
    source,
    types,
    entries,
  };
  (made, problems)
}

/// `name`, which makes a table of an array of `ty`s.
fn to_table(name: &str, ty: &str, kept: &[Kept]) -> String {
  let names: Vec<String> = kept.iter().map(|k| format!("\"{}\"", k.field)).collect();
  let columns: String = kept
    .iter()
    .map(|k| {
      let (field, column) = (&k.field, k.column);
      match (k.optional, k.held) {
        (false, None) => format!("    Column::{column}(for r in rows {{ r.{field} }}),\n"),
        (false, Some(held)) => {
          format!("    Column::{column}(for r in rows {{ r.{field} as {held} }}),\n")
        }
        (true, None) => format!("    Column::optional_{column}(for r in rows {{ r.{field} }}),\n"),
        (true, Some(held)) => format!(
          "    Column::optional_{column}(for r in rows {{ match r.{field} {{ Option::Some {{ value }} => Option::Some {{ value: value as {held} }}, Option::None => Option::None }} }}),\n"
        ),
      }
    })
    .collect();
  format!(
    "\npub f {name}(rows: [{ty}]): DataFrame = __table(rows.length(), [{}], [\n{columns}  ])\n",
    names.join(", ")
  )
}

/// `name`, which makes an array of `ty`s of a table.
fn from_table(name: &str, ty: &str, kept: &[Kept]) -> String {
  let lets: String = kept
    .iter()
    .map(|k| {
      let (field, column) = (&k.field, k.column);
      let read = match k.optional {
        true => format!("__maybe_{column}(table, \"{field}\")?"),
        false => format!("table.{column}(\"{field}\")?"),
      };
      let checked = match k.range {
        Some((least, most)) => format!(
          "__{}(\"{field}\", {read}, {}, {most}i64, \"{}\")?",
          if k.optional { "optional_fits" } else { "fits" },
          // The least number is written as what's below 0.
          if least < 0 {
            format!("0i64 - {}i64", -least)
          } else {
            format!("{least}i64")
          },
          k.ty,
        ),
        None => read,
      };
      format!("  let __ds_f_{field} = {checked}\n")
    })
    .collect();
  let made: Vec<String> = kept
    .iter()
    .map(|k| {
      let (field, ty) = (&k.field, &k.ty);
      match (k.optional, k.held) {
        (_, None) => format!("{field}: __ds_f_{field}[i]"),
        (false, Some(_)) => format!("{field}: __ds_f_{field}[i] as {ty}"),
        (true, Some(_)) => format!(
          "{field}: match __ds_f_{field}[i] {{ Option::Some {{ value }} => Option::Some {{ value: value as {ty} }}, Option::None => Option::None }}"
        ),
      }
    })
    .collect();
  format!(
    "\npub f {name}(table: DataFrame): Result<[{ty}], DataFrameError> = {{\n{lets}  for i in 0..table.length() {{ {ty} {{ {} }} }}\n}}\n",
    made.join(", ")
  )
}

/// How each field of the struct named `name` is kept; or why it can't be in a table.
fn kept(db: &[StructInfo], option: &str, name: &str) -> Result<Vec<Kept>, String> {
  let own = own_name(name);
  let Some((_, type_params, fields, opaque)) = db.iter().find(|(n, ..)| n == name) else {
    return Err(format!("`{}` isn't a struct", own));
  };
  if *opaque {
    return Err(format!("`{}` is opaque: only its module can read one", own));
  }
  if !type_params.is_empty() {
    return Err(format!("`{}` has type parameters", own));
  }
  if fields.is_empty() {
    return Err(format!("`{}` has no fields to make columns of", own));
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
        let (inner, optional) = match ty {
          TypeExpr::Named { path, args, .. } if path == &[option] && args.len() == 1 => {
            (&args[0], true)
          }
          ty => (ty, false),
        };
        let held = match inner {
          TypeExpr::Named { path, args, .. } if args.is_empty() && path.len() == 1 => {
            column(&path[0])
          }
          _ => None,
        };
        let Some((ty, column, held, range)) = held else {
          return Err(format!("no column holds field `{}` of `{}`", field, own));
        };
        Ok(Kept {
          field: field.clone(),
          ty,
          column,
          held,
          range,
          optional,
        })
      },
    )
    .collect()
}

type Held = (
  String,
  &'static str,
  Option<&'static str>,
  Option<(i64, i64)>,
);

/// The column that values of the type `ty` are kept in: see [`Kept`].
fn column(ty: &str) -> Option<Held> {
  let whole = |least: i64, most: i64| ("i64s", Some("i64"), Some((least, most)));
  let (column, held, range) = match ty {
    "number" | "f64" => ("f64s", None, None),
    "f32" | "f16" | "bf16" => ("f64s", Some("f64"), None),
    "i64" => ("i64s", None, None),
    "i32" => whole(i32::MIN.into(), i32::MAX.into()),
    "i16" => whole(i16::MIN.into(), i16::MAX.into()),
    "i8" => whole(i8::MIN.into(), i8::MAX.into()),
    "u32" => whole(0, u32::MAX.into()),
    "u16" => whole(0, u16::MAX.into()),
    "u8" => whole(0, u8::MAX.into()),
    "string" => ("strings", None, None),
    "boolean" => ("booleans", None, None),
    _ => return None,
  };
  Some((ty.to_string(), column, held, range))
}
