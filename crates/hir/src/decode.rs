//! Decoding JSON into a program's own types: `Shape::decode(text)` and
//! `Shape::from_json(value)`. Each is a function written in Duckstruct from the type's
//! declaration, linked into the program as if the `json` module had it (see
//! docs/design/json-decoding.md). Its types are written as placeholders (`__ds_jt0`) that
//! linking renames to the types they stand for, wherever those are defined.
//!
//! - `number`, `string`, `boolean`: that kind of JSON value.
//! - `Json`: any value, as it is.
//! - `Option<T>`: `null` (or a missing field) is `Option::None`.
//! - `[T]`: an array, each element a `T`.
//! - A struct, or `{ x: T }`: an object with those fields; others are ignored.
//! - An enum: an object whose `"type"` is the variant's name, with its fields; a variant
//!   without fields may also be just its name, as a string.
//! - `A | B`: the first that the value is.

use std::collections::{HashMap, HashSet};

use crate::link::own_name;
use crate::ty::{StructField, TypeExpr};

/// A struct (or an enum's variant, `Shape::Circle`) by its name in the linked program:
/// its type parameters and fields.
pub(crate) type StructInfo = (String, Vec<String>, Vec<StructField>);

/// The methods a type is decoded with.
pub(crate) const METHODS: [&str; 2] = ["decode", "from_json"];

/// The decoders asked for, written out.
pub(crate) struct Decoders {
  /// Their source, using the `json` module's names, and the placeholders in `types`.
  pub source: String,
  /// Each placeholder's type, by its name in the linked program.
  pub types: HashMap<String, String>,
  /// The function each `(type, method)` asked for is, by its name in `source`.
  pub entries: HashMap<(String, String), String>,
}

/// A struct's fields, or an enum's variants and theirs.
enum Def<'a> {
  Struct(&'a [StructField]),
  Enum(Vec<(String, &'a [StructField])>),
}

struct Gen<'a> {
  db: &'a [StructInfo],
  /// Each type's number, given as it's first written.
  ids: HashMap<String, usize>,
  /// The types numbered but not yet written.
  pending: Vec<String>,
  /// Each array helper's number, by its element type as written.
  arrays: HashMap<String, usize>,
  /// Each object-shape helper's number, by its type as written.
  shapes: HashMap<String, usize>,
  out: String,
  fresh: usize,
}

/// Decoders for `requests`, `(type, method)` with `type` named as in the linked program,
/// and for each type that can't be decoded, why.
pub(crate) fn generate(
  db: &[StructInfo],
  requests: &[(String, String)],
) -> (Decoders, Vec<(String, String)>) {
  let mut problems = Vec::new();
  let mut ok = Vec::new();
  for (ty, method) in requests {
    match check_root(db, ty) {
      Ok(()) => ok.push((ty.clone(), method.clone())),
      Err(reason) => {
        if !problems.iter().any(|(t, _)| t == ty) {
          problems.push((ty.clone(), reason));
        }
      }
    }
  }
  let mut gen = Gen {
    db,
    ids: HashMap::new(),
    pending: Vec::new(),
    arrays: HashMap::new(),
    shapes: HashMap::new(),
    out: String::from(HELPERS),
    fresh: 0,
  };
  let mut entries = HashMap::new();
  for (ty, method) in &ok {
    let k = gen.id(ty);
    let name = match method.as_str() {
      "decode" => format!("__ds_json_decode{}", k),
      _ => format!("__ds_json_of{}", k),
    };
    if entries
      .insert((ty.clone(), method.clone()), name.clone())
      .is_some()
    {
      continue;
    }
    gen.out += &match method.as_str() {
      "decode" => format!(
        "pub f {}(text: string): Result<__ds_jt{}, JsonError> = __ds_json_from{}(parse(text)?, \"\")?\n",
        name, k, k
      ),
      _ => format!(
        "pub f {}(value: Json): Result<__ds_jt{}, JsonError> = __ds_json_from{}(value, \"\")\n",
        name, k, k
      ),
    };
  }
  while let Some(ty) = gen.pending.pop() {
    gen.write_type(&ty);
  }
  let types = gen
    .ids
    .iter()
    .map(|(ty, k)| (format!("__ds_jt{}", k), ty.clone()))
    .collect();
  (
    Decoders {
      source: gen.out,
      types,
      entries,
    },
    problems,
  )
}

/// What every decoder uses: a field by its key (the last, if repeated), where a field is,
/// and an error there.
const HELPERS: &str = r#"
pub f __ds_json_field(fields: [Field], key: string): Option<Json> =
  for field in fields |Option::None| |acc, i| if field.key == key { Option::Some { value: field.value } } else { acc }
pub f __ds_json_key(at: string, key: string): string = if at == "" { key } else { at + "." + key }
pub f __ds_json_fail(reason: string, at: string) = Result::Err { error: JsonError { reason: reason, at: -1, path: at } }
"#;

/// A struct or enum named `name`, if the program has one: its fields, or its variants.
fn def<'a>(db: &'a [StructInfo], name: &str) -> Option<Result<Def<'a>, String>> {
  let generic = |params: &[String]| {
    (!params.is_empty()).then(|| format!("`{}` has type parameters", own_name(name)))
  };
  let mut variants = Vec::new();
  for (n, type_params, fields) in db {
    if n == name {
      return Some(match generic(type_params) {
        Some(reason) => Err(reason),
        None => Ok(Def::Struct(fields)),
      });
    }
    if let Some(variant) = n.strip_prefix(name).and_then(|v| v.strip_prefix("::")) {
      if let Some(reason) = generic(type_params) {
        return Some(Err(reason));
      }
      variants.push((variant.to_string(), fields.as_slice()));
    }
  }
  (!variants.is_empty()).then_some(Ok(Def::Enum(variants)))
}

/// Whether a value of the type named `root` can be read from JSON, and if not, why.
fn check_root(db: &[StructInfo], root: &str) -> Result<(), String> {
  let mut seen = HashSet::new();
  match def(db, root) {
    Some(Ok(_)) => check_named(db, root, &mut seen),
    Some(Err(reason)) => Err(reason),
    None => Err(format!("`{}` isn't a struct or an enum", own_name(root))),
  }
}

fn check_named(db: &[StructInfo], name: &str, seen: &mut HashSet<String>) -> Result<(), String> {
  if !seen.insert(name.to_string()) {
    return Ok(());
  }
  let fields: Vec<&StructField> = match def(db, name) {
    Some(Ok(Def::Struct(fields))) => fields.iter().collect(),
    Some(Ok(Def::Enum(variants))) => variants.iter().flat_map(|(_, f)| f.iter()).collect(),
    Some(Err(reason)) => return Err(reason),
    None => return Err(format!("`{}` can't be read from JSON", own_name(name))),
  };
  for field in fields {
    check(db, &field.ty, seen).map_err(|what| match what {
      Problem::Leaf(what) => format!("field `{}` of `{}` is {}", field.name, own_name(name), what),
      Problem::Inner(reason) => reason,
    })?;
  }
  Ok(())
}

enum Problem {
  /// What the type is, which JSON can't give (`a function`).
  Leaf(String),
  /// A problem further in, already described.
  Inner(String),
}

fn check(db: &[StructInfo], ty: &TypeExpr, seen: &mut HashSet<String>) -> Result<(), Problem> {
  match ty {
    TypeExpr::Named { path, args, .. } => match (path.as_slice(), args.as_slice()) {
      ([p], []) if matches!(p.as_str(), "number" | "string" | "boolean" | "json/Json") => Ok(()),
      ([p], [inner]) if p == "Option" => check(db, inner, seen),
      ([p], []) if def(db, p).is_some() => check_named(db, p, seen).map_err(Problem::Inner),
      _ => Err(Problem::Leaf(format!(
        "`{}`, which JSON can't give",
        path.last().map(|p| own_name(p)).unwrap_or("?")
      ))),
    },
    TypeExpr::Array(t) => check(db, t, seen),
    TypeExpr::Shape(fields) => fields.iter().try_for_each(|(_, t)| check(db, t, seen)),
    TypeExpr::Union(members) => members.iter().try_for_each(|t| check(db, t, seen)),
    TypeExpr::Function { .. } => Err(Problem::Leaf("a function".to_string())),
    TypeExpr::Missing => Err(Problem::Leaf("a type that couldn't be read".to_string())),
  }
}

impl Gen<'_> {
  /// The number of the type named `name`, given (and its decoder to write) if it has none.
  fn id(&mut self, name: &str) -> usize {
    if let Some(k) = self.ids.get(name) {
      return *k;
    }
    let k = self.ids.len();
    self.ids.insert(name.to_string(), k);
    self.pending.push(name.to_string());
    k
  }

  fn fresh(&mut self) -> usize {
    self.fresh += 1;
    self.fresh
  }

  /// `ty` as written in the source, with placeholders for the program's types.
  fn written(&mut self, ty: &TypeExpr) -> String {
    match ty {
      TypeExpr::Named { path, args, .. } => match (path.as_slice(), args.as_slice()) {
        ([p], []) if p == "json/Json" => "Json".to_string(),
        ([p], []) if matches!(p.as_str(), "number" | "string" | "boolean") => p.clone(),
        ([p], [inner]) if p == "Option" => format!("Option<{}>", self.written(inner)),
        ([p], _) => format!("__ds_jt{}", self.id(p)),
        _ => "Json".to_string(),
      },
      TypeExpr::Array(t) => format!("[{}]", self.written(t)),
      TypeExpr::Shape(fields) => {
        let fields: Vec<String> = fields
          .iter()
          .map(|(name, t)| format!("{}: {}", name, self.written(t)))
          .collect();
        format!("{{ {} }}", fields.join(", "))
      }
      TypeExpr::Union(members) => {
        let members: Vec<String> = members.iter().map(|t| self.written(t)).collect();
        members.join(" | ")
      }
      TypeExpr::Function { .. } | TypeExpr::Missing => "Json".to_string(),
    }
  }

  /// An expression giving `Result<ty, JsonError>`: the `Json` in the variable `v` read as
  /// a `ty`, with `at` (an expression) saying where it is.
  fn dec(&mut self, ty: &TypeExpr, v: &str, at: &str) -> String {
    let kind = |k: usize, variant: &str, what: &str| {
      format!(
        "match {v} {{ Json::{variant} {{ value: __ds_n{k} }} => Result::Ok {{ value: __ds_n{k} }}, _ => __ds_json_fail(\"expected {what}\", {at}) }}"
      )
    };
    match ty {
      TypeExpr::Named { path, args, .. } => match (path.as_slice(), args.as_slice()) {
        ([p], []) if p == "number" => kind(self.fresh(), "Number", "a number"),
        ([p], []) if p == "string" => kind(self.fresh(), "String", "a string"),
        ([p], []) if p == "boolean" => kind(self.fresh(), "Bool", "true or false"),
        ([p], []) if p == "json/Json" => format!("Result::Ok {{ value: {} }}", v),
        ([p], [inner]) if p == "Option" => {
          let k = self.fresh();
          let inner = self.dec(inner, v, at);
          format!(
            "match {v} {{ Json::Null => Result::Ok {{ value: Option::None }}, _ => match {inner} {{ Result::Ok {{ value: __ds_o{k} }} => Result::Ok {{ value: Option::Some {{ value: __ds_o{k} }} }}, Result::Err {{ error: __ds_e{k} }} => Result::Err {{ error: __ds_e{k} }} }} }}"
          )
        }
        ([p], _) => format!("__ds_json_from{}({}, {})", self.id(p), v, at),
        _ => format!("Result::Ok {{ value: {} }}", v),
      },
      TypeExpr::Array(elem) => {
        let k = self.array(elem);
        let f = self.fresh();
        format!(
          "match {v} {{ Json::Array {{ items: __ds_xs{f} }} => __ds_json_arr{k}(__ds_xs{f}, {at}), _ => __ds_json_fail(\"expected an array\", {at}) }}"
        )
      }
      TypeExpr::Shape(fields) => {
        let k = self.shape(ty, fields);
        format!("__ds_json_shape{}({}, {})", k, v, at)
      }
      TypeExpr::Union(members) => {
        let written = self.written(ty);
        let mut out = format!("__ds_json_fail(\"expected `{}`\", {})", written, at);
        for m in members.iter().rev() {
          let k = self.fresh();
          let first = self.dec(m, v, at);
          out = format!(
            "match {first} {{ Result::Ok {{ value: __ds_u{k} }} => Result::Ok {{ value: __ds_u{k} }}, _ => {out} }}"
          );
        }
        out
      }
      TypeExpr::Function { .. } | TypeExpr::Missing => format!("Result::Ok {{ value: {} }}", v),
    }
  }

  /// The number of the helper reading an array of `elem`s, written if it's new.
  fn array(&mut self, elem: &TypeExpr) -> usize {
    let written = self.written(elem);
    if let Some(k) = self.arrays.get(&written) {
      return *k;
    }
    let k = self.arrays.len();
    self.arrays.insert(written.clone(), k);
    let read = self.dec(elem, "x", "at + \"[\" + i + \"]\"");
    // An element that doesn't fit leaves the function with its error, through `?`.
    self.out += &format!(
      "\npub f __ds_json_arr{k}(xs: [Json], at: string): Result<[{written}], JsonError> =\n  for x in xs |[]| |acc, i| acc.push(({read})?)\n"
    );
    k
  }

  /// The number of the helper reading an object of the shape `ty`, written if it's new.
  fn shape(&mut self, ty: &TypeExpr, fields: &[(String, TypeExpr)]) -> usize {
    let written = self.written(ty);
    if let Some(k) = self.shapes.get(&written) {
      return *k;
    }
    let k = self.shapes.len();
    self.shapes.insert(written.clone(), k);
    let fields: Vec<StructField> = fields
      .iter()
      .map(|(name, ty)| StructField {
        name: name.clone(),
        ty: ty.clone(),
      })
      .collect();
    let (reads, made) = self.fields(&fields);
    self.out += &format!(
      "\npub f __ds_json_shape{k}(j: Json, at: string): Result<{written}, JsonError> = match j {{\n  Json::Object {{ fields }} => {{\n{reads}    {{ {made} }}\n  }},\n  _ => __ds_json_fail(\"expected an object\", at)?,\n}}\n"
    );
    k
  }

  /// A `let` reading each of `fields` from the object's `fields` (leaving its function on
  /// an error), and the fields made from them (`x: __ds_f_x, ...`).
  fn fields(&mut self, fields: &[StructField]) -> (String, String) {
    let mut reads = String::new();
    let mut made = Vec::new();
    for field in fields {
      let name = &field.name;
      let at = format!("__ds_json_key(at, \"{}\")", name);
      let read = self.dec(&field.ty, "__ds_v", &at);
      let missing = match &field.ty {
        TypeExpr::Named { path, args, .. } if path == &["Option"] && args.len() == 1 => {
          "Result::Ok { value: Option::None }".to_string()
        }
        _ => format!("__ds_json_fail(\"missing field `{}`\", at)", name),
      };
      reads += &format!(
        "    let __ds_f_{name} = (match __ds_json_field(fields, \"{name}\") {{ Option::Some {{ value: __ds_v }} => {read}, Option::None => {missing} }})?\n"
      );
      made.push(format!("{}: __ds_f_{}", name, name));
    }
    (reads, made.join(", "))
  }

  /// The decoder of the type named `name`, `__ds_json_from{k}(j, at)`.
  fn write_type(&mut self, name: &str) {
    let k = self.id(name);
    let def = match def(self.db, name) {
      Some(Ok(def)) => def,
      _ => return,
    };
    match def {
      Def::Struct(fields) => {
        let fields = fields.to_vec();
        let (reads, made) = self.fields(&fields);
        let pattern = if fields.is_empty() { "_" } else { "fields" };
        self.out += &format!(
          "\npub f __ds_json_from{k}(j: Json, at: string): Result<__ds_jt{k}, JsonError> = match j {{\n  Json::Object {{ fields: {pattern} }} => {{\n{reads}    __ds_jt{k} {{ {made} }}\n  }},\n  _ => __ds_json_fail(\"expected an object\", at)?,\n}}\n"
        );
      }
      Def::Enum(variants) => {
        let variants: Vec<(String, Vec<StructField>)> =
          variants.into_iter().map(|(v, f)| (v, f.to_vec())).collect();
        let unknown =
          "__ds_json_fail(\"unknown variant `\" + tag + \"`\", __ds_json_key(at, \"type\"))?";
        let names = "__ds_json_fail(\"unknown variant `\" + tag + \"`\", at)?";
        // A variant by its name alone.
        let mut by_name = names.to_string();
        for (variant, fields) in variants.iter().rev() {
          if fields.is_empty() {
            by_name =
              format!("if tag == \"{variant}\" {{ __ds_jt{k}::{variant} }} else {{ {by_name} }}");
          }
        }
        // A variant as an object, with its fields.
        let mut by_object = unknown.to_string();
        for (variant, fields) in variants.iter().rev() {
          let (reads, made) = self.fields(fields);
          let value = if fields.is_empty() {
            format!("__ds_jt{k}::{variant}")
          } else {
            format!("__ds_jt{k}::{variant} {{ {made} }}")
          };
          by_object =
            format!("if tag == \"{variant}\" {{\n{reads}    {value}\n  }} else {{ {by_object} }}");
        }
        self.out += &format!(
          r#"
pub f __ds_json_from{k}(j: Json, at: string): Result<__ds_jt{k}, JsonError> = match j {{
  Json::String {{ value: tag }} => {by_name},
  Json::Object {{ fields }} => match __ds_json_field(fields, "type") {{
    Option::Some {{ value: kind }} => match kind {{
      Json::String {{ value: tag }} => {by_object},
      _ => __ds_json_fail("expected a string", __ds_json_key(at, "type"))?,
    }},
    Option::None => __ds_json_fail("missing field `type`", at)?,
  }},
  _ => __ds_json_fail("expected an object or a string", at)?,
}}
"#
        );
      }
    }
  }
}
