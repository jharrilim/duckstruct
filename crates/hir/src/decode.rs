//! Reading JSON into a program's own types, `Shape::decode(text)` and
//! `Shape::from_json(value)`, and writing them as JSON, `Shape::encode(shape)` and
//! `Shape::to_json(shape)`. Each is a function written in Duckstruct from the type's
//! declaration, linked into the program as if the `json` module had it (see
//! docs/design/json.md). Its types are written as placeholders (`__ds_jt0`) that
//! linking renames to the types they stand for, wherever those are defined.
//!
//! Each type is read from, and written as:
//!
//! - `number`, `string`, `boolean`: that kind of JSON value.
//! - `Json`: any value, as it is.
//! - `Option<T>`: `null` (or a missing field) is `Option::None`.
//! - `[T]`: an array, each element a `T`.
//! - A struct, or `{ x: T }`: an object with those fields; others are ignored.
//! - An enum: an object whose `"type"` is the variant's name, with its fields; a variant
//!   without fields may also be just its name, as a string.
//! - `Map<string, T>`: an object with any keys, each with a `T`.
//! - `Set<T>`: an array of `T`s. Read, an element repeated is there once.
//! - `A | B`: the first that the value is. Written, the one it is (so at most one of them
//!   can be an array, and none an object type, which the value can't be told apart by).
//!
//! An enum whose variants all have no fields is written as their names alone.

use data_structures::{FxHashMap, FxHashSet};

use crate::link::{own_name, MAP};
use crate::stable_ids::StableIds;
use crate::ty::{are_positional, StructField, TypeExpr};

/// A struct (or an enum's variant, `Shape::Circle`) by its name in the linked program:
/// its type parameters and fields.
/// A struct's name, type parameters, fields, and whether it's opaque.
pub(crate) type StructInfo = (String, Vec<String>, Vec<StructField>, bool);

/// The methods a type is read from JSON and written as JSON with.
pub(crate) const METHODS: [&str; 4] = ["decode", "from_json", "encode", "to_json"];

/// Whether `method` writes JSON (else it reads it).
pub(crate) fn writes(method: &str) -> bool {
  matches!(method, "encode" | "to_json")
}

/// The decoders and encoders asked for, written out.
pub(crate) struct Decoders {
  /// Their source, using the `json` module's names, and the placeholders in `types`.
  pub source: String,
  /// Each placeholder's type, by its name in the linked program.
  pub types: FxHashMap<String, String>,
  /// The function each `(type, method)` asked for is, by its name in `source`.
  pub entries: FxHashMap<(String, String), String>,
}

/// What two of the prelude's types are called in the linked program, which JSON has
/// forms for: `Option<T>`, as `null` or a `T`, and `Set<T>`, as an array of its elements.
#[derive(Clone, Copy)]
pub(crate) struct Prelude<'a> {
  pub option: &'a str,
  pub set: &'a str,
}

/// A struct's fields, or an enum's variants and theirs.
enum Def<'a> {
  Struct(&'a [StructField]),
  Enum(Vec<(String, &'a [StructField])>),
}

/// What's written for a type.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Makes {
  /// A value of the type, from a `Json`.
  Value,
  /// A `Json`, from a value.
  Json,
  /// JSON text, from a value. Not by way of a `Json`, whose numbers are `f64`s: an `i64` or a
  /// `u64` may have more digits than one holds.
  Text,
}

impl Makes {
  /// What the functions that make it are called: `t` or `w`.
  fn letter(self) -> &'static str {
    match self {
      Makes::Text => "w",
      _ => "t",
    }
  }

  /// The type they give.
  fn ty(self) -> &'static str {
    match self {
      Makes::Text => "string",
      _ => "Json",
    }
  }

  fn null(self) -> String {
    match self {
      Makes::Text => "\"null\"".to_string(),
      _ => "Json::Null".to_string(),
    }
  }

  /// A name, which needs no escapes.
  fn name(self, name: &str) -> String {
    match self {
      Makes::Text => format!("\"\\\"{}\\\"\"", name),
      _ => format!("Json::String {{ value: \"{}\" }}", name),
    }
  }

  /// An array of `items`, each an expression that makes one.
  fn array(self, items: &[String]) -> String {
    match self {
      Makes::Text if items.is_empty() => "\"[]\"".to_string(),
      Makes::Text => format!("\"[\" + {} + \"]\"", items.join(" + \",\" + ")),
      _ => format!("Json::Array {{ items: [{}] }}", items.join(", ")),
    }
  }

  /// An object of `fields`, each a name and an expression that makes its value.
  fn object(self, fields: &[(String, String)]) -> String {
    if self == Makes::Text {
      let fields: Vec<String> = fields
        .iter()
        .enumerate()
        .map(|(i, (name, value))| {
          let before = if i == 0 { "{" } else { "," };
          format!("\"{}\\\"{}\\\":\" + {} + ", before, name, value)
        })
        .collect();
      return match fields.is_empty() {
        true => "\"{}\"".to_string(),
        false => format!("{}\"}}\"", fields.concat()),
      };
    }
    let fields: Vec<String> = fields
      .iter()
      .map(|(name, value)| format!("Field {{ key: \"{}\", value: {} }}", name, value))
      .collect();
    format!("Json::Object {{ fields: [{}] }}", fields.join(", "))
  }
}

struct Gen<'a> {
  db: &'a [StructInfo],
  /// What the prelude's `Option` is called in the linked program.
  option: &'a str,
  /// What the prelude's `Set` is called there.
  set: &'a str,
  /// Each type's id (see `stable_ids`).
  ids: StableIds,
  /// The types that functions are asked for, and what they make, each once.
  asked: FxHashSet<(String, Makes)>,
  /// Those not yet written.
  pending: Vec<(String, Makes)>,
  /// Each array helper's id, by its element type as written.
  arrays: StableIds,
  /// Each array-writing helper's id, by its element type as written, and what it makes.
  written_arrays: StableIds,
  /// Each map helper's id, by its values' type as written, and what it makes.
  maps: StableIds,
  /// Each object-shape helper's id, by its type as written.
  shapes: StableIds,
  /// Each tuple helper's id, by its type as written.
  tuples: StableIds,
  out: String,
  fresh: usize,
}

/// Decoders and encoders for `requests`, `(type, method)` with `type` named as in the
/// linked program, and for each `(type, writes)` that can't be read or written, why.
/// `names` are what the prelude's `Option` and `Set` are called there.
pub(crate) fn generate(
  db: &[StructInfo],
  names: Prelude<'_>,
  requests: &[(String, String)],
) -> (Decoders, Vec<(String, bool, String)>) {
  let mut problems: Vec<(String, bool, String)> = Vec::new();
  let mut ok = Vec::new();
  for (ty, method) in requests {
    let w = writes(method);
    match check_root(db, names, ty, w) {
      Ok(()) => ok.push((ty.clone(), method.clone())),
      Err(reason) => {
        if !problems.iter().any(|(t, pw, _)| t == ty && *pw == w) {
          problems.push((ty.clone(), w, reason));
        }
      }
    }
  }
  let mut gen = Gen {
    db,
    option: names.option,
    set: names.set,
    ids: StableIds::default(),
    asked: FxHashSet::default(),
    pending: Vec::new(),
    arrays: StableIds::default(),
    written_arrays: StableIds::default(),
    maps: StableIds::default(),
    shapes: StableIds::default(),
    tuples: StableIds::default(),
    out: String::from(HELPERS),
    fresh: 0,
  };
  let mut entries = FxHashMap::default();
  for (ty, method) in &ok {
    let makes = match method.as_str() {
      "encode" => Makes::Text,
      "to_json" => Makes::Json,
      _ => Makes::Value,
    };
    let k = gen.ask(ty, makes);
    let name = match method.as_str() {
      "decode" => format!("__ds_json_decode{}", k),
      "encode" => format!("__ds_json_encode{}", k),
      "to_json" => format!("__ds_json_to{}", k),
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
      "encode" => format!(
        "pub f {}(value: __ds_jt{}): string = __ds_json_wo{}(value)\n",
        name, k, k
      ),
      // The encoder itself.
      "to_json" => String::new(),
      _ => format!(
        "pub f {}(value: Json): Result<__ds_jt{}, JsonError> = __ds_json_from{}(value, \"\")\n",
        name, k, k
      ),
    };
  }
  while let Some((ty, makes)) = gen.pending.pop() {
    match makes {
      Makes::Value => gen.write_type(&ty),
      _ => gen.write_encoder(&ty, makes),
    }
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

/// 2^53: whole numbers below it are all `f64`s, and from it on, only some.
const EXACT: &str = "9007199254740992.0";

/// Whether it's an integer type that holds more than an `f64` does exactly.
fn is_wide(name: &str) -> bool {
  matches!(name, "i64" | "u64")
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
  for (n, type_params, fields, opaque) in db {
    if n == name {
      // Its fields are its module's own business, so they can't be read or written.
      if *opaque {
        return Some(Err(format!(
          "`{}` is opaque, so JSON has no form for it",
          own_name(name)
        )));
      }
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

/// The field `value` that a variant whose `fields` have no names has in JSON: its value, or an
/// array of its values.
fn held(fields: &[StructField]) -> StructField {
  StructField {
    name: "value".to_string(),
    ty: match fields {
      [one] => one.ty.clone(),
      _ => TypeExpr::Tuple(fields.iter().map(|f| f.ty.clone()).collect()),
    },
    default: None,
  }
}

/// Whether a value of the type named `root` can be read from JSON (or written as JSON, if
/// `writes`), and if not, why.
fn check_root(
  db: &[StructInfo],
  names: Prelude<'_>,
  root: &str,
  writes: bool,
) -> Result<(), String> {
  let mut seen = FxHashSet::default();
  match def(db, root) {
    Some(Ok(_)) => check_named(db, names, root, writes, &mut seen),
    Some(Err(reason)) => Err(reason),
    None => Err(format!("`{}` isn't a struct or an enum", own_name(root))),
  }
}

fn check_named(
  db: &[StructInfo],
  names: Prelude<'_>,
  name: &str,
  writes: bool,
  seen: &mut FxHashSet<String>,
) -> Result<(), String> {
  if !seen.insert(name.to_string()) {
    return Ok(());
  }
  let fields: Vec<&StructField> = match def(db, name) {
    Some(Ok(Def::Struct(fields))) => fields.iter().collect(),
    Some(Ok(Def::Enum(variants))) => variants.iter().flat_map(|(_, f)| f.iter()).collect(),
    Some(Err(reason)) => return Err(reason),
    None => return Err(format!("`{}` isn't a struct or an enum", own_name(name))),
  };
  for field in fields {
    check(db, names, &field.ty, writes, seen).map_err(|what| match what {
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

/// Whether `name` is a number type: `number`, `i32`, `f64`, ...
fn is_number(name: &str) -> bool {
  ast::num::NumTy::from_name(name).is_some()
}

fn check(
  db: &[StructInfo],
  names: Prelude<'_>,
  ty: &TypeExpr,
  writes: bool,
  seen: &mut FxHashSet<String>,
) -> Result<(), Problem> {
  match ty {
    TypeExpr::Named { path, args, .. } => match (path.as_slice(), args.as_slice()) {
      ([p], []) if matches!(p.as_str(), "string" | "boolean" | "json/Json") || is_number(p) => {
        Ok(())
      }
      ([p], [inner]) if p == names.option => check(db, names, inner, writes, seen),
      // A set is an array of its elements.
      ([p], [inner]) if p == names.set => check(db, names, inner, writes, seen),
      ([p], []) if def(db, p).is_some() => {
        check_named(db, names, p, writes, seen).map_err(Problem::Inner)
      }
      ([p], [key, value]) if is_map_name(p) => match key {
        TypeExpr::Named { path, .. } if path == &["string"] => {
          check(db, names, value, writes, seen)
        }
        _ => Err(Problem::Leaf(
          "a map whose keys aren't strings, which an object in JSON has".to_string(),
        )),
      },
      _ => Err(Problem::Leaf(format!(
        "`{}`, which JSON has no form for",
        match path.last() {
          Some(p) if is_map_name(p) => "Map",
          Some(p) => own_name(p),
          None => "?",
        }
      ))),
    },
    TypeExpr::Array(t) => check(db, names, t, writes, seen),
    TypeExpr::Shape(fields) => fields
      .iter()
      .try_for_each(|(_, t)| check(db, names, t, writes, seen)),
    TypeExpr::Union(members) => {
      // Written, the member a value is is found by its type: arrays (any element type)
      // all look alike, and an object type is no type a value has.
      if writes {
        let arrays = members
          .iter()
          .filter(|m| matches!(m, TypeExpr::Array(_) | TypeExpr::Tuple(_)))
          .count();
        if arrays > 1 {
          return Err(Problem::Leaf(
            "a union of arrays or tuples, which a value can't be told apart by".to_string(),
          ));
        }
        if members.iter().filter(|m| is_map(m)).count() > 1 {
          return Err(Problem::Leaf(
            "a union of maps, which a value can't be told apart by".to_string(),
          ));
        }
        if members.iter().any(|m| matches!(m, TypeExpr::Shape(_))) {
          return Err(Problem::Leaf(
            "a union with an object type, which a value can't be told apart by".to_string(),
          ));
        }
      }
      members
        .iter()
        .try_for_each(|t| check(db, names, t, writes, seen))
    }
    TypeExpr::Function { .. } | TypeExpr::CFunction { .. } => {
      Err(Problem::Leaf("a function".to_string()))
    }
    // A tuple is an array of so many elements.
    TypeExpr::Tuple(elements) => elements
      .iter()
      .try_for_each(|t| check(db, names, t, writes, seen)),
    TypeExpr::Missing => Err(Problem::Leaf("a type that couldn't be read".to_string())),
  }
}

/// Whether a type called `name`, which the program doesn't have, is the built-in `Map`.
fn is_map_name(name: &str) -> bool {
  name == MAP || name == "Map"
}

/// Whether `ty` is a `Map<K, V>`.
fn is_map(ty: &TypeExpr) -> bool {
  matches!(ty, TypeExpr::Named { path, .. } if path.len() == 1 && is_map_name(&path[0]))
}

impl Gen<'_> {
  /// The id of the type named `name`, given if it has none.
  fn id(&mut self, name: &str) -> String {
    self.ids.id(name).0
  }

  /// The id of the type named `name`, with the function that `makes` it, or from it, to
  /// write if it isn't yet.
  fn ask(&mut self, name: &str, makes: Makes) -> String {
    if self.asked.insert((name.to_string(), makes)) {
      self.pending.push((name.to_string(), makes));
    }
    self.id(name)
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
        ([p], []) if matches!(p.as_str(), "string" | "boolean") || is_number(p) => p.clone(),
        ([p], [inner]) if p == self.option => format!("Option<{}>", self.written(inner)),
        ([p], [inner]) if p == self.set => format!("Set<{}>", self.written(inner)),
        ([p], [_, value]) if is_map_name(p) => format!("Map<string, {}>", self.written(value)),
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
      TypeExpr::Tuple(elements) => {
        let elements: Vec<String> = elements.iter().map(|t| self.written(t)).collect();
        match elements.as_slice() {
          [one] => format!("({},)", one),
          _ => format!("({})", elements.join(", ")),
        }
      }
      TypeExpr::Function { .. } | TypeExpr::CFunction { .. } | TypeExpr::Missing => {
        "Json".to_string()
      }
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
        ([p], []) if p == "number" || p == "f64" => kind(self.fresh(), "Number", "a number"),
        // Another float type: a JSON number, rounded to it. Another number type: a JSON
        // number it holds (an integer type, a whole one in its range), converted.
        ([p], []) if p == "f32" || p == "f16" || p == "bf16" => {
          let k = self.fresh();
          format!(
            "match {v} {{ Json::Number {{ value: __ds_n{k} }} => Result::Ok {{ value: __ds_n{k} as {p} }}, _ => __ds_json_fail(\"expected a number\", {at}) }}"
          )
        }
        // (From 2^53 on, a `Json`'s number may not be the one that was written: another close to
        // it, or one of the type where that wasn't.)
        ([p], []) if is_number(p) => {
          let k = self.fresh();
          let refuse = match p.as_str() {
            "i64" => Some((
              format!("__ds_n{k} >= {EXACT} || __ds_n{k} <= -{EXACT}"),
              "between -2^53 and 2^53",
            )),
            "u64" => Some((format!("__ds_n{k} >= {EXACT}"), "below 2^53")),
            _ => None,
          };
          let refuse = refuse.map_or(String::new(), |(past, which)| {
            format!("if {past} {{ __ds_json_fail(\"expected a whole number {which} (a larger one may not be exact)\", {at}) }} else ")
          });
          format!(
            "match {v} {{ Json::Number {{ value: __ds_n{k} }} => {refuse}if __ds_n{k} as {p} as f64 == __ds_n{k} {{ Result::Ok {{ value: __ds_n{k} as {p} }} }} else {{ __ds_json_fail(\"expected a whole number that fits in {a} {p}\", {at}) }}, _ => __ds_json_fail(\"expected a number\", {at}) }}",
            a = if p.starts_with('i') { "an" } else { "a" },
          )
        }
        ([p], []) if p == "string" => kind(self.fresh(), "String", "a string"),
        ([p], []) if p == "boolean" => kind(self.fresh(), "Bool", "true or false"),
        ([p], []) if p == "json/Json" => format!("Result::Ok {{ value: {} }}", v),
        ([p], [inner]) if p == self.option => {
          let k = self.fresh();
          let inner = self.dec(inner, v, at);
          format!(
            "match {v} {{ Json::Null => Result::Ok {{ value: Option::None }}, _ => match {inner} {{ Result::Ok {{ value: __ds_o{k} }} => Result::Ok {{ value: Option::Some {{ value: __ds_o{k} }} }}, Result::Err {{ error: __ds_e{k} }} => Result::Err {{ error: __ds_e{k} }} }} }}"
          )
        }
        // An array of its elements, each once.
        ([p], [inner]) if p == self.set => {
          let k = self.fresh();
          let elements = self.dec(&TypeExpr::Array(Box::new(inner.clone())), v, at);
          format!(
            "match {elements} {{ Result::Ok {{ value: __ds_s{k} }} => Result::Ok {{ value: __ds_s{k}.to_set() }}, Result::Err {{ error: __ds_e{k} }} => Result::Err {{ error: __ds_e{k} }} }}"
          )
        }
        ([p], [_, value]) if is_map_name(p) => {
          let k = self.map(value, Makes::Value);
          let f = self.fresh();
          format!(
            "match {v} {{ Json::Object {{ fields: __ds_xs{f} }} => __ds_json_map{k}(__ds_xs{f}, {at}), _ => __ds_json_fail(\"expected an object\", {at}) }}"
          )
        }
        ([p], _) => format!("__ds_json_from{}({}, {})", self.ask(p, Makes::Value), v, at),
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
      TypeExpr::Tuple(elements) => {
        let k = self.tuple(ty, elements);
        format!("__ds_json_tup{}({}, {})", k, v, at)
      }
      TypeExpr::Function { .. } | TypeExpr::CFunction { .. } | TypeExpr::Missing => {
        format!("Result::Ok {{ value: {} }}", v)
      }
    }
  }

  /// The id of the helper reading an array of `elem`s, written if it's new.
  fn array(&mut self, elem: &TypeExpr) -> String {
    let written = self.written(elem);
    let (k, new) = self.arrays.id(&written);
    if !new {
      return k;
    }
    let read = self.dec(elem, "x", "at + \"[\" + i + \"]\"");
    // An element that doesn't fit leaves the function with its error, through `?`.
    self.out += &format!(
      "\npub f __ds_json_arr{k}(xs: [Json], at: string): Result<[{written}], JsonError> =\n  for x in xs |[]| |acc, i| acc.push(({read})?)\n"
    );
    k
  }

  /// The id of the helper reading a map of `value`s (or writing one), written if it's new.
  fn map(&mut self, value: &TypeExpr, makes: Makes) -> String {
    let written = self.written(value);
    // (As an id is worked out from this, it's to stay the same.)
    let id = match makes {
      Makes::Value => "false",
      Makes::Json => "true",
      Makes::Text => "text",
    };
    let (k, new) = self.maps.id(&format!("{} {}", written, id));
    if !new {
      return k;
    }
    let helper = if makes == Makes::Text {
      let value = self.enc(value, "x.value", makes);
      format!(
        "\npub f __ds_json_wmap{k}(m: Map<string, {written}>): string = (for x in m |\"{{\"| |out, i| out + (if i > 0 {{ \",\" }} else {{ \"\" }}) + __quote(x.key) + \":\" + {value}) + \"}}\"\n"
      )
    } else if makes == Makes::Json {
      let value = self.enc(value, "x.value", makes);
      format!(
        "\npub f __ds_json_tmap{k}(m: Map<string, {written}>): Json = Json::Object {{ fields: for x in m |[]| |acc, i| acc.push(Field {{ key: x.key, value: {value} }}) }}\n"
      )
    } else {
      // (A key the text repeats has its last value, as a struct's field does.)
      let read = self.dec(value, "__ds_v", "__ds_json_key(at, x.key)");
      format!(
        "\npub f __ds_json_map{k}(xs: [Field], at: string): Result<Map<string, {written}>, JsonError> =\n  for x in xs |[:]| |acc, i| {{\n    let __ds_v = x.value\n    acc.set(x.key, ({read})?)\n  }}\n"
      )
    };
    self.out += &helper;
    k
  }

  /// The id of the helper reading a tuple of type `ty` from a JSON array of exactly as many
  /// elements, written if it's new.
  fn tuple(&mut self, ty: &TypeExpr, elements: &[TypeExpr]) -> String {
    let written = self.written(ty);
    let (k, new) = self.tuples.id(&written);
    if !new {
      return k;
    }
    let body = self.elements(elements, |made| match made {
      [one] => format!("({},)", one),
      _ => format!("({})", made.join(", ")),
    });
    self.out += &format!(
      "\npub f __ds_json_tup{k}(j: Json, at: string): Result<{written}, JsonError> = {body}\n"
    );
    k
  }

  /// The body of a helper reading an array `j` of exactly as many `elements`, giving what
  /// `make` makes of their names.
  fn elements(&mut self, elements: &[TypeExpr], make: impl FnOnce(&[String]) -> String) -> String {
    let n = elements.len();
    let mut reads = String::new();
    let mut made = Vec::new();
    for (i, t) in elements.iter().enumerate() {
      let read = self.dec(t, &format!("items[{}]", i), &format!("at + \"[{}]\"", i));
      reads += &format!("    let __ds_t{i} = ({read})?\n");
      made.push(format!("__ds_t{}", i));
    }
    let made = make(&made);
    let what = if n == 1 {
      "1 element".to_string()
    } else {
      format!("{} elements", n)
    };
    format!(
      "match j {{\n  Json::Array {{ items }} => if items.length() == {n} {{\n{reads}    {made}\n  }} else {{ __ds_json_fail(\"expected an array of {what}\", at)? }},\n  _ => __ds_json_fail(\"expected an array\", at)?,\n}}"
    )
  }

  /// The id of the helper reading an object of the shape `ty`, written if it's new.
  fn shape(&mut self, ty: &TypeExpr, fields: &[(String, TypeExpr)]) -> String {
    let written = self.written(ty);
    let (k, new) = self.shapes.id(&written);
    if !new {
      return k;
    }
    let fields: Vec<StructField> = fields
      .iter()
      .map(|(name, ty)| StructField {
        name: name.clone(),
        ty: ty.clone(),
        default: None,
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
        TypeExpr::Named { path, args, .. } if path == &[self.option] && args.len() == 1 => {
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
      // A tuple struct is written as its value, or an array of its values.
      Def::Struct([field]) if are_positional(std::slice::from_ref(field)) => {
        let read = self.dec(&field.ty.clone(), "j", "at");
        self.out += &format!(
          "\npub f __ds_json_from{k}(j: Json, at: string): Result<__ds_jt{k}, JsonError> = {{\n  let __ds_t0 = ({read})?\n  __ds_jt{k}(__ds_t0)\n}}\n"
        );
      }
      Def::Struct(fields) if are_positional(fields) => {
        let types: Vec<TypeExpr> = fields.iter().map(|f| f.ty.clone()).collect();
        let body = self.elements(&types, |made| format!("__ds_jt{k}({})", made.join(", ")));
        self.out += &format!(
          "\npub f __ds_json_from{k}(j: Json, at: string): Result<__ds_jt{k}, JsonError> = {body}\n"
        );
      }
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
          let (reads, made) = match are_positional(fields) {
            true => self.fields(&[held(fields)]),
            false => self.fields(fields),
          };
          let value = if are_positional(fields) {
            let values: Vec<String> = match fields.len() {
              1 => vec!["__ds_f_value".to_string()],
              n => (0..n).map(|i| format!("__ds_f_value.{i}")).collect(),
            };
            format!("__ds_jt{k}::{variant}({})", values.join(", "))
          } else if fields.is_empty() {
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

  /// An expression giving the `Json`, or the text, that the value of the expression `v`, a
  /// `ty`, is written as.
  fn enc(&mut self, ty: &TypeExpr, v: &str, makes: Makes) -> String {
    let text = makes == Makes::Text;
    match ty {
      TypeExpr::Named { path, args, .. } => match (path.as_slice(), args.as_slice()) {
        ([p], []) if text && is_wide(p) => format!("__json_text({})", v),
        ([p], []) if text && is_number(p) => format!("__json_text({} as f64)", v),
        ([p], []) if text && p == "boolean" => format!("__json_text({})", v),
        ([p], []) if text && p == "string" => format!("__quote({})", v),
        ([p], []) if text && p == "json/Json" => format!("stringify({})", v),
        ([p], []) if is_number(p) => format!("Json::Number {{ value: {} as f64 }}", v),
        ([p], []) if p == "string" => format!("Json::String {{ value: {} }}", v),
        ([p], []) if p == "boolean" => format!("Json::Bool {{ value: {} }}", v),
        ([p], []) if p == "json/Json" => v.to_string(),
        ([p], [inner]) if p == self.option => {
          let k = self.fresh();
          let inner = self.enc(inner, &format!("__ds_s{}", k), makes);
          format!(
            "match {v} {{ Option::Some {{ value: __ds_s{k} }} => {inner}, Option::None => {} }}",
            makes.null()
          )
        }
        ([p], [inner]) if p == self.set => self.enc(
          &TypeExpr::Array(Box::new(inner.clone())),
          &format!("({}).to_array()", v),
          makes,
        ),
        ([p], [_, value]) if is_map_name(p) => {
          format!(
            "__ds_json_{}map{}({})",
            makes.letter(),
            self.map(value, makes),
            v
          )
        }
        ([p], _) => format!("__ds_json_{}o{}({})", makes.letter(), self.ask(p, makes), v),
        _ => v.to_string(),
      },
      TypeExpr::Array(elem) => {
        let k = self.written_array(elem, makes);
        format!("__ds_json_{}arr{}({})", makes.letter(), k, v)
      }
      TypeExpr::Shape(fields) => {
        let fields: Vec<(String, String)> = fields
          .iter()
          .map(|(name, t)| {
            let value = self.enc(t, &format!("{}.{}", v, name), makes);
            (name.to_string(), value)
          })
          .collect();
        makes.object(&fields)
      }
      // The member the value is, by its type.
      TypeExpr::Union(members) => {
        let mut cases = Vec::new();
        for m in members {
          let k = self.fresh();
          let name = format!("__ds_m{}", k);
          match m {
            TypeExpr::Named { path, args, .. } if path == &[self.option] && args.len() == 1 => {
              let inner = self.enc(&args[0], &name, makes);
              cases.push(format!("Option::Some {{ value: {name} }} => {inner}"));
              cases.push(format!("Option::None => {}", makes.null()));
            }
            TypeExpr::Array(_) => {
              let value = self.enc(m, &name, makes);
              cases.push(format!("[...{name}] => {value}"));
            }
            _ => {
              // (A type test is for any map.)
              let written = if is_map(m) {
                "Map".to_string()
              } else {
                self.written(m)
              };
              let value = self.enc(m, &name, makes);
              cases.push(format!("{written} {name} => {value}"));
            }
          }
        }
        format!("match {} {{ {} }}", v, cases.join(", "))
      }
      // An array of its elements.
      TypeExpr::Tuple(elements) => {
        let items: Vec<String> = elements
          .iter()
          .enumerate()
          .map(|(i, t)| self.enc(t, &format!("({}).{}", v, i), makes))
          .collect();
        makes.array(&items)
      }
      TypeExpr::Function { .. } | TypeExpr::CFunction { .. } | TypeExpr::Missing => makes.null(),
    }
  }

  /// The id of the helper writing an array of `elem`s, written if it's new.
  fn written_array(&mut self, elem: &TypeExpr, makes: Makes) -> String {
    let written = self.written(elem);
    let (k, new) = match makes {
      Makes::Text => self.written_arrays.id(&format!("{} text", written)),
      _ => self.written_arrays.id(&written),
    };
    if !new {
      return k;
    }
    let item = self.enc(elem, "x", makes);
    if makes == Makes::Text {
      self.out += &format!(
        "\npub f __ds_json_warr{k}(xs: [{written}]): string = (for x in xs |\"[\"| |out, i| out + (if i > 0 {{ \",\" }} else {{ \"\" }}) + {item}) + \"]\"\n"
      );
      return k;
    }
    self.out += &format!(
      "\npub f __ds_json_tarr{k}(xs: [{written}]): Json = Json::Array {{ items: for x in xs |[]| |acc, i| acc.push({item}) }}\n"
    );
    k
  }

  /// The name and what's made of the value of each of `fields`, read from the variables
  /// they're bound to (`__ds_c_x`, by `bound`).
  fn written_fields(
    &mut self,
    fields: &[StructField],
    bound: impl Fn(&str) -> String,
    makes: Makes,
  ) -> Vec<(String, String)> {
    fields
      .iter()
      .map(|field| {
        let value = self.enc(&field.ty, &bound(&field.name), makes);
        (field.name.to_string(), value)
      })
      .collect()
  }

  /// What a tuple struct's values, `named` by position, are written as: the one alone, or an
  /// array of them.
  fn held_values(
    &mut self,
    types: &[TypeExpr],
    named: impl Fn(usize) -> String,
    makes: Makes,
  ) -> String {
    if let [ty] = types {
      return self.enc(ty, &named(0), makes);
    }
    let items: Vec<String> = types
      .iter()
      .enumerate()
      .map(|(i, t)| self.enc(t, &named(i), makes))
      .collect();
    makes.array(&items)
  }

  /// The encoder of the type named `name`: `__ds_json_to{k}(value)`, which gives a `Json`, or
  /// `__ds_json_wo{k}(value)`, which gives text.
  fn write_encoder(&mut self, name: &str, makes: Makes) {
    let k = self.id(name);
    let def = match def(self.db, name) {
      Some(Ok(def)) => def,
      _ => return,
    };
    let body = match def {
      Def::Struct(fields) if are_positional(fields) => {
        let types: Vec<TypeExpr> = fields.iter().map(|f| f.ty.clone()).collect();
        self.held_values(&types, |i| format!("value.{i}"), makes)
      }
      Def::Struct(fields) => {
        let fields = fields.to_vec();
        let written = self.written_fields(&fields, |f| format!("value.{}", f), makes);
        makes.object(&written)
      }
      Def::Enum(variants) => {
        let variants: Vec<(String, Vec<StructField>)> =
          variants.into_iter().map(|(v, f)| (v, f.to_vec())).collect();
        // Names alone, if no variant has fields.
        let names_only = variants.iter().all(|(_, fields)| fields.is_empty());
        let mut cases = Vec::new();
        for (variant, fields) in &variants {
          if names_only {
            cases.push(format!("__ds_jt{k}::{variant} => {}", makes.name(variant)));
            continue;
          }
          let mut written = vec![("type".to_string(), makes.name(variant))];
          if are_positional(fields) {
            let types: Vec<TypeExpr> = fields.iter().map(|f| f.ty.clone()).collect();
            let name = |i: usize| format!("__ds_c_{i}");
            let value = self.held_values(&types, name, makes);
            written.push(("value".to_string(), value));
            let binds: Vec<String> = (0..fields.len()).map(name).collect();
            cases.push(format!(
              "__ds_jt{k}::{variant}({}) => {}",
              binds.join(", "),
              makes.object(&written)
            ));
            continue;
          }
          written.extend(self.written_fields(fields, |f| format!("__ds_c_{}", f), makes));
          let pattern = if fields.is_empty() {
            format!("__ds_jt{k}::{variant}")
          } else {
            let binds: Vec<String> = fields
              .iter()
              .map(|f| format!("{}: __ds_c_{}", f.name, f.name))
              .collect();
            format!("__ds_jt{k}::{variant} {{ {} }}", binds.join(", "))
          };
          cases.push(format!("{pattern} => {}", makes.object(&written)));
        }
        format!("match value {{\n  {},\n}}", cases.join(",\n  "))
      }
    };
    let (letter, gives) = (makes.letter(), makes.ty());
    self.out += &format!("\npub f __ds_json_{letter}o{k}(value: __ds_jt{k}): {gives} = {body}\n");
  }
}
