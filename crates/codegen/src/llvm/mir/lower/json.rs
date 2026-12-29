//! Writing any value as JSON text, for the `json` module's `encode` and `to_json`
//! (`__json_text`): as `T::encode` writes a struct or enum (see docs/design/json.md), and
//! as `text.rs` writes a value for `print`, with one function per kind of value. The
//! JavaScript backend's is `json` in `values.js`; `tests/programs/json_any.ds` has them
//! agree. The checker keeps out what JSON can't hold: what's left of that (a function, a
//! task, bytes) is written as `null`.

use hir::ty::HELD;

use super::super::{ArithOp, CmpOp, FunctionBuilder, Kind, Op, Var};
use super::Lowerer;
use crate::llvm::string_methods::StrMethod;

impl Lowerer<'_, '_> {
  /// `v` as JSON text.
  pub(super) fn json_written(&mut self, b: &mut FunctionBuilder, v: Var) -> Result<Var, String> {
    let kind = b.kind(v);
    let name = format!("ds_json_{}", self.generator.code(kind));
    if self.text_functions.insert(name.clone()) {
      let func = self.in_own_function(|this| {
        let mut b = FunctionBuilder::new(&name, Kind::Str);
        let v = b.param(kind, Some("value"));
        let text = this.json_value(&mut b, v)?;
        b.ret(text);
        Ok::<_, String>(b.finish())
      })?;
      self.functions.push(func);
    }
    Ok(b.emit(
      Kind::Str,
      Op::Call {
        func: name,
        args: vec![v],
      },
    ))
  }

  fn json_value(&mut self, b: &mut FunctionBuilder, v: Var) -> Result<Var, String> {
    match b.kind(v) {
      Kind::Bool => self.as_text(b, v),
      Kind::Int => {
        let n = b.emit(Kind::Number, Op::IntToNumber(v));
        self.as_text(b, n)
      }
      k @ Kind::Num(_) if k.is_integer() => self.as_text(b, v),
      Kind::Number | Kind::Num(_) => {
        // A number that isn't finite is `null`, as `JSON.stringify` writes it: `n - n` is 0
        // only for one that is.
        let n = if b.kind(v) == Kind::Number {
          v
        } else {
          b.emit(Kind::Number, Op::Convert(v))
        };
        let diff = b.emit(Kind::Number, Op::Arith(ArithOp::Sub, n, n));
        let zero = b.emit(Kind::Number, Op::Number(0.0));
        let finite = b.emit(Kind::Bool, Op::Compare(CmpOp::Eq, diff, zero));
        let text = self.as_text(b, n)?;
        Ok(Self::either(b, finite, |_| text, |b| Self::word(b, "null")))
      }
      Kind::Str => Ok(b.emit(
        Kind::Str,
        Op::StrMethod {
          method: StrMethod::JsonQuote,
          args: vec![v],
        },
      )),
      Kind::Bytes | Kind::Task(_) | Kind::Func(_) | Kind::Channel(_) => Ok(Self::word(b, "null")),
      Kind::Boxed(id) => {
        let inner = b.emit(self.generator.box_inner(id), Op::Unbox(v));
        self.json_value(b, inner)
      }
      Kind::Union(_) => self.switch_on_union(b, v, |lowerer, b, member, _| {
        lowerer.json_written(b, member)
      }),
      Kind::Object(id) => self.json_object(b, v, id),
      // As an array of its numbers, or its answers.
      Kind::Vector(..) | Kind::Mask(_) => {
        let open = Self::word(b, "[");
        let text = self.each_of_vector(b, v, open, ",", Self::json_written)?;
        let close = Self::word(b, "]");
        Ok(b.emit(Kind::Str, Op::Concat(text, close)))
      }
      Kind::Array(arr) => match self.generator.array_elem(arr) {
        None => Ok(Self::word(b, "[]")),
        Some(elem) => self.json_list(b, v, |lowerer, b, i| {
          let x = b.emit(elem, Op::ArrayGet(v, i));
          lowerer.json_written(b, x)
        }),
      },
      Kind::Map(_) => {
        if self.generator.map_parts(b.kind(v)).is_none() {
          return Ok(Self::word(b, "{}"));
        }
        let entries = self.map_entries(b, v);
        let Kind::Array(arr) = b.kind(entries) else {
          return Err("LLVM backend: a map's entries aren't an array".to_string());
        };
        let Some(elem) = self.generator.array_elem(arr) else {
          return Ok(Self::word(b, "{}"));
        };
        let open = Self::word(b, "{");
        let text = Self::each(b, entries, open, |b, i, text| {
          let comma = Self::comma_after_first(b, i);
          let text = b.emit(Kind::Str, Op::Concat(text, comma));
          let entry = b.emit(elem, Op::ArrayGet(entries, i));
          let key = self.read_field(b, entry, "key")?;
          let key = self.as_text(b, key)?;
          let key = b.emit(
            Kind::Str,
            Op::StrMethod {
              method: StrMethod::JsonQuote,
              args: vec![key],
            },
          );
          let text = b.emit(Kind::Str, Op::Concat(text, key));
          let colon = Self::word(b, ":");
          let text = b.emit(Kind::Str, Op::Concat(text, colon));
          let value = self.read_field(b, entry, "value")?;
          let value = self.json_written(b, value)?;
          Ok(b.emit(Kind::Str, Op::Concat(text, value)))
        })?;
        let close = Self::word(b, "}");
        Ok(b.emit(Kind::Str, Op::Concat(text, close)))
      }
    }
  }

  /// `""` at position 0, `","` after it.
  fn comma_after_first(b: &mut FunctionBuilder, i: Var) -> Var {
    let zero = b.emit(Kind::Int, Op::Int(0));
    let first = b.emit(Kind::Bool, Op::IntEq(i, zero));
    Self::either(b, first, |b| Self::word(b, ""), |b| Self::word(b, ","))
  }

  /// `[a,b]`, `item` writing the one at an index of `xs`.
  fn json_list(
    &mut self,
    b: &mut FunctionBuilder,
    xs: Var,
    item: impl FnOnce(&mut Self, &mut FunctionBuilder, Var) -> Result<Var, String>,
  ) -> Result<Var, String> {
    let open = Self::word(b, "[");
    let text = Self::each(b, xs, open, |b, i, text| {
      let comma = Self::comma_after_first(b, i);
      let text = b.emit(Kind::Str, Op::Concat(text, comma));
      let written = item(self, b, i)?;
      Ok(b.emit(Kind::Str, Op::Concat(text, written)))
    })?;
    let close = Self::word(b, "]");
    Ok(b.emit(Kind::Str, Op::Concat(text, close)))
  }

  /// The `n` elements of `v`, by position, as an array: `[1,"a"]`.
  fn json_elements(&mut self, b: &mut FunctionBuilder, v: Var, n: usize) -> Result<Var, String> {
    let mut text = Self::word(b, "[");
    for i in 0..n {
      if i > 0 {
        let comma = Self::word(b, ",");
        text = b.emit(Kind::Str, Op::Concat(text, comma));
      }
      let element = self.read_field(b, v, &i.to_string())?;
      let written = self.json_written(b, element)?;
      text = b.emit(Kind::Str, Op::Concat(text, written));
    }
    let close = Self::word(b, "]");
    Ok(b.emit(Kind::Str, Op::Concat(text, close)))
  }

  /// What the tuple struct `v` of `n` fields holds: its value, or an array of its values.
  fn json_positional(&mut self, b: &mut FunctionBuilder, v: Var, n: usize) -> Result<Var, String> {
    if n > 1 {
      return self.json_elements(b, v, n);
    }
    let value = self.read_field(b, v, "0")?;
    self.json_written(b, value)
  }

  /// A struct's fields in the order it declares them, a plain object's in the order of
  /// their names; `Option`'s variants as `null` and the value; a `Json` as what it holds; an enum's variant with its
  /// name as `"type"`, or its name alone when no variant of its enum has fields.
  fn json_object(&mut self, b: &mut FunctionBuilder, v: Var, id: usize) -> Result<Var, String> {
    let shape = self.generator.shape(id);
    // A tuple: an array of its elements.
    if shape.name.as_deref() == Some(crate::llvm::kinds::TUPLE) {
      return self.json_elements(b, v, shape.fields.len());
    }
    // The prelude's `Set`: an array of its elements.
    if self.is_set(id) {
      return self.set_elements(b, v, ("[", ",", "]"), |lowerer, b, x| {
        lowerer.json_written(b, x)
      });
    }
    let mut fields: Vec<String> = shape.fields.iter().map(|(name, _)| name.clone()).collect();
    let full = shape.name.clone();
    if let Some(name) = &full {
      fields = self.generator.tycheck().fields_as_declared(name, fields);
    }
    let own = full
      .as_deref()
      .map(tycheck::own_name)
      .unwrap_or("")
      .to_string();
    if own == "Option::None" {
      return Ok(Self::word(b, "null"));
    }
    if own == "Option::Some" {
      let value = self.read_field(b, v, HELD)?;
      return self.json_written(b, value);
    }
    // A `Json` value is the JSON it holds.
    if let Some(variant) = full.as_deref().and_then(|n| n.strip_prefix("json/Json::")) {
      return match variant {
        "Null" => Ok(Self::word(b, "null")),
        "Array" => {
          let items = self.read_field(b, v, "items")?;
          self.json_written(b, items)
        }
        "Object" => {
          let fields = self.read_field(b, v, "fields")?;
          let Kind::Array(arr) = b.kind(fields) else {
            return Err("LLVM backend: a `Json::Object`'s fields aren't an array".to_string());
          };
          let Some(elem) = self.generator.array_elem(arr) else {
            return Ok(Self::word(b, "{}"));
          };
          let open = Self::word(b, "{");
          let text = Self::each(b, fields, open, |b, i, text| {
            let comma = Self::comma_after_first(b, i);
            let text = b.emit(Kind::Str, Op::Concat(text, comma));
            let field = b.emit(elem, Op::ArrayGet(fields, i));
            let key = self.read_field(b, field, "key")?;
            let key = self.json_written(b, key)?;
            let text = b.emit(Kind::Str, Op::Concat(text, key));
            let colon = Self::word(b, ":");
            let text = b.emit(Kind::Str, Op::Concat(text, colon));
            let value = self.read_field(b, field, "value")?;
            let value = self.json_written(b, value)?;
            Ok(b.emit(Kind::Str, Op::Concat(text, value)))
          })?;
          let close = Self::word(b, "}");
          Ok(b.emit(Kind::Str, Op::Concat(text, close)))
        }
        _ => {
          let value = self.read_field(b, v, "value")?;
          self.json_written(b, value)
        }
      };
    }
    let variant = own.rsplit_once("::").map(|(_, v)| v.to_string());
    let names_only = full
      .as_deref()
      .and_then(|n| self.generator.tycheck().names_only_enum(n))
      .unwrap_or(false);
    if let (Some(variant), true) = (&variant, names_only) {
      return Ok(Self::word(b, &serde_quote(variant)));
    }
    // A tuple struct: its value, or an array of its values. A variant has that as `"value"`.
    let positional = fields.first().is_some_and(|f| f == "0");
    if positional && variant.is_none() {
      return self.json_positional(b, v, fields.len());
    }
    let mut text = Self::word(b, "{");
    let mut first = true;
    if let Some(variant) = &variant {
      let tag = Self::word(b, &format!("\"type\":{}", serde_quote(variant)));
      text = b.emit(Kind::Str, Op::Concat(text, tag));
      first = false;
    }
    if positional {
      let before = Self::word(b, ",\"value\":");
      text = b.emit(Kind::Str, Op::Concat(text, before));
      let value = self.json_positional(b, v, fields.len())?;
      text = b.emit(Kind::Str, Op::Concat(text, value));
      fields.clear();
    }
    for field in &fields {
      let before = format!("{}{}:", if first { "" } else { "," }, serde_quote(field));
      first = false;
      let before = Self::word(b, &before);
      text = b.emit(Kind::Str, Op::Concat(text, before));
      let value = self.read_field(b, v, field)?;
      let value = self.json_written(b, value)?;
      text = b.emit(Kind::Str, Op::Concat(text, value));
    }
    let close = Self::word(b, "}");
    Ok(b.emit(Kind::Str, Op::Concat(text, close)))
  }
}

/// A name as a JSON string. Names are identifiers, so only `"` and `\` could need escaping.
fn serde_quote(name: &str) -> String {
  format!("\"{}\"", name.replace('\\', "\\\\").replace('"', "\\\""))
}
