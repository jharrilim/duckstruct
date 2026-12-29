//! Writing any value as it's written in a program, `Point { x: 1, y: 2 }`: what `print`
//! gives for one that isn't a number, a string or a boolean, and what a failed `assert`
//! shows. The JavaScript backend's is `text` in `values.js`; `tests/programs/print_values.ds`
//! has them agree.

use super::super::{CmpOp, FunctionBuilder, Kind, Op, Var, VectorOp};
use super::Lowerer;
use crate::llvm::bytes_methods::BytesMethod;
use crate::llvm::string_methods::StrMethod;
use tycheck::{typed_db::TypedDatabaseIdx, typed_hir::Ty};

impl Lowerer<'_, '_> {
  /// `v` as a program writes it: a string in quotes.
  pub(super) fn written(&mut self, b: &mut FunctionBuilder, v: Var) -> Result<Var, String> {
    let kind = b.kind(v);
    if matches!(kind, Kind::Number | Kind::Num(_) | Kind::Bool) {
      return self.as_text(b, v);
    }
    let func = self.text_function(kind)?;
    let args = vec![v];
    Ok(b.emit(Kind::Str, Op::Call { func, args }))
  }

  /// The function that writes values of `kind`, made the first time one is needed: each
  /// kind's calls those of the kinds in it, its own for a struct that holds itself.
  fn text_function(&mut self, kind: Kind) -> Result<String, String> {
    let name = format!("ds_text_{}", self.generator.code(kind));
    if self.text_functions.insert(name.clone()) {
      let func = self.in_own_function(|this| {
        let mut b = FunctionBuilder::new(&name, Kind::Str);
        let v = b.param(kind, Some("value"));
        let text = this.write_value(&mut b, v)?;
        b.ret(text);
        Ok::<_, String>(b.finish())
      })?;
      self.functions.push(func);
    }
    Ok(name)
  }

  /// The method that writes values of kind `kind`, if they're of one of the program's types that says how
  /// it's written (docs/design/to-string.md).
  pub(super) fn own_text(&self, kind: Kind) -> Option<TypedDatabaseIdx> {
    let Kind::Object(shape) = self.generator.seen_through(kind) else {
      return None;
    };
    let (trait_name, method) = self.generator.tycheck().own_text()?;
    let name = self.generator.shape(shape).name?;
    let tycheck = self.generator.tycheck();
    Some(tycheck.trait_impl_for(&name, method, Some(trait_name))?.0)
  }

  fn write_value(&mut self, b: &mut FunctionBuilder, v: Var) -> Result<Var, String> {
    if let Some(def) = self.own_text(b.kind(v)) {
      let text = self.call_trait_method(b, "to_string", &def, vec![v], &Ty::String(None))?;
      if b.kind(text) != Kind::Str && !self.nevers.contains(&text) {
        let gives = b.kind(text);
        return Err(format!(
          "LLVM backend: `to_string()` gives {gives}, not a string"
        ));
      }
      return Ok(text);
    }
    match b.kind(v) {
      Kind::Number | Kind::Num(_) | Kind::Bool => self.as_text(b, v),
      Kind::Int => {
        let n = b.emit(Kind::Number, Op::IntToNumber(v));
        self.as_text(b, n)
      }
      Kind::Str => Ok(self.write_string(b, v)),
      Kind::Bytes => Ok(self.write_bytes(b, v)),
      Kind::Task(_) => Ok(Self::word(b, "Task")),
      Kind::Channel(_) => Ok(Self::word(b, "Channel")),
      Kind::Func(shape) => {
        let params = self.generator.func_shape(shape).def;
        let count = match self.generator.tycheck().ty_db.expr(&params) {
          tycheck::typed_hir::TypedExpr::FunctionDef(def) => def.params.len(),
          _ => 0,
        };
        Ok(Self::word(
          b,
          &format!("f({})", vec!["_"; count].join(", ")),
        ))
      }
      Kind::Boxed(id) => {
        let inner = b.emit(self.generator.box_inner(id), Op::Unbox(v));
        self.write_value(b, inner)
      }
      Kind::Union(_) => {
        self.switch_on_union(b, v, |lowerer, b, member, _| lowerer.written(b, member))
      }
      Kind::Object(id) => self.write_object(b, v, id),
      // `f32x4 { 1, 2, 3, 4 }`, as a `Set` is written.
      kind @ (Kind::Vector(..) | Kind::Mask(_)) => {
        let name = match kind {
          Kind::Mask(count) => tycheck::vectors::mask_name(count),
          Kind::Vector(num, count) => tycheck::vectors::vector_name((num, count)),
          other => other.to_string(),
        };
        let open = Self::word(b, &format!("{} {{ ", name));
        let text = self.each_of_vector(b, v, open, ", ", Self::written)?;
        let close = Self::word(b, " }");
        Ok(b.emit(Kind::Str, Op::Concat(text, close)))
      }
      Kind::Array(arr) => match self.generator.array_elem(arr) {
        None => Ok(Self::word(b, "[]")),
        Some(elem) => self.write_list(b, v, |lowerer, b, i| {
          let x = b.emit(elem, Op::ArrayGet(v, i));
          lowerer.written(b, x)
        }),
      },
      Kind::Map(_) => {
        if self.generator.map_parts(b.kind(v)).is_none() {
          return Ok(Self::word(b, "[:]"));
        }
        let entries = self.map_entries(b, v);
        let Kind::Array(arr) = b.kind(entries) else {
          return Err("LLVM backend: a map's entries aren't an array".to_string());
        };
        let Some(elem) = self.generator.array_elem(arr) else {
          return Ok(Self::word(b, "[:]"));
        };
        let listed = self.write_list(b, entries, |lowerer, b, i| {
          let entry = b.emit(elem, Op::ArrayGet(entries, i));
          let key = lowerer.read_field(b, entry, "key")?;
          let key = lowerer.written(b, key)?;
          let colon = Self::word(b, ": ");
          let text = b.emit(Kind::Str, Op::Concat(key, colon));
          let value = lowerer.read_field(b, entry, "value")?;
          let value = lowerer.written(b, value)?;
          Ok(b.emit(Kind::Str, Op::Concat(text, value)))
        })?;
        // `[]` is an array: an empty map is `[:]`.
        let len = b.emit(Kind::Int, Op::ArrayLen(entries));
        let zero = b.emit(Kind::Int, Op::Int(0));
        let empty = b.emit(Kind::Bool, Op::IntEq(len, zero));
        Ok(Self::either(b, empty, |b| Self::word(b, "[:]"), |_| listed))
      }
    }
  }

  pub(super) fn word(b: &mut FunctionBuilder, text: &str) -> Var {
    b.emit(Kind::Str, Op::Str(text.to_string()))
  }

  /// `yes`'s string where `is` holds, or else `no`'s.
  pub(super) fn either(
    b: &mut FunctionBuilder,
    is: Var,
    yes: impl FnOnce(&mut FunctionBuilder) -> Var,
    no: impl FnOnce(&mut FunctionBuilder) -> Var,
  ) -> Var {
    let (on_yes, on_no, join) = (b.block(), b.block(), b.block());
    let text = b.block_param(join, Kind::Str, None);
    b.branch(is, (on_yes, vec![]), (on_no, vec![]));
    b.switch_to(on_yes);
    let y = yes(b);
    b.jump(join, vec![y]);
    b.switch_to(on_no);
    let n = no(b);
    b.jump(join, vec![n]);
    b.switch_to(join);
    text
  }

  /// `Point { x: 1, y: 2 }`, its fields in the order they're declared, `Color::Red` with
  /// none, or a plain object's in the order of their names.
  fn write_object(&mut self, b: &mut FunctionBuilder, v: Var, id: usize) -> Result<Var, String> {
    let shape = self.generator.shape(id);
    if shape.name.as_deref() == Some(crate::llvm::kinds::TUPLE) {
      return self.write_tuple(b, v, shape.fields.len());
    }
    if self.is_set(id) {
      return self.set_elements(b, v, ("Set {", ", ", "}"), |lowerer, b, x| {
        lowerer.written(b, x)
      });
    }
    let mut fields: Vec<String> = shape.fields.iter().map(|(name, _)| name.clone()).collect();
    if let Some(name) = &shape.name {
      fields = self.generator.tycheck().fields_as_declared(name, fields);
    }
    let name = shape.name.as_deref().map(tycheck::own_name);
    if fields.is_empty() {
      let none = match name {
        Some(variant) if variant.contains("::") => variant.to_string(),
        Some(name) => format!("{} {{}}", name),
        None => "{}".to_string(),
      };
      return Ok(Self::word(b, &none));
    }
    // `Meters(2.5)`, a struct whose fields have no names.
    let positional = fields[0] == "0";
    let space = if positional { "" } else { " " };
    let mut text = Self::word(b, &name.map(|n| format!("{n}{space}")).unwrap_or_default());
    for (i, field) in fields.iter().enumerate() {
      let before = match (positional, i) {
        (true, 0) => "(".to_string(),
        (true, _) => ", ".to_string(),
        (false, 0) => format!("{{ {field}: "),
        (false, _) => format!(", {field}: "),
      };
      let before = Self::word(b, &before);
      text = b.emit(Kind::Str, Op::Concat(text, before));
      let value = self.read_field(b, v, field)?;
      let value = self.written(b, value)?;
      text = b.emit(Kind::Str, Op::Concat(text, value));
    }
    let end = Self::word(b, if positional { ")" } else { " }" });
    Ok(b.emit(Kind::Str, Op::Concat(text, end)))
  }

  /// Whether the struct of shape `id` is the prelude's `Set`, which keeps its elements as
  /// the keys of the map in its one field, `__elements`.
  pub(super) fn is_set(&self, id: usize) -> bool {
    let shape = self.generator.shape(id);
    shape.name.as_deref().map(tycheck::own_name) == Some("Set")
      && matches!(shape.fields.as_slice(), [(field, _)] if field == "__elements")
  }

  /// The elements of `set`, the prelude's `Set`, each written by `write`, between `open`
  /// and `close` (as `parts` are) with `between` between each two.
  pub(super) fn set_elements(
    &mut self,
    b: &mut FunctionBuilder,
    set: Var,
    (open, between, close): (&str, &str, &str),
    write: impl Fn(&mut Self, &mut FunctionBuilder, Var) -> Result<Var, String>,
  ) -> Result<Var, String> {
    let map = self.read_field(b, set, "__elements")?;
    let none = format!("{}{}", open, close);
    if self.generator.map_parts(b.kind(map)).is_none() {
      return Ok(Self::word(b, &none));
    }
    let entries = self.map_entries(b, map);
    let Kind::Array(arr) = b.kind(entries) else {
      return Err("LLVM backend: a map's entries aren't an array".to_string());
    };
    let Some(elem) = self.generator.array_elem(arr) else {
      return Ok(Self::word(b, &none));
    };
    let start = Self::word(b, open);
    let text = Self::each(b, entries, start, |b, i, text| {
      let zero = b.emit(Kind::Int, Op::Int(0));
      let first = b.emit(Kind::Bool, Op::IntEq(i, zero));
      let comma = Self::either(b, first, |b| Self::word(b, ""), |b| Self::word(b, between));
      let text = b.emit(Kind::Str, Op::Concat(text, comma));
      let entry = b.emit(elem, Op::ArrayGet(entries, i));
      let key = self.read_field(b, entry, "key")?;
      let written = write(self, b, key)?;
      Ok(b.emit(Kind::Str, Op::Concat(text, written)))
    })?;
    let end = Self::word(b, close);
    Ok(b.emit(Kind::Str, Op::Concat(text, end)))
  }

  /// `(a, b)`, or `(a,)`: a tuple of `n` elements.
  fn write_tuple(&mut self, b: &mut FunctionBuilder, v: Var, n: usize) -> Result<Var, String> {
    let mut text = Self::word(b, "(");
    for i in 0..n {
      if i > 0 {
        let comma = Self::word(b, ", ");
        text = b.emit(Kind::Str, Op::Concat(text, comma));
      }
      let value = self.read_field(b, v, &i.to_string())?;
      let value = self.written(b, value)?;
      text = b.emit(Kind::Str, Op::Concat(text, value));
    }
    let end = Self::word(b, if n == 1 { ",)" } else { ")" });
    Ok(b.emit(Kind::Str, Op::Concat(text, end)))
  }

  /// `[a, b]`, `item` writing the one at an index of `xs`.
  fn write_list(
    &mut self,
    b: &mut FunctionBuilder,
    xs: Var,
    item: impl FnOnce(&mut Self, &mut FunctionBuilder, Var) -> Result<Var, String>,
  ) -> Result<Var, String> {
    let open = Self::word(b, "[");
    let text = Self::each(b, xs, open, |b, i, text| {
      let zero = b.emit(Kind::Int, Op::Int(0));
      let first = b.emit(Kind::Bool, Op::IntEq(i, zero));
      let comma = Self::either(b, first, |b| Self::word(b, ""), |b| Self::word(b, ", "));
      let text = b.emit(Kind::Str, Op::Concat(text, comma));
      let written = item(self, b, i)?;
      Ok(b.emit(Kind::Str, Op::Concat(text, written)))
    })?;
    let close = Self::word(b, "]");
    Ok(b.emit(Kind::Str, Op::Concat(text, close)))
  }

  /// `text`, then each number of the vector `v`, or answer if it's a mask, as `write` has it, with `between` between each two.
  pub(super) fn each_of_vector(
    &mut self,
    b: &mut FunctionBuilder,
    v: Var,
    text: Var,
    between: &str,
    write: impl Fn(&mut Self, &mut FunctionBuilder, Var) -> Result<Var, String>,
  ) -> Result<Var, String> {
    let (one, count) = match b.kind(v) {
      Kind::Vector(num, count) => (Kind::number(num), count),
      Kind::Mask(count) => (Kind::Bool, count),
      other => return Err(format!("LLVM backend: {} isn't a vector", other)),
    };
    let count = b.emit(Kind::Int, Op::Int(count.into()));
    Self::each_below(b, count, text, |b, i, text| {
      let zero = b.emit(Kind::Int, Op::Int(0));
      let first = b.emit(Kind::Bool, Op::IntEq(i, zero));
      let comma = Self::either(b, first, |b| Self::word(b, ""), |b| Self::word(b, between));
      let text = b.emit(Kind::Str, Op::Concat(text, comma));
      let x = b.emit(one, Op::Vector(VectorOp::At, vec![v, i]));
      let written = write(self, b, x)?;
      Ok(b.emit(Kind::Str, Op::Concat(text, written)))
    })
  }

  /// A loop over the positions of `xs`, an array or bytes, each adding to `text`.
  pub(super) fn each(
    b: &mut FunctionBuilder,
    xs: Var,
    text: Var,
    add: impl FnOnce(&mut FunctionBuilder, Var, Var) -> Result<Var, String>,
  ) -> Result<Var, String> {
    let len = Self::length_of(b, xs);
    Self::each_below(b, len, text, add)
  }

  /// A loop over the integers from 0 to below `len`, each adding to `text`.
  fn each_below(
    b: &mut FunctionBuilder,
    len: Var,
    text: Var,
    add: impl FnOnce(&mut FunctionBuilder, Var, Var) -> Result<Var, String>,
  ) -> Result<Var, String> {
    let zero = b.emit(Kind::Int, Op::Int(0));
    let (header, body, exit) = (b.block(), b.block(), b.block());
    let i = b.block_param(header, Kind::Int, Some("i"));
    let so_far = b.block_param(header, Kind::Str, None);
    let done = b.block_param(exit, Kind::Str, None);
    b.jump(header, vec![zero, text]);
    b.switch_to(header);
    let more = b.emit(Kind::Bool, Op::IntLt(i, len));
    b.branch(more, (body, vec![]), (exit, vec![so_far]));
    b.switch_to(body);
    let text = add(b, i, so_far)?;
    let one = b.emit(Kind::Int, Op::Int(1));
    let next = b.emit(Kind::Int, Op::IntAdd(i, one));
    b.jump(header, vec![next, text]);
    b.switch_to(exit);
    Ok(done)
  }

  /// A string in quotes, with what a literal has to escape escaped.
  fn write_string(&self, b: &mut FunctionBuilder, v: Var) -> Var {
    let strings = Kind::Array(self.generator.intern_array(Some(Kind::Str)));
    let mut text = v;
    for (from, to) in [
      ("\\", "\\\\"),
      ("\"", "\\\""),
      ("\n", "\\n"),
      ("\t", "\\t"),
      ("\r", "\\r"),
      ("${", "\\${"),
    ] {
      let from = Self::word(b, from);
      let pieces = b.emit(
        strings,
        Op::StrMethod {
          method: StrMethod::Split,
          args: vec![text, from],
        },
      );
      let to = Self::word(b, to);
      text = b.emit(
        Kind::Str,
        Op::StrMethod {
          method: StrMethod::Join,
          args: vec![pieces, to],
        },
      );
    }
    let open = Self::word(b, "\"");
    let text = b.emit(Kind::Str, Op::Concat(open, text));
    let close = Self::word(b, "\"");
    b.emit(Kind::Str, Op::Concat(text, close))
  }

  /// Bytes as `b"GET\r\n\x00"`.
  fn write_bytes(&mut self, b: &mut FunctionBuilder, v: Var) -> Var {
    let open = Self::word(b, "b\"");
    let text = Self::each(b, v, open, |b, i, text| {
      let byte = b.emit(Kind::Num(tycheck::typed_hir::NumTy::U8), Op::ByteAt(v, i));
      let byte = b.emit(Kind::Number, Op::Convert(byte));
      let at = b.emit(Kind::Number, Op::IntToNumber(i));
      let written = Self::write_byte(b, v, at, byte);
      Ok(b.emit(Kind::Str, Op::Concat(text, written)))
    })
    .expect("writing a byte doesn't fail");
    let close = Self::word(b, "\"");
    b.emit(Kind::Str, Op::Concat(text, close))
  }

  fn write_byte(b: &mut FunctionBuilder, all: Var, at: Var, byte: Var) -> Var {
    let mut escapes = [
      (b'\n', "\\n"),
      (b'\t', "\\t"),
      (b'\r', "\\r"),
      (b'"', "\\\""),
      (b'\\', "\\\\"),
      (b'$', "\\$"),
    ]
    .into_iter();
    let compare = |b: &mut FunctionBuilder, op: CmpOp, with: f64| {
      let n = b.emit(Kind::Number, Op::Number(with));
      b.emit(Kind::Bool, Op::Compare(op, byte, n))
    };
    // Each escape in turn, then whether it's printable.
    fn rest(
      b: &mut FunctionBuilder,
      escapes: &mut dyn Iterator<Item = (u8, &'static str)>,
      compare: &dyn Fn(&mut FunctionBuilder, CmpOp, f64) -> Var,
      otherwise: &dyn Fn(&mut FunctionBuilder) -> Var,
    ) -> Var {
      let Some((code, text)) = escapes.next() else {
        return otherwise(b);
      };
      let is = compare(b, CmpOp::Eq, code as f64);
      Lowerer::either(
        b,
        is,
        |b| Lowerer::word(b, text),
        |b| rest(b, escapes, compare, otherwise),
      )
    }
    let hex = |b: &mut FunctionBuilder| {
      let one = b.emit(Kind::Number, Op::Number(1.0));
      let next = b.emit(Kind::Number, Op::Arith(super::super::ArithOp::Add, at, one));
      let piece = b.emit(
        Kind::Bytes,
        Op::BytesMethod {
          method: BytesMethod::Slice,
          args: vec![all, at, next],
        },
      );
      let digits = b.emit(
        Kind::Str,
        Op::BytesMethod {
          method: BytesMethod::ToHex,
          args: vec![piece],
        },
      );
      let x = Lowerer::word(b, "\\x");
      b.emit(Kind::Str, Op::Concat(x, digits))
    };
    let plain = |b: &mut FunctionBuilder| {
      let low = compare(b, CmpOp::Lt, 0x20 as f64);
      Lowerer::either(b, low, hex, |b| {
        let high = compare(b, CmpOp::Gt, 0x7e as f64);
        Lowerer::either(b, high, hex, |b| {
          b.emit(
            Kind::Str,
            Op::StrMethod {
              method: StrMethod::FromCode,
              args: vec![byte],
            },
          )
        })
      })
    };
    rest(b, &mut escapes, &compare, &plain)
  }
}
