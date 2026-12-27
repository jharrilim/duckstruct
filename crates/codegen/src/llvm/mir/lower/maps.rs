//! Lowering maps: literals, `m[key]`, their methods, and the kinds of what they hold.
//!
//! `[:]` has a kind of its own, with no kinds of keys and values, until something is put in
//! it. Most often the checker says what will be. Where it can't (a loop's accumulator, in a
//! function whose parameters' types aren't known), the loop is lowered to find out, and then
//! again starting from a map of the kind its body builds ([`Lowerer::starting_again`]).

use tycheck::typed_db::TypedDatabaseIdx;
use tycheck::typed_hir::Ty;
use tycheck::MAP_IMPL_KEY;

use super::super::{CmpOp, FunctionBuilder, Kind, MapOp, Op, Terminator, Var};
use super::{Lowerer, Scope};
use crate::llvm::bytes_methods::BytesMethod;
use crate::llvm::Shape;

/// The type key of impls for every map.
pub(super) const MAP_IMPLS: &str = MAP_IMPL_KEY;

impl Lowerer<'_, '_> {
  /// `[key: value, ...]`, of the kind its type `ty` says, or the one its entries make.
  pub(super) fn make_map(
    &mut self,
    b: &mut FunctionBuilder,
    entries: &[(TypedDatabaseIdx, TypedDatabaseIdx)],
    ty: &Ty,
    scope: &Scope,
  ) -> Result<Var, String> {
    let mut vars = Vec::with_capacity(entries.len());
    for (key, value) in entries {
      vars.push((self.expr(b, key, scope)?, self.expr(b, value, scope)?));
    }
    let never = |v: &Var| self.nevers.contains(v);
    if let Some(v) = vars.iter().flat_map(|(k, v)| [*k, *v]).find(never) {
      return Ok(v);
    }
    let (key_exprs, value_exprs): (Vec<_>, Vec<_>) = entries.iter().copied().unzip();
    let (keys, values): (Vec<_>, Vec<_>) = vars.into_iter().unzip();
    let keys = self.settle_together(b, &key_exprs, keys);
    let values = self.settle_together(b, &value_exprs, values);
    let vars: Vec<_> = keys.into_iter().zip(values).collect();
    let parts = vars
      .iter()
      .map(|(k, v)| (b.kind(*k), b.kind(*v)))
      .reduce(|(k, v), (k2, v2)| (self.widened(k, k2), self.widened(v, v2)));
    let kind = match self.generator.kind_from_ty(ty) {
      Some(kind) if self.fits(self.generator.map_kind(parts), kind) => kind,
      _ => self.generator.map_kind(parts),
    };
    let mut map = b.emit(kind, Op::Zero);
    for (key, value) in vars {
      map = self.map_set(b, map, key, value, kind)?;
    }
    Ok(map)
  }

  /// `map` with `value` at `key`, as a map of `kind`, which all three go into.
  fn map_set(
    &mut self,
    b: &mut FunctionBuilder,
    map: Var,
    key: Var,
    value: Var,
    kind: Kind,
  ) -> Result<Var, String> {
    let Some((key_kind, value_kind)) = self.generator.map_parts(kind) else {
      return Err("LLVM backend: setting a key of a map without kinds".to_string());
    };
    let map = match b.kind(map) == kind {
      true => map,
      // (What it let go of can't be converted: what it had before is, and then replaced.)
      false => {
        let whole = b.whole(map);
        self.coerce(b, whole, kind)?
      }
    };
    let key = self.coerce(b, key, key_kind)?;
    let value = self.coerce(b, value, value_kind)?;
    Ok(b.emit(kind, Op::Map(MapOp::Set, vec![map, key, value])))
  }

  /// `map[key]`: the value there, or else the program stops with why.
  pub(super) fn map_at(
    &mut self,
    b: &mut FunctionBuilder,
    map: Var,
    key: Var,
    ty: &Ty,
  ) -> Result<Var, String> {
    for v in [map, key] {
      if self.nevers.contains(&v) {
        return Ok(v);
      }
    }
    let at = self.find_key(b, map, key)?;
    let has = self.is_found(b, at);
    let (found, missing) = (b.block(), b.block());
    b.branch(has, (found, vec![]), (missing, vec![]));
    b.switch_to(missing);
    let text = self.key_text(b, key, false)?;
    let why = b.emit(Kind::Str, Op::Str("the map has no key ".to_string()));
    let message = b.emit(Kind::Str, Op::Concat(why, text));
    b.fail(message);
    b.switch_to(found);
    match self.generator.map_parts(b.kind(map)) {
      Some((_, value)) => {
        let got = b.emit(value, Op::Map(MapOp::ValueAt, vec![map, at]));
        self.narrow_to_ty(b, got, ty)
      }
      // `[:]` has no keys, so nothing gets here.
      None => {
        b.terminate(Terminator::Abort);
        Ok(self.never_value(b))
      }
    }
  }

  /// Where `key` is in `map`, an integer, or -1.
  fn find_key(&mut self, b: &mut FunctionBuilder, map: Var, key: Var) -> Result<Var, String> {
    let kind = b.kind(key);
    match self.generator.map_parts(b.kind(map)) {
      Some((want, _)) if self.fits(kind, want) => {
        let key = self.coerce(b, key, want)?;
        Ok(b.emit(Kind::Int, Op::Map(MapOp::Find, vec![map, key])))
      }
      // Of a wider type than the map's keys: there only if it's of one of theirs.
      Some(_) if matches!(kind, Kind::Union(_)) => {
        self.switch_on_union(b, key, |this, b, member, _| this.find_key(b, map, member))
      }
      _ => Ok(b.emit(Kind::Int, Op::Int(-1))),
    }
  }

  /// Whether `at`, which `find_key` gave, is a place.
  fn is_found(&mut self, b: &mut FunctionBuilder, at: Var) -> Var {
    let zero = b.emit(Kind::Int, Op::Int(0));
    let missing = b.emit(Kind::Bool, Op::IntLt(at, zero));
    b.emit(Kind::Bool, Op::Not(missing))
  }

  /// A key as text, for saying there's no such one. `within`: in a struct, where a string is
  /// in quotes.
  fn key_text(&mut self, b: &mut FunctionBuilder, key: Var, within: bool) -> Result<Var, String> {
    Ok(match b.kind(key) {
      Kind::Str if within => {
        let quote = b.emit(Kind::Str, Op::Str("\"".to_string()));
        let opened = b.emit(Kind::Str, Op::Concat(quote, key));
        b.emit(Kind::Str, Op::Concat(opened, quote))
      }
      Kind::Str => key,
      Kind::Boxed(id) => {
        let inner = b.emit(self.generator.box_inner(id), Op::Unbox(key));
        self.key_text(b, inner, within)?
      }
      // One in another, which may go on without end.
      Kind::Object(shape) if within && !self.generator.shape(shape).fields.is_empty() => {
        let name = self.generator.shape(shape).name.unwrap_or_default();
        let text = format!("{} {{ ... }}", tycheck::own_name(&name));
        b.emit(Kind::Str, Op::Str(text))
      }
      // `Point { x: 1, y: 2 }`, or a name alone.
      Kind::Object(shape) => {
        let shape = self.generator.shape(shape);
        let name = shape
          .name
          .as_deref()
          .map(tycheck::own_name)
          .unwrap_or_default();
        let mut text = b.emit(Kind::Str, Op::Str(name.to_string()));
        let last = shape.fields.len();
        for (i, (field, kind)) in shape.fields.into_iter().enumerate() {
          let before = if i == 0 { " { " } else { ", " };
          let before = b.emit(Kind::Str, Op::Str(format!("{before}{field}: ")));
          text = b.emit(Kind::Str, Op::Concat(text, before));
          let value = b.emit(kind, Op::Field(key, i));
          let value = self.key_text(b, value, true)?;
          text = b.emit(Kind::Str, Op::Concat(text, value));
          if i + 1 == last {
            let end = b.emit(Kind::Str, Op::Str(" }".to_string()));
            text = b.emit(Kind::Str, Op::Concat(text, end));
          }
        }
        text
      }
      Kind::Number | Kind::Num(_) => Self::number_text(b, key),
      Kind::Bytes => b.emit(
        Kind::Str,
        Op::BytesMethod {
          method: BytesMethod::ToHex,
          args: vec![key],
        },
      ),
      Kind::Bool => {
        let (yes, no, join) = (b.block(), b.block(), b.block());
        let text = b.block_param(join, Kind::Str, None);
        b.branch(key, (yes, vec![]), (no, vec![]));
        for (block, shown) in [(yes, "true"), (no, "false")] {
          b.switch_to(block);
          let shown = b.emit(Kind::Str, Op::Str(shown.to_string()));
          b.jump(join, vec![shown]);
        }
        b.switch_to(join);
        text
      }
      Kind::Union(_) => {
        return self.switch_on_union(b, key, |this, b, member, _| {
          this.key_text(b, member, within)
        })
      }
      other => return Err(format!("LLVM backend: {} can't be a map's key", other)),
    })
  }

  /// A map's built-in `method`. `None` if it isn't one.
  pub(super) fn map_method(
    &mut self,
    b: &mut FunctionBuilder,
    map: Var,
    method: &str,
    args: &[TypedDatabaseIdx],
    ty: &Ty,
    scope: &Scope,
  ) -> Result<Option<Var>, String> {
    if !crate::llvm::builtins::MAP_METHODS.contains(&method) {
      return Ok(None);
    }
    let mut vars = Vec::with_capacity(args.len());
    for a in args {
      let v = self.expr(b, a, scope)?;
      if self.nevers.contains(&v) {
        return Ok(Some(v));
      }
      vars.push(v);
    }
    let kind = b.kind(map);
    let parts = self.generator.map_parts(kind);
    Ok(Some(match (method, &vars[..]) {
      ("length", []) => {
        let len = b.emit(Kind::Int, Op::Map(MapOp::Len, vec![map]));
        Self::int_as_i32(b, len)
      }
      ("has", [key]) => {
        let at = self.find_key(b, map, *key)?;
        self.is_found(b, at)
      }
      ("get_or", [key, other]) => self.map_get_or(b, map, *key, *other, ty)?,
      ("set", [key, value]) => {
        let given = self
          .generator
          .map_kind(Some((b.kind(*key), b.kind(*value))));
        // The map's own kind when they go in it; or the one its type says, or else one that
        // takes both.
        let kind = match self.generator.kind_from_ty(ty) {
          _ if parts.is_some() && self.fits(given, kind) => kind,
          Some(said) if self.fits(given, said) && self.fits(kind, said) => said,
          _ => self.widened(kind, given),
        };
        self.map_set(b, map, *key, *value, kind)?
      }
      ("remove" | "__emptied", [key]) => {
        let op = if method == "remove" {
          MapOp::Remove
        } else {
          MapOp::Emptied
        };
        let without = match parts {
          Some((want, _)) if self.fits(b.kind(*key), want) => {
            let key = self.coerce(b, *key, want)?;
            b.emit(kind, Op::Map(op, vec![map, key]))
          }
          // A key of a wider type: one of the map's own, or not there.
          Some(_) if matches!(b.kind(*key), Kind::Union(_)) => {
            self.switch_on_union(b, *key, |this, b, member, _| {
              let parts = this.generator.map_parts(b.kind(map));
              match parts {
                Some((want, _)) if this.fits(b.kind(member), want) => {
                  let key = this.coerce(b, member, want)?;
                  Ok(b.emit(kind, Op::Map(op, vec![map, key])))
                }
                _ => Ok(map),
              }
            })?
          }
          _ => map,
        };
        if method == "__emptied" {
          b.note_emptied(without, map);
        }
        without
      }
      ("keys", []) => self.map_list(b, map, MapOp::Keys),
      ("values", []) => self.map_list(b, map, MapOp::Values),
      ("entries", []) => self.map_list(b, map, MapOp::Entries),
      _ => return Ok(None),
    }))
  }

  fn map_get_or(
    &mut self,
    b: &mut FunctionBuilder,
    map: Var,
    key: Var,
    other: Var,
    ty: &Ty,
  ) -> Result<Var, String> {
    let said = self.generator.kind_from_ty(ty);
    let Some((_, value)) = self.generator.map_parts(b.kind(map)) else {
      return match said {
        Some(kind) if self.fits(b.kind(other), kind) => self.coerce(b, other, kind),
        _ => Ok(other),
      };
    };
    let given = b.kind(other);
    let kind = match said {
      _ if self.fits(given, value) => value,
      Some(kind) if self.fits(given, kind) && self.fits(value, kind) => kind,
      _ => self.widened(value, given),
    };
    let at = self.find_key(b, map, key)?;
    let has = self.is_found(b, at);
    let (found, missing, join) = (b.block(), b.block(), b.block());
    let result = b.block_param(join, kind, None);
    b.branch(has, (found, vec![]), (missing, vec![]));
    b.switch_to(found);
    let got = b.emit(value, Op::Map(MapOp::ValueAt, vec![map, at]));
    let got = self.coerce(b, got, kind)?;
    b.jump(join, vec![got]);
    b.switch_to(missing);
    let other = self.coerce(b, other, kind)?;
    b.jump(join, vec![other]);
    b.switch_to(join);
    self.narrow_to_ty(b, result, ty)
  }

  /// The array of `map`'s keys, values or entries, as `op` says.
  fn map_list(&mut self, b: &mut FunctionBuilder, map: Var, op: MapOp) -> Var {
    let Some((key, value)) = self.generator.map_parts(b.kind(map)) else {
      let arr = self.generator.intern_array(None);
      let elems = Vec::new();
      return b.emit(Kind::Array(arr), Op::MakeArray { arr, elems });
    };
    let elem = match op {
      MapOp::Keys => key,
      MapOp::Values => value,
      _ => self.generator.map_entry(key, value),
    };
    let arr = self.generator.intern_array(Some(elem));
    b.emit(Kind::Array(arr), Op::Map(op, vec![map]))
  }

  /// What a loop over `map` goes through.
  pub(super) fn map_entries(&mut self, b: &mut FunctionBuilder, map: Var) -> Var {
    self.map_list(b, map, MapOp::Entries)
  }

  /// `map` as one of `kind`, whose kinds of keys and values its own go into: a new map, with
  /// each converted.
  pub(super) fn convert_map(
    &mut self,
    b: &mut FunctionBuilder,
    map: Var,
    kind: Kind,
  ) -> Result<Var, String> {
    let empty = b.emit(kind, Op::Zero);
    let Some((key_kind, value_kind)) = self.generator.map_parts(b.kind(map)) else {
      return Ok(empty);
    };
    let entries = self.map_entries(b, map);
    let len = b.emit(Kind::Int, Op::ArrayLen(entries));
    let zero = b.emit(Kind::Int, Op::Int(0));
    let (header, body, exit) = (b.block(), b.block(), b.block());
    let i = b.block_param(header, Kind::Int, Some("i"));
    let acc = b.block_param(header, kind, None);
    let done = b.block_param(exit, kind, None);
    b.jump(header, vec![zero, empty]);
    b.switch_to(header);
    let more = b.emit(Kind::Bool, Op::IntLt(i, len));
    b.branch(more, (body, vec![]), (exit, vec![acc]));
    b.switch_to(body);
    let entry_kind = self.generator.map_entry(key_kind, value_kind);
    let entry = b.emit(entry_kind, Op::ArrayGet(entries, i));
    let key = b.emit(key_kind, Op::Field(entry, 0));
    let value = b.emit(value_kind, Op::Field(entry, 1));
    let next = self.map_set(b, acc, key, value, kind)?;
    let one = b.emit(Kind::Int, Op::Int(1));
    let i_next = b.emit(Kind::Int, Op::IntAdd(i, one));
    b.jump(header, vec![i_next, next]);
    b.switch_to(exit);
    Ok(done)
  }

  /// Array `xs` of `have`s as one of kind `want`, each element converted.
  pub(super) fn convert_array(
    &mut self,
    b: &mut FunctionBuilder,
    xs: Var,
    have: Kind,
    want: usize,
  ) -> Result<Var, String> {
    let kind = Kind::Array(want);
    let Some(elem) = self.generator.array_elem(want) else {
      return Err("LLVM backend: converting into an array without elements".to_string());
    };
    let empty = b.emit(kind, Op::Zero);
    let len = b.emit(Kind::Int, Op::ArrayLen(xs));
    let zero = b.emit(Kind::Int, Op::Int(0));
    let (header, body, exit) = (b.block(), b.block(), b.block());
    let i = b.block_param(header, Kind::Int, Some("i"));
    let acc = b.block_param(header, kind, None);
    let done = b.block_param(exit, kind, None);
    b.jump(header, vec![zero, empty]);
    b.switch_to(header);
    let more = b.emit(Kind::Bool, Op::IntLt(i, len));
    b.branch(more, (body, vec![]), (exit, vec![acc]));
    b.switch_to(body);
    let x = b.emit(have, Op::ArrayGet(xs, i));
    let x = self.coerce(b, x, elem)?;
    let next = b.emit(kind, Op::ArrayPush(acc, x));
    let one = b.emit(Kind::Int, Op::Int(1));
    let i_next = b.emit(Kind::Int, Op::IntAdd(i, one));
    b.jump(header, vec![i_next, next]);
    b.switch_to(exit);
    Ok(done)
  }

  /// `==` or `!=` on two maps, or two arrays, of different kinds: as those of a kind both go
  /// into.
  pub(super) fn widened_compared(
    &mut self,
    b: &mut FunctionBuilder,
    cmp: CmpOp,
    l: Var,
    r: Var,
  ) -> Result<Var, String> {
    let kind = self.widened(b.kind(l), b.kind(r));
    let (l, r) = (self.coerce(b, l, kind)?, self.coerce(b, r, kind)?);
    let equal = b.emit(Kind::Bool, Op::Equal(l, r));
    Ok(match cmp {
      CmpOp::Ne => b.emit(Kind::Bool, Op::Not(equal)),
      _ => equal,
    })
  }

  /// Whether a value of kind `from` goes into `to` with nothing lost: [`Lowerer::can_coerce`],
  /// but for an array, which that says goes into any other.
  pub(super) fn fits(&self, from: Kind, to: Kind) -> bool {
    match (from, to) {
      _ if from == to => true,
      (Kind::Array(have), Kind::Array(want)) => match (
        self.generator.array_elem(have),
        self.generator.array_elem(want),
      ) {
        (None, _) => true,
        (Some(have), Some(want)) => self.fits(have, want),
        (Some(_), None) => false,
      },
      (Kind::Map(_), Kind::Map(_)) => {
        match (self.generator.map_parts(from), self.generator.map_parts(to)) {
          (None, _) => true,
          (Some((k, v)), Some((wk, wv))) => self.fits(k, wk) && self.fits(v, wv),
          (Some(_), None) => false,
        }
      }
      _ => self.can_coerce(from, to),
    }
  }

  /// The kind that values of both go into: the wider, part by part, or else a union.
  pub(super) fn widened(&self, a: Kind, b: Kind) -> Kind {
    let in_union = matches!(a, Kind::Union(_)) || matches!(b, Kind::Union(_));
    if in_union && (self.holds_open_map(a) || self.holds_open_map(b)) {
      return self.widened_members(a, b);
    }
    if self.fits(b, a) {
      return a;
    }
    if self.fits(a, b) {
      return b;
    }
    match (a, b) {
      (Kind::Map(_), Kind::Map(_)) => {
        match (self.generator.map_parts(a), self.generator.map_parts(b)) {
          (Some((k, v)), Some((k2, v2))) => {
            let parts = (self.widened(k, k2), self.widened(v, v2));
            self.generator.map_kind(Some(parts))
          }
          (None, _) => b,
          (_, None) => a,
        }
      }
      (Kind::Array(x), Kind::Array(y)) => {
        match (self.generator.array_elem(x), self.generator.array_elem(y)) {
          (Some(x), Some(y)) => {
            let elem = self.widened(x, y);
            Kind::Array(self.generator.intern_array(Some(elem)))
          }
          (None, _) => b,
          (_, None) => a,
        }
      }
      (Kind::Object(x), Kind::Object(y)) => {
        let (x, y) = (self.generator.shape(x), self.generator.shape(y));
        let names = |s: &Shape| -> Vec<String> { s.fields.iter().map(|f| f.0.clone()).collect() };
        if x.name != y.name || names(&x) != names(&y) {
          return self.generator.join_or_union(a, b);
        }
        let fields = x.fields.into_iter().zip(y.fields);
        let shape = Shape {
          name: x.name,
          fields: fields
            .map(|((name, k), (_, k2))| (name, self.widened(k, k2)))
            .collect(),
        };
        Kind::Object(self.generator.intern_shape(shape))
      }
      _ => self.generator.join_or_union(a, b),
    }
  }

  /// [`Lowerer::widened`] of two kinds, one at least a union: of their members, with those of
  /// one struct made one where a `[:]` in it is all they differ by.
  fn widened_members(&self, a: Kind, b: Kind) -> Kind {
    let mut members: Vec<Kind> = Vec::new();
    for kind in [a, b].iter().flat_map(|k| self.generator.members(*k)) {
      let one = members.iter_mut().find_map(|m| {
        let wider = self.widened(*m, kind);
        (!matches!(wider, Kind::Union(_))).then_some((m, wider))
      });
      match one {
        Some((member, wider)) => *member = wider,
        None => members.push(kind),
      }
    }
    match members[..] {
      [one] => one,
      _ => Kind::Union(self.generator.intern_union(members)),
    }
  }

  /// Whether a value of `kind` is a map not known to hold anything, or has one in it (or an
  /// array, in a map).
  pub(super) fn holds_open_map(&self, kind: Kind) -> bool {
    let open_array =
      |k: Kind| matches!(k, Kind::Array(id) if self.generator.array_elem(id).is_none());
    match kind {
      Kind::Map(_) => match self.generator.map_parts(kind) {
        None => true,
        Some((_, value)) => open_array(value) || self.holds_open_map(value),
      },
      Kind::Array(id) => self
        .generator
        .array_elem(id)
        .is_some_and(|k| self.holds_open_map(k)),
      Kind::Object(id) => self
        .generator
        .shape(id)
        .fields
        .iter()
        .any(|(_, k)| self.holds_open_map(*k)),
      Kind::Union(_) => self
        .generator
        .members(kind)
        .into_iter()
        .any(|k| self.holds_open_map(k)),
      _ => false,
    }
  }

  /// The kind a loop's accumulator of kind `acc` should have had, when it holds a `[:]` that
  /// its body, giving `given`, fills.
  pub(super) fn filled_map(&self, acc: Kind, given: Kind) -> Option<Kind> {
    if !self.holds_open_map(acc) || self.fits(given, acc) {
      return None;
    }
    let wider = self.widened(acc, given);
    (wider != acc && self.fits(acc, wider)).then_some(wider)
  }

  /// Lowers a loop with `lower`, and again from where it began with the kind it says its
  /// accumulator should start with, until it gives the loop's value. A loop may only start
  /// again where there are maps, or where it says it `may` (one starting from `[]`, or from an
  /// array or a map its body adds something else to).
  pub(super) fn starting_again(
    &mut self,
    b: &mut FunctionBuilder,
    may: bool,
    mut lower: impl FnMut(
      &mut Self,
      &mut FunctionBuilder,
      Option<Kind>,
    ) -> Result<Result<Var, Kind>, String>,
  ) -> Result<Var, String> {
    let again = "LLVM backend: a loop's map holds something else each time round".to_string();
    // Only a map, or an array the body fills with something else, makes one start again.
    if !self.has_maps && !may {
      return lower(self, b, None)?.map_err(|_| again);
    }
    let (began, nevers) = (b.clone(), self.nevers.clone());
    let (provisional, returns) = (self.provisional.clone(), self.early_returns.clone());
    let mut start = None;
    for _ in 0..8 {
      match lower(self, b, start)? {
        Ok(v) => return Ok(v),
        Err(kind) => start = Some(kind),
      }
      // Its variables and blocks are numbered from there again.
      *b = began.clone();
      self.nevers = nevers.clone();
      self.provisional = provisional.clone();
      self.early_returns = returns.clone();
    }
    Err(again)
  }
}
