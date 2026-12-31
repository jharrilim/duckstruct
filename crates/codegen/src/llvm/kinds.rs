//! What values are at the LLVM level (`Kind`), the layouts of objects and function
//! values, and the generator's registries of them.

use inkwell::context::Context;
use inkwell::types::BasicTypeEnum;
use inkwell::AddressSpace;
use tycheck::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{ArrayTy, FunctionDef, NumTy, Ty, TypedExpr},
  vectors::{mask_of, vector_of},
};

use super::array;
use super::HashMap;
use super::LlvmGenerator;

/// How many boxes of one struct are worked out inside each other: each is a type of its own,
/// and a type written out nests no deeper in practice.
const MAX_BOXES_INSIDE: usize = 8;

/// What a value is at the LLVM level. User functions get one LLVM function per combination
/// of argument kinds (`f_greet__s` for a string argument); all-number versions keep the
/// plain name (`f_greet`). In names, a kind is its code (`LlvmGenerator::code`).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) enum Kind {
  /// An `f64`, which is also what `number` (any number) is.
  Number,
  /// A number of another type: an integer type (an LLVM integer of its width, signed or
  /// not by how it's used), or an `f32`. Never `F64`, `Any` or a flexible type.
  Num(NumTy),
  Bool,
  Str,
  /// Bytes: a pointer into a counted block laid out as a string's is (a header, then the
  /// bytes and a NUL no one reads), so `+`, `dup` and `drop` are the string ones. Its
  /// length is the header's, as bytes may hold a 0.
  Bytes,
  /// An object or struct instance: index into the generator's shape registry.
  Object(usize),
  /// A function value: index into the generator's function-shape registry, which says
  /// which definition it is and what it captured.
  Func(usize),
  /// An array: index into the generator's array registry, which records the element kind.
  Array(usize),
  /// A map: a pointer to a counted block (see `map.c`), null for `[:]`. Index into the
  /// generator's map registry, which records the kinds of its keys and values.
  Map(usize),
  /// A machine integer (`i64`) for array lengths, loop counters and indices in MIR. Never
  /// a language value: `.length()` and a loop's index are converted to numbers.
  Int,
  /// A value that is one of several kinds, decided at runtime (choosing between two
  /// functions with `if`/`else`, say): index into the generator's union registry, which
  /// lists the member kinds. At runtime it's a tag saying which member, then a slot for
  /// each member.
  Union(usize),
  /// A task: a pointer to a counted block holding whether it's done, the tasks waiting on
  /// it, and its result (see `tasks`). Index into the generator's task registry, which
  /// records the result's kind.
  Task(usize),
  /// An instance of a struct that holds itself (`List::Cons { tail: List }`), whose values
  /// nest to a depth known only when the program runs: a pointer to a counted block
  /// holding the struct's value. Index into the generator's box registry, which records
  /// that value's kind (an object).
  Boxed(usize),
  /// A channel: a pointer to a counted block (see `channel.c`) holding what's been sent and
  /// not yet taken. Index into the generator's channel registry, which records the kind of
  /// what it carries, `None` for one made where that isn't said (`channel()`'s own), which
  /// is the same pointer once it is.
  Channel(usize),
  /// One of `simd`'s vectors: so many numbers of a type, which is never a flexible one (see `vectors`).
  Vector(NumTy, u32),
  /// What comparing two of those gives: so many answers. It's an integer with a bit for each, the first the lowest, so
  /// that functions for any processor are given one alike (LLVM's own `<8 x i1>` goes in other registers on some).
  Mask(u32),
}

/// LLVM's integer type of `bits` bits (8, 16, 32 or 64).
pub(crate) fn int_type(context: &Context, bits: u32) -> inkwell::types::IntType<'_> {
  match bits {
    8 => context.i8_type(),
    16 => context.i16_type(),
    32 => context.i32_type(),
    _ => context.i64_type(),
  }
}

impl Kind {
  /// The kind a number of type `t` is (a flexible one as it settles without a value).
  pub(crate) fn number(t: NumTy) -> Kind {
    match t.concrete() {
      NumTy::F64 => Kind::Number,
      t => Kind::Num(t),
    }
  }

  /// The number type a number's kind holds; `None` for any other kind.
  pub(crate) fn num_ty(self) -> Option<NumTy> {
    match self {
      Kind::Number => Some(NumTy::F64),
      Kind::Num(t) => Some(t),
      _ => None,
    }
  }

  pub(crate) fn is_number(self) -> bool {
    self.num_ty().is_some()
  }

  /// An integer type's kind.
  pub(crate) fn is_integer(self) -> bool {
    matches!(self, Kind::Num(t) if t.is_int())
  }
}

/// The name of a tuple's shape, whose fields are its elements, named `0`, `1`, ...: no
/// struct can have it.
pub(crate) const TUPLE: &str = "()";

/// The order of an object's fields: by name, and a tuple's by position (`2` before `10`).
pub(crate) fn field_order(a: &str, b: &str) -> std::cmp::Ordering {
  match (a.parse::<usize>(), b.parse::<usize>()) {
    (Ok(a), Ok(b)) => a.cmp(&b),
    _ => a.cmp(b),
  }
}

/// The layout of an object: its fields sorted by name (so `{ a, b }` and `{ b, a }` share
/// one layout), plus the struct name for `Name { }` instances. Lowered to an LLVM
/// struct with the fields in this order.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(crate) struct Shape {
  pub(crate) name: Option<String>,
  pub(crate) fields: Vec<(String, Kind)>,
}

/// A function value's identity: the definition it runs (`def`, a `TypedExpr::FunctionDef`),
/// its name if it has one, and the variables it captured, sorted by name. At runtime the
/// value is just an LLVM struct of the captured values; which code to run is known at
/// compile time, so calls through function values are direct calls.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(crate) struct FuncShape {
  pub(crate) def: TypedDatabaseIdx,
  pub(crate) name: Option<String>,
  pub(crate) captures: Vec<(String, Kind)>,
}

/// What tells the struct `name` with these type arguments from it with others.
fn instance_name(name: &str, args: &[Ty]) -> String {
  let args: Vec<Ty> = args.iter().map(Ty::deconst).collect();
  format!("{}{:?}", name, args)
}

impl<'tycheck> LlvmGenerator<'tycheck> {
  /// The id of `shape`, registering it the first time it is seen.
  pub(crate) fn intern_shape(&self, shape: Shape) -> usize {
    if let Some(id) = self.shapes.borrow().get_index_of(&shape) {
      return id;
    }
    let mut description = format!("{:?}", shape.name);
    for (field, kind) in &shape.fields {
      description.push_str(&format!(" {}:{}", field, self.code(*kind)));
    }
    let (id, _) = self.shapes.borrow_mut().insert_full(shape);
    self.name_kind(Kind::Object(id), &description);
    id
  }

  pub(crate) fn shape(&self, id: usize) -> Shape {
    self.shapes.borrow()[id].clone()
  }

  /// The id of `shape`, registering it the first time it is seen. Fails past a generous
  /// limit, which only a function that builds ever-deeper closures of itself reaches.
  pub(crate) fn intern_func(&self, shape: FuncShape) -> Result<usize, String> {
    if let Some(id) = self.func_shapes.borrow().get_index_of(&shape) {
      return Ok(id);
    }
    if self.func_shapes.borrow().len() >= 10_000 {
      return Err(
        "LLVM backend: too many distinct function values (closures nesting without end?)"
          .to_string(),
      );
    }
    // What it runs, by where it's written (see `site_label`).
    let def = match self.tycheck.ty_db.expr(&shape.def) {
      tycheck::typed_hir::TypedExpr::FunctionDef(fd) => self.site_label(fd),
      _ => "?".to_string(),
    };
    let mut description = format!("{} {:?}", def, shape.name);
    for (name, kind) in &shape.captures {
      // A `let` that shadows another has a hidden name numbered across the whole program
      // (`x__ds_local7`): by the name it's written with.
      let written = name.split("__ds_local").next().unwrap_or(name);
      description.push_str(&format!(" {}:{}", written, self.code(*kind)));
    }
    let (id, _) = self.func_shapes.borrow_mut().insert_full(shape);
    self.name_kind(Kind::Func(id), &description);
    Ok(id)
  }

  pub(crate) fn func_shape(&self, id: usize) -> FuncShape {
    self.func_shapes.borrow()[id].clone()
  }

  /// The id of arrays whose elements are `elem` (`None`: no elements, kind unknown).
  pub(crate) fn intern_array(&self, elem: Option<Kind>) -> usize {
    let (id, is_new) = self.arrays.borrow_mut().insert_full(elem);
    if !is_new {
      return id;
    }
    let description = elem.map_or("?".to_string(), |k| self.code(k));
    self.name_kind(Kind::Array(id), &description);
    id
  }

  /// The kind of maps of `key`s to `value`s.
  pub(crate) fn map_kind(&self, parts: Option<(Kind, Kind)>) -> Kind {
    let (id, is_new) = self.maps.borrow_mut().insert_full(parts);
    let kind = Kind::Map(id);
    if !is_new {
      return kind;
    }
    let description = parts.map_or("?".to_string(), |(k, v)| {
      format!("{} {}", self.code(k), self.code(v))
    });
    self.name_kind(kind, &description);
    kind
  }

  /// The kinds of the keys and values of maps of `kind` (`None` for `[:]`).
  pub(crate) fn map_parts(&self, kind: Kind) -> Option<(Kind, Kind)> {
    match kind {
      Kind::Map(id) => self.maps.borrow()[id],
      _ => None,
    }
  }

  /// The kind of a map's entry, `{ key, value }`.
  pub(crate) fn map_entry(&self, key: Kind, value: Kind) -> Kind {
    Kind::Object(self.intern_shape(Shape {
      name: None,
      fields: vec![("key".to_string(), key), ("value".to_string(), value)],
    }))
  }

  pub(crate) fn array_elem(&self, id: usize) -> Option<Kind> {
    self.arrays.borrow()[id]
  }

  /// The id of tasks whose result is `result`.
  pub(crate) fn intern_task(&self, result: Kind) -> usize {
    let (id, is_new) = self.tasks.borrow_mut().insert_full(result);
    if is_new {
      self.name_kind(Kind::Task(id), &self.code(result));
    }
    id
  }

  /// The kind of channels that carry `carries` (`None`: not said yet).
  pub(crate) fn channel_kind(&self, carries: Option<Kind>) -> Kind {
    let (id, is_new) = self.channels.borrow_mut().insert_full(carries);
    let kind = Kind::Channel(id);
    if is_new {
      self.name_kind(kind, &carries.map_or("?".to_string(), |k| self.code(k)));
    }
    kind
  }

  /// What channels of `kind` carry (`None` if that isn't known).
  pub(crate) fn channel_carries(&self, kind: Kind) -> Option<Kind> {
    match kind {
      Kind::Channel(id) => self.channels.borrow()[id],
      _ => None,
    }
  }

  pub(crate) fn task_result(&self, id: usize) -> Kind {
    self.tasks.borrow()[id]
  }

  /// The kind two values joining (if/else branches, loop iterations, a function's
  /// returns) can share: equal kinds, or an empty array of unknown element kind (`[]`)
  /// with any other array, which have the same LLVM type. `None` if they can't join.
  ///
  /// Different functions join into a union of them, chosen at runtime.
  pub(crate) fn join_kinds(&self, a: Kind, b: Kind) -> Option<Kind> {
    match (a, b) {
      _ if a == b => Some(a),
      _ if a.is_number() && b.is_number() => Some(Self::number_of(&[a, b])),
      (Kind::Array(x), Kind::Array(y)) => match (self.array_elem(x), self.array_elem(y)) {
        (None, _) => Some(b),
        (_, None) => Some(a),
        _ => None,
      },
      (Kind::Map(_), Kind::Map(_)) => match (self.map_parts(a), self.map_parts(b)) {
        (None, _) => Some(b),
        (_, None) => Some(a),
        _ => None,
      },
      (Kind::Func(_) | Kind::Union(_), Kind::Func(_) | Kind::Union(_)) => {
        let members: Vec<Kind> = [a, b].iter().flat_map(|k| self.members(*k)).collect();
        Some(Kind::Union(self.intern_union(members)))
      }
      _ => None,
    }
  }

  /// The kind a value of kind `a` or `b` has: their join, or else a union of them (the
  /// elements of `[n, "a"]`, the result of an operation on a union whose members give
  /// different kinds).
  /// Two kinds of map are a map of both's keys and values, as the checker has it.
  pub(crate) fn join_or_union(&self, a: Kind, b: Kind) -> Kind {
    if let (Some((k, v)), Some((k2, v2))) = (self.map_parts(a), self.map_parts(b)) {
      let parts = (self.join_or_union(k, k2), self.join_or_union(v, v2));
      return self.map_kind(Some(parts));
    }
    // Two arrays of different elements are an array of both's (`[[0], ["a"]]`, as the
    // checker has it): the rows share one kind, and are converted to it when they're made.
    if let (Kind::Array(x), Kind::Array(y)) = (a, b) {
      if let (Some(ex), Some(ey)) = (self.array_elem(x), self.array_elem(y)) {
        if ex != ey {
          let elem = self.join_or_union(ex, ey);
          return Kind::Array(self.intern_array(Some(elem)));
        }
      }
    }
    self
      .join_kinds(a, b)
      .unwrap_or_else(|| Kind::Union(self.intern_union(vec![a, b])))
  }

  /// The kind that holds numbers of all these `kinds`: the one of them that has every value of the others
  /// (an `i64`, for an `i32` and an `i64`), or else an f64, as `number` is.
  pub(crate) fn number_of(kinds: &[Kind]) -> Kind {
    let range = |k: &Kind| match k {
      Kind::Num(t) if t.is_int() => Some(t.int_range()),
      _ => None,
    };
    let holds = |all: &Kind, k: &Kind| match (range(all), range(k)) {
      (Some((a, b)), Some((c, d))) => a <= c && d <= b,
      _ => all == k,
    };
    let widest = kinds.iter().find(|all| kinds.iter().all(|k| holds(all, k)));
    widest.copied().unwrap_or(Kind::Number)
  }

  /// `kinds`, its numbers of different types made one that holds them.
  fn one_number(mut kinds: Vec<Kind>) -> Vec<Kind> {
    let numbers = kinds
      .iter()
      .filter(|k| k.is_number())
      .copied()
      .collect::<Vec<_>>();
    if numbers.iter().any(|k| *k != numbers[0]) {
      kinds.retain(|k| !k.is_number());
      kinds.push(Self::number_of(&numbers));
    }
    let mut seen = Vec::new();
    kinds.retain(|k| {
      let new = !seen.contains(k);
      seen.push(*k);
      new
    });
    kinds
  }

  /// The id of the union of `members` (flattening unions among them), registering it the
  /// first time it's seen. Members are kept in a canonical order, so the same set is the
  /// same union.
  pub(crate) fn intern_union(&self, members: Vec<Kind>) -> usize {
    let mut flat: Vec<Kind> = members.into_iter().flat_map(|k| self.members(k)).collect();
    flat.sort_by_cached_key(|k| self.code(*k));
    flat.dedup();
    let mut flat = Self::one_number(flat);
    flat.sort_by_cached_key(|k| self.code(*k));
    if let Some(id) = self.unions.borrow().get_index_of(&flat) {
      return id;
    }
    let description = flat
      .iter()
      .map(|k| self.code(*k))
      .collect::<Vec<_>>()
      .join(" ");
    let (id, _) = self.unions.borrow_mut().insert_full(flat);
    self.name_kind(Kind::Union(id), &description);
    id
  }

  /// The member kinds of a union, in its order; any other kind is its own only member.
  pub(crate) fn members(&self, kind: Kind) -> Vec<Kind> {
    match kind {
      Kind::Union(id) => self.unions.borrow()[id].clone(),
      other => vec![other],
    }
  }

  /// Which of a union's `members` an array or map of kind `from` that isn't one of them goes
  /// in as: the first that holds all it does. `[]` and `[:]`, of nothing, go in any.
  pub(crate) fn holding_member(&self, from: Kind, members: &[Kind]) -> Option<usize> {
    if members.contains(&from) {
      return None;
    }
    members.iter().position(|to| self.holds_all_of(*to, from))
  }

  /// Whether `to` is an array or map that holds everything one of kind `from` does.
  fn holds_all_of(&self, to: Kind, from: Kind) -> bool {
    let holds = |to: Kind, from: Kind| {
      let to = self.members(to);
      self
        .members(from)
        .into_iter()
        .all(|k| to.contains(&k) || to.iter().any(|t| self.holds_all_of(*t, k)))
    };
    match (from, to) {
      (Kind::Array(from), Kind::Array(to)) => match (self.array_elem(from), self.array_elem(to)) {
        (None, _) => true,
        (Some(from), Some(to)) => holds(to, from),
        (Some(_), None) => false,
      },
      (Kind::Map(_), Kind::Map(_)) => match (self.map_parts(from), self.map_parts(to)) {
        (None, _) => true,
        (Some((k, v)), Some((to_k, to_v))) => holds(to_k, k) && holds(to_v, v),
        (Some(_), None) => false,
      },
      _ => false,
    }
  }

  /// The kind for a type the checker has pinned down, if the backend can represent it.
  pub(crate) fn kind_from_ty(&self, ty: &Ty) -> Option<Kind> {
    match ty {
      Ty::Number(t, v) => Some(Kind::number(tycheck::typed_hir::settle(*t, *v))),
      Ty::Boolean(_) => Some(Kind::Bool),
      Ty::String(_) => Some(Kind::Str),
      Ty::Bytes(_) => Some(Kind::Bytes),
      Ty::Object(Some(fields)) => {
        let mut kinds = fields
          .iter()
          .map(|(name, t)| self.kind_from_ty(t).map(|k| (name.clone(), k)))
          .collect::<Option<Vec<_>>>()?;
        kinds.sort_by(|a, b| field_order(&a.0, &b.0));
        Some(Kind::Object(self.intern_shape(Shape {
          name: None,
          fields: kinds,
        })))
      }
      Ty::Param(name) => self.type_params.borrow().get(name.as_str()).copied(),
      // `(A, B)`: an object of the elements, named by their positions.
      Ty::Tuple(elements) => {
        let fields = elements
          .iter()
          .enumerate()
          .map(|(i, t)| self.kind_from_ty(t).map(|k| (i.to_string(), k)))
          .collect::<Option<Vec<_>>>()?;
        Some(Kind::Object(self.intern_shape(Shape {
          name: Some(TUPLE.to_string()),
          fields,
        })))
      }
      // `A | B`: a union of the members' kinds.
      Ty::Union(members) => {
        let kinds = members
          .iter()
          .map(|m| self.kind_from_ty(m))
          .collect::<Option<Vec<_>>>()?;
        let kinds = Self::one_number(kinds);
        if let [only] = kinds[..] {
          return Some(only);
        }
        Some(Kind::Union(self.intern_union(kinds)))
      }
      // `[T]`: an array whose elements have `T`'s kind (any array has no kind).
      Ty::Array(ArrayTy::Of(elem)) => self
        .kind_from_ty(elem)
        .map(|k| Kind::Array(self.intern_array(Some(k)))),
      Ty::Array(ArrayTy::Elements(elems)) => {
        let mut kinds = elems.iter().map(|t| self.kind_from_ty(t));
        let first = match kinds.next() {
          None => return Some(Kind::Array(self.intern_array(None))),
          Some(k) => k?,
        };
        // Elements of different kinds make a union element kind.
        let mut elem = first;
        for k in kinds {
          elem = self.join_or_union(elem, k?);
        }
        Some(Kind::Array(self.intern_array(Some(elem))))
      }
      Ty::Map(key, value) => {
        if let Ty::Never = **key {
          return Some(self.map_kind(None));
        }
        let parts = (self.kind_from_ty(key)?, self.kind_from_ty(value)?);
        Some(self.map_kind(Some(parts)))
      }
      Ty::Task(t) => self
        .kind_from_ty(t)
        .map(|k| Kind::Task(self.intern_task(k))),
      Ty::Channel(t) => Some(match **t {
        Ty::Generic => self.channel_kind(None),
        _ => self.channel_kind(Some(self.kind_from_ty(t)?)),
      }),
      // A struct instance: its declared fields, sorted like an object literal's. A struct
      // that holds itself through an enum (`List::Cons { tail: List }`) has no fixed
      // layout, since its values nest to any depth: unknown here, so values' own kinds
      // decide (each depth is its own kind).
      // A struct that holds itself: boxed, so its values can nest to any depth.
      // The prelude's `Ptr`: an address, whatever it's to, so what it's to can hold it (a
      // C struct with a `Ptr` to its own kind). What it's to unknown, the values' kinds say,
      // as for any unknown type argument.
      Ty::Instance(name, args, _) if name.as_str() == "Ptr" && self.prelude_ptr() => {
        let to = args.first()?;
        // To a C struct: named for it, before its kind is worked out, which may hold this
        // `Ptr` again.
        if let Ty::Instance(to_name, _, _) = to {
          if self.tycheck.hir_db.c_struct(to_name.as_str()).is_some() {
            let kind = self.pointer_named(&format!("struct:{}", to_name));
            if self.pointing.borrow().iter().any(|n| n == to_name.as_str()) {
              return Some(kind);
            }
            self.pointing.borrow_mut().push(to_name.to_string());
            let around = self.resolving.take();
            let inner = self.kind_from_ty(to);
            self.resolving.replace(around);
            self.pointing.borrow_mut().pop();
            if let (Kind::Object(id), Some(inner)) = (kind, inner) {
              self.pointers.borrow_mut().insert(id, Some(inner));
            }
            return inner.map(|_| kind);
          }
        }
        // Its layout is an address alone: what it's to is worked out on its own.
        let around = self.resolving.take();
        let inner = self.kind_from_ty(to);
        self.resolving.replace(around);
        Some(self.pointer_kind(Some(inner?)))
      }
      ty if vector_of(ty).is_some() => vector_of(ty).map(|(num, count)| Kind::Vector(num, count)),
      ty if mask_of(ty).is_some() => mask_of(ty).map(Kind::Mask),
      Ty::Instance(name, args, _) if self.holds_itself(name) => self.box_kind(name, args),
      Ty::Instance(name, args, _) => {
        // (With its arguments: an `Option` in an `Option` is of another type.)
        let this = instance_name(name, args);
        if let Some(kind) = self.instance_kinds.borrow().get(&this) {
          return Some(*kind);
        }
        if self.resolving.borrow().contains(&this) {
          return None;
        }
        self.resolving.borrow_mut().push(this.clone());
        let kind = self.instance_kind(name, args);
        self.resolving.borrow_mut().pop();
        // It's the same wherever it's asked about, unless it has a type parameter of the function
        // being lowered in it, or a box or a `Ptr` that turns out to have no kind.
        let is_settled = self.boxing.borrow().is_empty() && self.pointing.borrow().is_empty();
        if let Some(kind) = kind.filter(|_| is_settled) {
          if !args.iter().any(tycheck::TyCheck::mentions_param) {
            self.instance_kinds.borrow_mut().insert(this, kind);
          }
        }
        kind
      }
      _ => None,
    }
  }

  /// The box for instances of struct `name` with type arguments `args`, registered the
  /// first time it's seen: before its value's kind is worked out, so a field that holds
  /// the struct again is this box. `None` if the value's kind can't be told (an unknown
  /// type argument).
  fn box_kind(&self, name: &str, args: &[Ty]) -> Option<Kind> {
    let key = instance_name(name, args);
    let args: Vec<Ty> = args.iter().map(Ty::deconst).collect();
    let found = self.boxes.borrow().iter().position(|(k, _)| *k == key);
    if let Some(id) = found {
      return match self.boxes.borrow()[id].1 {
        Some(None) => None,
        _ => Some(Kind::Boxed(id)),
      };
    }
    // A struct that holds itself with a bigger argument each time (`next: P<[T]>`) would
    // need a box for each, without end.
    if self.boxing.borrow().iter().filter(|n| *n == name).count() >= MAX_BOXES_INSIDE {
      return None;
    }
    let id = {
      let mut boxes = self.boxes.borrow_mut();
      boxes.push((key.clone(), None));
      boxes.len() - 1
    };
    self.name_kind(Kind::Boxed(id), &key);
    self.boxing.borrow_mut().push(name.to_string());
    // What's around the box doesn't matter in it: an `Option<Nest>`'s `Nest` has an
    // `Option<Nest>` too, which ends at this box.
    let around = self.resolving.take();
    let inner = self.instance_kind(name, &args);
    self.resolving.replace(around);
    self.boxing.borrow_mut().pop();
    self.boxes.borrow_mut()[id].1 = Some(inner);
    inner.map(|_| Kind::Boxed(id))
  }

  /// The kind of a box holding a value of `kind` (a callback's captures, for C to hand
  /// back): one for each kind.
  pub(crate) fn value_box(&self, kind: Kind) -> Kind {
    let key = format!("value:{}", self.code(kind));
    if let Some(id) = self.boxes.borrow().iter().position(|(k, _)| *k == key) {
      return Kind::Boxed(id);
    }
    let id = {
      let mut boxes = self.boxes.borrow_mut();
      boxes.push((key.clone(), Some(Some(kind))));
      boxes.len() - 1
    };
    self.name_kind(Kind::Boxed(id), &key);
    Kind::Boxed(id)
  }

  /// The kind of the value in box `id`: an object.
  pub(crate) fn box_inner(&self, id: usize) -> Kind {
    self.boxes.borrow()[id]
      .1
      .flatten()
      .expect("a box's value has a kind once it's used")
  }

  /// Whether a value of `kind` can be called: a function, or one of several.
  pub(crate) fn is_callable(&self, kind: Kind) -> bool {
    match kind {
      Kind::Union(_) => self.members(kind).into_iter().all(|k| self.is_callable(k)),
      other => matches!(other, Kind::Func(_)),
    }
  }

  /// `kind`, or the object inside it when it's a box: what type tests, patterns and
  /// method calls look at.
  pub(crate) fn seen_through(&self, kind: Kind) -> Kind {
    match kind {
      Kind::Boxed(id) => self.box_inner(id),
      other => other,
    }
  }

  /// Whether struct `name` holds itself through its fields' types.
  pub(crate) fn holds_itself(&self, name: &str) -> bool {
    if self.holders.borrow().is_none() {
      let all = self.self_holding_structs();
      *self.holders.borrow_mut() = Some(all);
    }
    self
      .holders
      .borrow()
      .as_ref()
      .is_some_and(|h| h.contains(name))
  }

  /// The structs that hold themselves through their fields' types (an enum variant like
  /// `List::Cons { tail: List }`), their type arguments included (`next: Option<Node>`).
  fn self_holding_structs(&self) -> std::collections::HashSet<String> {
    let fields = &self.tycheck.struct_fields;
    let holds = |ty: &Ty| -> Vec<String> {
      let mut out = Vec::new();
      let mut stack = vec![ty.clone()];
      while let Some(t) = stack.pop() {
        match t {
          // One in a type argument too: `Option<Nest>` is how a `Nest` holds another.
          Ty::Instance(n, args, _) => {
            out.push(n.to_string());
            stack.extend(args);
          }
          Ty::Union(ms) => stack.extend(ms.iter().cloned()),
          Ty::Array(ArrayTy::Of(e)) => stack.push(*e),
          Ty::Array(ArrayTy::Elements(es)) => stack.extend(es.iter().cloned()),
          Ty::Map(_, value) => stack.push(*value),
          Ty::Object(Some(fs)) => stack.extend(fs.into_values()),
          _ => {}
        }
      }
      out
    };
    fields
      .keys()
      .filter(|start| {
        let mut seen = std::collections::HashSet::new();
        let mut todo: Vec<String> = fields[*start].iter().flat_map(|(_, t)| holds(t)).collect();
        while let Some(n) = todo.pop() {
          if n == **start {
            return true;
          }
          if seen.insert(n.clone()) {
            if let Some(fs) = fields.get(&n) {
              todo.extend(fs.iter().flat_map(|(_, t)| holds(t)));
            }
          }
        }
        false
      })
      .cloned()
      .collect()
  }

  /// The kind of a struct instance's value: its declared fields, sorted.
  /// Whether `Ptr` is the prelude's, not one the program declared.
  fn prelude_ptr(&self) -> bool {
    self.tycheck.hir_db.prelude_name("Ptr") == "Ptr"
  }

  /// The kind of a `Ptr` to values of kind `to`: a shape of its own for each, so a body
  /// given one is lowered for what it's to (docs/design/ffi.md, phase 2).
  pub(crate) fn pointer_kind(&self, to: Option<Kind>) -> Kind {
    let key = match to {
      // A C struct by its name, as a `Ptr` to one is named while its kind is worked out.
      Some(Kind::Object(id))
        if self
          .shape(id)
          .name
          .is_some_and(|n| self.tycheck.hir_db.c_struct(&n).is_some()) =>
      {
        format!("struct:{}", self.shape(id).name.unwrap_or_default())
      }
      Some(k) => self.code(k),
      None => "_".to_string(),
    };
    let kind = self.pointer_named(&key);
    if let (Kind::Object(id), Some(to)) = (kind, to) {
      self.pointers.borrow_mut().insert(id, Some(to));
    }
    kind
  }

  /// The kind of a `Ptr` to what `key` says, registered the first time.
  fn pointer_named(&self, key: &str) -> Kind {
    let id = self.intern_shape(Shape {
      name: Some(format!("Ptr<{}>", key)),
      fields: vec![("address".to_string(), Kind::Num(NumTy::U64))],
    });
    self.pointers.borrow_mut().entry(id).or_insert(None);
    Kind::Object(id)
  }

  /// What a `Ptr` of kind `kind` is to: `None` for a kind that isn't a `Ptr`'s, and
  /// `Some(None)` for one to something whose kind can't be told.
  pub(crate) fn pointer_to(&self, kind: Kind) -> Option<Option<Kind>> {
    match kind {
      Kind::Object(id) => self.pointers.borrow().get(&id).copied(),
      _ => None,
    }
  }

  /// The kinds `def`'s type parameters stand for where it's given arguments of `arg_kinds`,
  /// as far as those say.
  pub(crate) fn type_params_of(
    &self,
    def: &FunctionDef,
    arg_kinds: &[Kind],
  ) -> HashMap<String, Kind> {
    let mut found = HashMap::new();
    for (param, kind) in def.params.values().zip(arg_kinds) {
      if let Some(written) = self.tycheck.generic_param_types.get(param) {
        self.bind_type_params(written, *kind, &mut found);
      }
    }
    found
  }

  /// What the type parameters in `written` stand for in a value of `kind`.
  pub(crate) fn type_params_in(&self, written: &Ty, kind: Kind) -> HashMap<String, Kind> {
    let mut found = HashMap::new();
    self.bind_type_params(written, kind, &mut found);
    found
  }

  /// Adds to `found` what the type parameters in `written` stand for in a value of `kind`.
  fn bind_type_params(&self, written: &Ty, kind: Kind, found: &mut HashMap<String, Kind>) {
    match (written, kind) {
      (Ty::Param(name), _) => {
        found.entry(name.to_string()).or_insert(kind);
      }
      (Ty::Array(ArrayTy::Of(element)), Kind::Array(id)) => {
        if let Some(kind) = self.array_elem(id) {
          self.bind_type_params(element, kind, found);
        }
      }
      (Ty::Channel(carried), Kind::Channel(_)) => {
        if let Some(kind) = self.channel_carries(kind) {
          self.bind_type_params(carried, kind, found);
        }
      }
      (Ty::Task(result), Kind::Task(id)) => {
        self.bind_type_params(result, self.task_result(id), found)
      }
      (Ty::Map(key, value), Kind::Map(_)) => {
        if let Some((k, v)) = self.map_parts(kind) {
          self.bind_type_params(key, k, found);
          self.bind_type_params(value, v, found);
        }
      }
      (Ty::Tuple(elements), Kind::Object(id)) => {
        for (written, (_, kind)) in elements.iter().zip(&self.shape(id).fields) {
          self.bind_type_params(written, *kind, found);
        }
      }
      // A function's parameters say, where it's written with their types.
      (Ty::Function { params, .. }, Kind::Func(id)) => {
        let given = self.func_shape(id).def;
        if let TypedExpr::FunctionDef(def) = self.tycheck.ty_db.expr(&given) {
          for (written, param) in params.iter().zip(def.params.values()) {
            if let Some(kind) = self.kind_from_ty(&self.tycheck.ty_db.expr(param).ty()) {
              self.bind_type_params(written, kind, found);
            }
          }
        }
      }
      _ => {}
    }
  }

  fn instance_kind(&self, name: &str, args: &[Ty]) -> Option<Kind> {
    let mut fields = self
      .declared_fields(name, args)
      .iter()
      .map(|(n, t)| self.kind_from_ty(t).map(|k| (n.clone(), k)))
      .collect::<Option<Vec<_>>>()?;
    fields.sort_by(|a, b| field_order(&a.0, &b.0));
    Some(Kind::Object(self.intern_shape(Shape {
      name: Some(name.to_string()),
      fields,
    })))
  }

  /// The kind each field of struct `name` (with type arguments `args`) is declared to
  /// have, where the backend can tell: a struct literal puts its values in these kinds, so
  /// that every instance shares a layout (`Named { shape: Shape::Dot }` and
  /// `Named { shape: Shape::Box { ... } }` both hold a `Shape`).
  pub(crate) fn declared_field_kinds(
    &self,
    name: &str,
    args: &[Ty],
  ) -> Vec<(String, Option<Kind>)> {
    self.resolving.borrow_mut().push(instance_name(name, args));
    let kinds = self
      .declared_fields(name, args)
      .iter()
      .map(|(n, t)| (n.clone(), self.kind_from_ty(t)))
      .collect();
    self.resolving.borrow_mut().pop();
    kinds
  }

  /// Struct `name`'s declared fields and their types, with type arguments `args` in place.
  fn declared_fields(&self, name: &str, args: &[Ty]) -> Vec<(String, Ty)> {
    // A generic struct's fields with its type arguments in place (each instantiation is
    // its own layout); an unknown argument leaves the layout to the values.
    match self.tycheck.struct_params.get(name) {
      Some(params) => {
        let bindings: tycheck::FxIndexMap<String, Ty> = params
          .iter()
          .cloned()
          .zip(args.iter().cloned().chain(std::iter::repeat(Ty::Generic)))
          .collect();
        self
          .tycheck
          .struct_fields
          .get(name)
          .cloned()
          .unwrap_or_default()
          .into_iter()
          .map(|(n, t)| (n, tycheck::TyCheck::substitute_params(&t, &bindings)))
          .collect()
      }
      None => self
        .tycheck
        .struct_fields
        .get(name)
        .cloned()
        .unwrap_or_default(),
    }
  }

  pub(crate) fn kind_type<'ctx>(&self, kind: Kind, context: &'ctx Context) -> BasicTypeEnum<'ctx> {
    match kind {
      Kind::Number => context.f64_type().into(),
      Kind::Num(NumTy::F32) => context.f32_type().into(),
      Kind::Num(NumTy::F16) => context.f16_type().into(),
      Kind::Num(NumTy::BF16) => context.bf16_type().into(),
      Kind::Num(t) => int_type(context, t.bits()).into(),
      Kind::Bool => context.bool_type().into(),
      Kind::Str | Kind::Bytes => context.ptr_type(AddressSpace::default()).into(),
      Kind::Object(id) => {
        let fields: Vec<BasicTypeEnum> = self
          .shape(id)
          .fields
          .iter()
          .map(|(_, k)| self.kind_type(*k, context))
          .collect();
        struct_type(context, &fields).into()
      }
      Kind::Array(_) => array::array_type(context).into(),
      Kind::Vector(num, count) => super::vectors::vector_type(context, num, count).into(),
      Kind::Mask(count) => int_type(context, super::vectors::mask_bits(count)).into(),
      Kind::Int => context.i64_type().into(),
      Kind::Task(_) | Kind::Boxed(_) | Kind::Map(_) | Kind::Channel(_) => {
        context.ptr_type(AddressSpace::default()).into()
      }
      Kind::Union(_) => {
        let parts = self.union_fields(kind, context);
        struct_type(context, &parts).into()
      }
      Kind::Func(id) => {
        let fields: Vec<BasicTypeEnum> = self
          .func_shape(id)
          .captures
          .iter()
          .map(|(_, k)| self.kind_type(*k, context))
          .collect();
        struct_type(context, &fields).into()
      }
    }
  }
}

/// The struct with these fields that a kind is: an object's fields, a union's tag and
/// members, a function's captures.
///
/// One of more than a couple of fields, or with a struct among them, has a name, so that
/// a module's text says what it is once, not wherever a value of it is used: a union of
/// many structs is written at every one of its loads, stores and calls otherwise, and most
/// of the time printing a module went to that. The name is worked out from the fields, so
/// the same struct has the same name in every module, and in every program (the cache of
/// compiled functions, `docs/design/function-cache.md`, goes by a function's text).
fn struct_type<'ctx>(
  context: &'ctx Context,
  fields: &[BasicTypeEnum<'ctx>],
) -> inkwell::types::StructType<'ctx> {
  let plain = |t: &BasicTypeEnum| !t.is_struct_type() && !t.is_array_type();
  if fields.len() <= 2 && fields.iter().all(plain) {
    return context.struct_type(fields, false);
  }
  let mut hash = Fnv::default();
  fields
    .iter()
    .for_each(|t| type_hash(context, *t, &mut hash));
  let mut name = format!("k{:016x}", hash.0);
  loop {
    match context.get_struct_type(&name) {
      None => {
        let named = context.opaque_struct_type(&name);
        named.set_body(fields, false);
        return named;
      }
      Some(named) if named.get_field_types() == fields => return named,
      // Another struct whose fields come to the same name.
      Some(_) => name.push('x'),
    }
  }
}

/// FNV-1a: the same on every machine and in every build, as what's named by it must be.
struct Fnv(u64);

impl Default for Fnv {
  fn default() -> Self {
    Fnv(0xcbf2_9ce4_8422_2325)
  }
}

impl Fnv {
  fn add(&mut self, bytes: &[u8]) {
    for b in bytes {
      self.0 = (self.0 ^ u64::from(*b)).wrapping_mul(0x0000_0100_0000_01b3);
    }
  }
}

/// Adds what `ty` is to `hash`: for a struct with a name, the name.
fn type_hash<'ctx>(context: &'ctx Context, ty: BasicTypeEnum<'ctx>, hash: &mut Fnv) {
  match ty {
    BasicTypeEnum::IntType(t) => {
      hash.add(b"i");
      hash.add(&t.get_bit_width().to_le_bytes());
    }
    BasicTypeEnum::PointerType(_) => hash.add(b"p"),
    BasicTypeEnum::FloatType(t) if t == context.f64_type() => hash.add(b"d"),
    BasicTypeEnum::FloatType(t) if t == context.f32_type() => hash.add(b"f"),
    BasicTypeEnum::ArrayType(t) => {
      hash.add(b"[");
      hash.add(&t.len().to_le_bytes());
      type_hash(context, t.get_element_type(), hash);
    }
    BasicTypeEnum::StructType(t) => match t.get_name() {
      Some(name) => {
        hash.add(b"%");
        hash.add(name.to_bytes());
        hash.add(b";");
      }
      None => {
        hash.add(b"{");
        for field in t.get_field_types() {
          type_hash(context, field, hash);
        }
        hash.add(b"}");
      }
    },
    other => {
      hash.add(b"?");
      hash.add(other.print_to_string().to_bytes());
      hash.add(b";");
    }
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  /// A struct of a few plain fields is written out; a longer one, or one with a struct in
  /// it, has a name that its fields alone decide, whichever context it's made in.
  #[test]
  fn a_struct_is_named_by_its_fields() {
    let (one, other) = (Context::create(), Context::create());
    fn fields(c: &Context) -> Vec<BasicTypeEnum<'_>> {
      let ptr = c.ptr_type(AddressSpace::default());
      vec![c.i64_type().into(), ptr.into(), c.f64_type().into()]
    }
    let ptr = one.ptr_type(AddressSpace::default());
    let small = struct_type(&one, &[ptr.into(), one.i64_type().into()]);
    assert_eq!(small.get_name(), None);

    let named = struct_type(&one, &fields(&one));
    let name = named.get_name().expect("a name").to_owned();
    assert_eq!(struct_type(&one, &fields(&one)), named);
    let elsewhere = struct_type(&other, &fields(&other));
    assert_eq!(elsewhere.get_name(), Some(name.as_c_str()));

    // Other fields, another name: also when only a field's own fields differ.
    let reordered = [ptr.into(), one.i64_type().into(), one.f64_type().into()];
    assert_ne!(struct_type(&one, &reordered), named);
    fn around<'c>(c: &'c Context, inner: inkwell::types::StructType<'c>) -> BasicTypeEnum<'c> {
      struct_type(c, &[inner.into()]).into()
    }
    let around = |inner| around(&one, inner).into_struct_type();
    let (a, b) = (around(small), around(one.struct_type(&[ptr.into()], false)));
    assert!(a.get_name().is_some() && b.get_name().is_some());
    assert_ne!(a, b);
    assert_ne!(around(named), around(struct_type(&one, &reordered)));
  }

  /// A name already taken by another struct (two whose fields come to the same) isn't
  /// used for this one.
  #[test]
  fn a_name_taken_by_another_struct_is_left_to_it() {
    let context = Context::create();
    let ptr = context.ptr_type(AddressSpace::default());
    let fields: [BasicTypeEnum; 3] = [ptr.into(), ptr.into(), ptr.into()];
    let mut hash = Fnv::default();
    fields
      .iter()
      .for_each(|t| type_hash(&context, *t, &mut hash));
    let taken = context.opaque_struct_type(&format!("k{:016x}", hash.0));
    taken.set_body(&[context.i64_type().into()], false);
    let named = struct_type(&context, &fields);
    assert_ne!(named, taken);
    assert_eq!(named.get_field_types(), fields);
    assert_eq!(struct_type(&context, &fields), named);
  }
}
