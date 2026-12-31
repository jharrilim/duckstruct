use std::fmt::Display;
use std::rc::Rc;

use super::Name;

use data_structures::FxIndexMap;

pub use ast::num::{settle, settle_together, shift_limit, Arith, Num, NumError, NumTy, NUM_TYS};

/// What's known about an array's elements.
#[derive(Debug, Clone, PartialEq)]
pub enum ArrayTy {
  /// Each element, in order: a literal, or an array built from one at compile time
  /// (`[1, 2].push(3)`). The length is known, and so are any values. Shared by the copies
  /// of the type, which every use of the array makes: a loop over one, checked for each
  /// element, would otherwise copy all of them each time.
  Elements(Rc<[Ty]>),
  /// Every element has this type (`[number]`), for arrays whose length isn't known: an
  /// annotation, an array built at runtime. `Of(Generic)` is any array.
  Of(Box<Ty>),
}

impl ArrayTy {
  /// The type every element has: the listed elements' types, joined into a union when
  /// they differ (`[1, "a"]` holds `number | string`). `Generic` when there are none, or
  /// when one isn't known (`[n, "a"]` with `n` a parameter isn't an array of strings).
  pub fn element(&self) -> Ty {
    match self {
      ArrayTy::Of(t) => (**t).clone(),
      ArrayTy::Elements(es) => {
        if es.is_empty() || es.iter().any(|e| matches!(e, Ty::Generic)) {
          return Ty::Generic;
        }
        Ty::union(es.iter().cloned())
      }
    }
  }
}

/// The fields of a struct instance with what's known of their values (see `Ty::Instance`):
/// `None` when no value is known.
pub type KnownFields = Option<Rc<FxIndexMap<String, Ty>>>;

#[derive(Debug, Clone, PartialEq)]
pub enum Ty {
  /// A number of this type, with its value when known. A flexible type (a literal
  /// without a suffix) always has its value; `NumTy::Any` (`number`) never does.
  Number(NumTy, Option<Num>),
  /// A string, with its value when known: shared by the copies of the type, as values
  /// worked out when compiling can be long.
  String(Option<Rc<str>>),
  /// `bytes`: raw data, each a number from 0 to 255, with its value when known.
  Bytes(Option<Vec<u8>>),
  Boolean(Option<bool>),
  Array(ArrayTy),
  Object(Option<FxIndexMap<String, Ty>>),
  /// `(A, B)`: so many elements, each of its own type, with what's known of its value. Two
  /// tuple types are the same only with the same number of elements, each the same type.
  Tuple(Vec<Ty>),
  Function {
    params: Vec<Ty>,
    ret: Option<Box<Ty>>,
  },
  /// Nominal instance of a struct (displayed as the struct name), with its type arguments
  /// and, when any field's value is known, the type of each field with its value
  /// (`Circle { r: 1 }`): reading the field gives that type. Values don't make it another
  /// type; like other values they go when joined (`deconst`).
  Instance(Name, Vec<Ty>, KnownFields),
  /// A type parameter (`T` in `struct Box<T>`), inside the declaration introducing it.
  /// Replaced by the instance's argument where the declaration is used.
  Param(Name),
  /// A value of any type implementing this trait (`f describe(shape: Area)`): its methods
  /// can be called, and the call is dispatched on the value's type. Which types implement
  /// it is the checker's to say (`TyCheck::fits`); here, any value is assignable to one.
  Trait(Name),
  /// A value of any of these types (`number | string`): two or more members, none of them
  /// a union, none joining with another, without values. Build with `Ty::union`. Shared by
  /// the copies of the type: a union can have many members, and is copied wherever a value
  /// of it is used.
  Union(Rc<[Ty]>),
  /// A running piece of work that will produce this value: what calling an async
  /// function (one whose body contains `await`) gives. Written `Task<string>`.
  Task(Box<Ty>),
  /// `Map<K, V>`: values by key. `[:]` is a map of `never` to `never`, which joins with any
  /// other. What's in one isn't worked out while checking.
  Map(Box<Ty>, Box<Ty>),
  /// `Channel<T>`: where tasks send each other values of type `T`, one at a time and in
  /// order (docs/design/channels.md). The one value that changes: what's in it.
  Channel(Box<Ty>),
  /// No meaningful value (e.g. result of `print(...)`).
  Void,
  /// What an expression that never finishes has: a `break`, which leaves its loop
  /// instead. It joins with any type to that type, so `if c { break } else { acc }` has
  /// `acc`'s type.
  Never,
  Generic,
  Error,
  /// An object of the browser's: its type, and then each type that inherits from, the nearest
  /// first (docs/design/browser.md).
  Host(Rc<[Name]>),
}

impl Ty {
  /// Whether it's a browser object, or one of several.
  pub fn is_host(&self) -> bool {
    matches!(self, Ty::Host(_)) || self.is_only_hosts()
  }

  fn is_only_hosts(&self) -> bool {
    matches!(self, Ty::Union(members) if members.iter().all(|m| matches!(m, Ty::Host(_))))
  }

  /// Any number: `number`, as a parameter's type, without a value.
  pub fn number() -> Ty {
    Ty::Number(NumTy::Any, None)
  }

  /// A number of type `t`, without a value.
  pub fn num(t: NumTy) -> Ty {
    Ty::Number(t, None)
  }

  /// A known number of type `t`.
  pub fn num_value(t: NumTy, n: Num) -> Ty {
    Ty::Number(t, Some(n))
  }

  /// A flexible integer: a literal like `5`.
  pub fn int(n: i128) -> Ty {
    Ty::Number(NumTy::Int, Some(Num::Int(n)))
  }

  /// A flexible decimal: a literal like `2.5`.
  pub fn float(n: f64) -> Ty {
    Ty::Number(NumTy::Float, Some(Num::Float(n)))
  }

  /// A known `i32`, as lengths and positions are.
  /// `number` (any number) with this value: a literal given for one.
  pub fn number_value(n: f64) -> Ty {
    Ty::Number(NumTy::Any, Some(Num::Float(n)))
  }

  pub fn i32_value(n: i128) -> Ty {
    Ty::Number(NumTy::I32, Some(Num::Int(n)))
  }

  /// An `i32` whose value isn't known.
  pub fn i32() -> Ty {
    Ty::num(NumTy::I32)
  }

  /// An `f64` whose value isn't known.
  pub fn f64() -> Ty {
    Ty::num(NumTy::F64)
  }

  /// A known `f64`.
  pub fn f64_value(n: f64) -> Ty {
    Ty::Number(NumTy::F64, Some(Num::Float(n)))
  }

  /// A number's type, when it is one.
  pub fn num_ty(&self) -> Option<NumTy> {
    match self {
      Ty::Number(t, _) => Some(*t),
      _ => None,
    }
  }

  /// Whether it's a number written in the program without a type, which hasn't been given one.
  pub fn is_untyped_number(&self) -> bool {
    self.num_ty().is_some_and(NumTy::is_flexible)
  }

  /// An array whose every element is `elem` (`[number]`).
  pub fn array_of(elem: Ty) -> Ty {
    Ty::Array(ArrayTy::Of(Box::new(elem)))
  }

  /// Any array: its elements aren't known.
  pub fn any_array() -> Ty {
    Ty::array_of(Ty::Generic)
  }

  /// A map of keys of type `key` to values of type `value`, without their own values.
  pub fn map_of(key: &Ty, value: &Ty) -> Ty {
    Ty::Map(Box::new(key.deconst()), Box::new(value.deconst()))
  }

  /// An entry of a map, as a loop over one and `entries()` give it: `{ key: K, value: V }`.
  pub fn map_entry(key: &Ty, value: &Ty) -> Ty {
    let part = |t: &Ty| match t {
      Ty::Never => Ty::Generic,
      t => t.clone(),
    };
    Ty::Object(Some(FxIndexMap::from_iter([
      ("key".to_string(), part(key)),
      ("value".to_string(), part(value)),
    ])))
  }

  /// Whether it's a map whose types aren't settled yet, or holds one: `[:]`, until something
  /// is put in it.
  pub fn has_open_map(&self) -> bool {
    match self {
      Ty::Map(k, v) => matches!(**k, Ty::Never) || v.has_open_map(),
      Ty::Array(a) => a.element().has_open_map(),
      Ty::Object(Some(fields)) => fields.values().any(Ty::has_open_map),
      Ty::Tuple(es) => es.iter().any(Ty::has_open_map),
      Ty::Instance(_, args, _) => args.iter().any(Ty::has_open_map),
      Ty::Union(members) => members.iter().any(Ty::has_open_map),
      _ => false,
    }
  }

  /// The array with these elements, known one by one.
  pub fn array_elements(elems: Vec<Ty>) -> Ty {
    Ty::Array(ArrayTy::Elements(elems.into()))
  }

  /// The type of a value that is one of `members`: their union, normalized. Members are
  /// flattened (a union in a union) and lose their values, and members that join are
  /// merged (`number | number` is `number`; two arrays are an array of the union of their
  /// elements). One member left is that type, not a union.
  pub fn union(members: impl IntoIterator<Item = Ty>) -> Ty {
    let members: Vec<Ty> = members.into_iter().collect();
    match Ty::union_of_atoms(&members) {
      Some(union) => union,
      None => Ty::union_by_joining(members),
    }
  }

  /// [`Ty::union`], by joining each member with those before it.
  fn union_by_joining(members: Vec<Ty>) -> Ty {
    // Whichever it is, it has no elements.
    if !members.is_empty() && members.iter().all(Ty::is_empty_array) {
      return Ty::array_elements(Vec::new());
    }
    let mut out: Vec<Ty> = Vec::new();
    // Flexible numbers (`0`) go in last, into a number type they can be, if there is one:
    // `0` and a `u8` are a `u8`, whichever comes first.
    // (Each with where it came, for one that stays a member of its own.)
    let mut flexible: Vec<(usize, Ty)> = Vec::new();
    let mut add = |m: Ty| {
      if m.num_ty().is_some_and(NumTy::is_flexible) {
        flexible.push((out.len(), m));
        return;
      }
      let m = m.deconst();
      for existing in out.iter_mut() {
        if let Some(joined) = existing.join(&m) {
          *existing = joined;
          return;
        }
      }
      out.push(m);
    };
    for m in members {
      match m {
        Ty::Union(inner) => inner.iter().cloned().for_each(&mut add),
        other => add(other),
      }
    }
    // Whole ones that go into none are one type that holds them all, whichever comes first.
    let whole: Vec<Num> = flexible
      .iter()
      .filter_map(|(_, m)| match m {
        Ty::Number(NumTy::Int, value) => *value,
        _ => None,
      })
      .collect();
    let mut placed = 0;
    for (at, m) in flexible {
      let into = out
        .iter_mut()
        .find_map(|existing| existing.join(&m).map(|j| (existing, j)));
      match into {
        Some((existing, joined)) => *existing = joined,
        None => {
          let m = match m {
            Ty::Number(NumTy::Int, Some(_)) => Ty::num(settle_together(whole.iter().copied())),
            m => m.deconst(),
          };
          match out.iter_mut().find_map(|e| e.join(&m).map(|j| (e, j))) {
            Some((existing, joined)) => *existing = joined,
            None => {
              out.insert((at + placed).min(out.len()), m);
              placed += 1;
            }
          }
        }
      }
    }
    match out.len() {
      0 => Ty::Generic,
      1 => out.pop().expect("one member"),
      _ => Ty::Union(out.into()),
    }
  }

  /// Whether it's a type that joins with no other type, and with itself to itself: one
  /// without a value, type arguments or parts.
  fn is_atom(&self) -> bool {
    match self {
      Ty::String(None) | Ty::Bytes(None) | Ty::Boolean(None) | Ty::Void => true,
      Ty::Trait(_) | Ty::Param(_) => true,
      Ty::Instance(_, args, None) => args.is_empty(),
      _ => false,
    }
  }

  /// Whether `members` are atoms ([`Ty::is_atom`]), each once: a union of them is them.
  fn are_distinct_atoms(members: &[Ty]) -> bool {
    members
      .iter()
      .enumerate()
      .all(|(at, m)| m.is_atom() && !members[..at].contains(m))
  }

  /// [`Ty::union`] of members that are all atoms ([`Ty::is_atom`]), or unions of them:
  /// each once, in the order they come. This is what joining every pair comes to for
  /// them, without doing it: unions of many structs (an enum's cases, the errors a
  /// function fails with) are made again wherever their values go.
  fn union_of_atoms(members: &[Ty]) -> Option<Ty> {
    if let [Ty::Union(inner)] = members {
      if Ty::are_distinct_atoms(inner) && inner.len() > 1 {
        return Some(members[0].clone());
      }
    }
    let mut out: Vec<&Ty> = Vec::new();
    for m in members.iter().flat_map(Ty::each) {
      if !m.is_atom() {
        return None;
      }
      if !out.contains(&m) {
        out.push(m);
      }
    }
    match out.len() {
      0 => None,
      1 => Some(out[0].clone()),
      _ => Some(Ty::Union(out.into_iter().cloned().collect())),
    }
  }

  /// The type a value of type `self` or `other` has: their join when they fit together,
  /// otherwise their union (`if c { 1 } else { "a" }` is a `number | string`).
  pub fn union_of(&self, other: &Ty) -> Ty {
    self
      .join(other)
      .unwrap_or_else(|| Ty::union([self.clone(), other.clone()]))
  }

  /// Whether it's an array known to have no elements.
  pub fn is_empty_array(&self) -> bool {
    matches!(self, Ty::Array(ArrayTy::Elements(e)) if e.is_empty())
  }

  /// What a known value reads as in a string (`"${n}"`, `"a" + n`), when that's certain to
  /// be what the program would write. Only whole numbers are: how others are written is up
  /// to the program's own code (`0.1`, `1e21`, and `-0`, which is `0` in a string).
  pub(crate) fn known_text(&self) -> Option<String> {
    const MAX_WHOLE: f64 = 9_007_199_254_740_991.0;
    match self {
      Ty::String(text) => text.as_deref().map(str::to_string),
      Ty::Boolean(Some(b)) => Some(b.to_string()),
      Ty::Number(_, Some(Num::Int(i))) => Some(i.to_string()),
      Ty::Number(_, Some(Num::Float(n)))
        if n.fract() == 0.0 && n.abs() <= MAX_WHOLE && !(*n == 0.0 && n.is_sign_negative()) =>
      {
        Some(number_text(*n))
      }
      _ => None,
    }
  }

  /// The members of a union, or the type itself.
  pub fn members(&self) -> Vec<Ty> {
    self.each().to_vec()
  }

  /// [`Ty::members`], to look at.
  pub fn each(&self) -> &[Ty] {
    match self {
      Ty::Union(ms) => ms,
      other => std::slice::from_ref(other),
    }
  }

  /// Whether the values of `self` and `other` are equal, as `==` says when the program runs:
  /// numbers by what they are, whichever of the two has a type yet (`5i32` is the literal
  /// `5`). `None` if that isn't known.
  pub fn equal_values(&self, other: &Ty) -> Option<bool> {
    let all = |a: &[Ty], b: &[Ty]| {
      if a.len() != b.len() {
        return Some(false);
      }
      a.iter().zip(b).try_fold(true, |equal, (a, b)| {
        a.equal_values(b).map(|same| equal && same)
      })
    };
    match (self, other) {
      (Ty::Number(t, Some(a)), Ty::Number(u, Some(b))) => {
        let (a, b) = match (t.is_flexible(), u.is_flexible()) {
          (true, false) => (a.fit(*u)?, *b),
          (false, true) => (*a, b.fit(*t)?),
          _ if t == u || t.is_flexible() => (*a, *b),
          _ => return None,
        };
        Some(a.compare(b) == Some(std::cmp::Ordering::Equal))
      }
      (Ty::String(Some(a)), Ty::String(Some(b))) => Some(a == b),
      (Ty::Bytes(Some(a)), Ty::Bytes(Some(b))) => Some(a == b),
      (Ty::Boolean(Some(a)), Ty::Boolean(Some(b))) => Some(a == b),
      (Ty::Array(ArrayTy::Elements(a)), Ty::Array(ArrayTy::Elements(b))) => all(a, b),
      (Ty::Tuple(a), Ty::Tuple(b)) => all(a, b),
      _ => None,
    }
  }

  /// Whether `is` holds for this type or any that it's made of.
  pub fn any_part(&self, is: &dyn Fn(&Ty) -> bool) -> bool {
    let any = |ty: &Ty| ty.any_part(is);
    is(self)
      || match self {
        Ty::Array(ArrayTy::Of(ty)) | Ty::Task(ty) | Ty::Channel(ty) => any(ty),
        Ty::Array(ArrayTy::Elements(tys)) => tys.iter().any(any),
        Ty::Object(Some(fields)) => fields.values().any(any),
        Ty::Tuple(tys) | Ty::Instance(_, tys, _) => tys.iter().any(any),
        Ty::Union(tys) => tys.iter().any(any),
        Ty::Map(key, value) => any(key) || any(value),
        Ty::Function { params, ret } => params.iter().any(any) || ret.as_deref().is_some_and(any),
        _ => false,
      }
  }

  pub fn has_value(&self) -> bool {
    if let Ty::Tuple(es) = self {
      return !es.is_empty() && es.iter().all(Ty::has_value);
    }
    matches!(self, |Ty::Number(_, Some(_))| Ty::String(Some(_))
      | Ty::Bytes(Some(_))
      | Ty::Boolean(Some(_))
      | Ty::Array(ArrayTy::Elements(_))
      | Ty::Function {
        params: _,
        ret: Some(_)
      }
      | Ty::Object(Some(_))
      | Ty::Instance(_, _, Some(_)))
  }

  pub fn type_eq(&self, other: &Ty) -> bool {
    match (self, other) {
      (Ty::Number(a, _), Ty::Number(b, _)) => a.meet(*b).is_some(),
      (Ty::String(_), Ty::String(_)) => true,
      (Ty::Bytes(_), Ty::Bytes(_)) => true,
      (Ty::Boolean(_), Ty::Boolean(_)) => true,
      (Ty::Never, Ty::Never) => true,
      // Unions are the same type when they have the same members.
      (Ty::Union(a), Ty::Union(b)) => {
        a.len() == b.len() && a.iter().all(|m| b.iter().any(|n| m.type_eq(n)))
      }
      // Arrays are the same type when their elements could be (unknown fits anything).
      (Ty::Array(a), Ty::Array(b)) => {
        let (a, b) = (a.element(), b.element());
        matches!(a, Ty::Generic) || matches!(b, Ty::Generic) || a.type_eq(&b)
      }
      (Ty::Object(_), Ty::Object(_)) => true,
      // Tuples of as many elements, each of which could be the other's.
      (Ty::Tuple(a), Ty::Tuple(b)) => {
        a.len() == b.len()
          && a
            .iter()
            .zip(b)
            .all(|(p, q)| matches!(p, Ty::Generic) || matches!(q, Ty::Generic) || p.type_eq(q))
      }
      // Type arguments match when each pair does; none given (`[]`) fits any.
      (Ty::Instance(a, x, _), Ty::Instance(b, y, _)) => {
        a == b
          && (x.is_empty()
            || y.is_empty()
            || x
              .iter()
              .zip(y)
              .all(|(p, q)| matches!(p, Ty::Generic) || matches!(q, Ty::Generic) || p.type_eq(q)))
      }
      (Ty::Param(a), Ty::Param(b)) => a == b,
      (Ty::Trait(a), Ty::Trait(b)) => a == b,
      (Ty::Host(a), Ty::Host(b)) => a.first() == b.first(),
      (Ty::Task(a), Ty::Task(b)) => a.type_eq(b),
      (Ty::Channel(a), Ty::Channel(b)) => {
        matches!(**a, Ty::Generic) || matches!(**b, Ty::Generic) || a.type_eq(b)
      }
      (Ty::Map(a, x), Ty::Map(b, y)) => [(a, b), (x, y)]
        .iter()
        .all(|(p, q)| matches!(***p, Ty::Generic) || matches!(***q, Ty::Generic) || p.type_eq(q)),
      (Ty::Void, Ty::Void) => true,
      // Two types not known yet (e.g. the parameters of `f(x) = x + 1` and `f(x) = x - 1`).
      (Ty::Generic, Ty::Generic) => true,
      (
        Ty::Function { params, ret },
        Ty::Function {
          params: other_params,
          ret: other_ret,
        },
      ) => {
        if params.len() != other_params.len() {
          return false;
        }

        for (param, other_param) in params.iter().zip(other_params.iter()) {
          if !param.type_eq(other_param) {
            return false;
          }
        }

        match (ret, other_ret) {
          (Some(ret), Some(other_ret)) => ret.type_eq(other_ret),
          (None, None) => true,
          _ => false,
        }
      }
      _ => false,
    }
  }

  /// The type a value of type `self` or `other` has (the two branches of an `if`/`else`):
  /// what's not known yet (`Generic`) takes the other side's type, also inside function
  /// types, so `f(x) = x - 1` (returning a number) and `f(x) = x * x` (returning
  /// something not known yet) join to a function returning a number. `None` if they
  /// don't fit together. Values are dropped (`deconst`).
  pub fn join(&self, other: &Ty) -> Option<Ty> {
    match (self, other) {
      // A literal number beside one not known is any number: the other may be a float.
      (Ty::Generic, Ty::Number(t, _)) | (Ty::Number(t, _), Ty::Generic) if t.is_flexible() => {
        Some(Ty::number())
      }
      (Ty::Generic, t) | (t, Ty::Generic) => Some(t.deconst()),
      (Ty::Never, t) | (t, Ty::Never) => Some(t.clone()),
      // Two whole literals (`1` and `9007199254740993`): a type that holds both.
      (Ty::Number(NumTy::Int, Some(a)), Ty::Number(NumTy::Int, Some(b))) => {
        Some(Ty::num(settle_together([*a, *b])))
      }
      // Numbers of one type, or a flexible one and a type it can be (`1` and an `f64`).
      (Ty::Number(a, _), Ty::Number(b, _)) => a.meet(*b).map(|t| Ty::num(settled(t))),
      (
        Ty::Function { params, ret },
        Ty::Function {
          params: other_params,
          ret: other_ret,
        },
      ) => {
        if params.len() != other_params.len() {
          return None;
        }
        let params = params
          .iter()
          .zip(other_params)
          .map(|(a, b)| a.join(b))
          .collect::<Option<Vec<_>>>()?;
        let ret = match (ret, other_ret) {
          (Some(a), Some(b)) => Some(Box::new(a.join(b)?)),
          (None, None) => None,
          // (Without one, it gives nothing.)
          (Some(gives), None) | (None, Some(gives)) => Some(Box::new(gives.join(&Ty::Void)?)),
        };
        Some(Ty::Function { params, ret })
      }
      // Whichever of two it is, a `[]` has no elements.
      (Ty::Array(ArrayTy::Elements(a)), Ty::Array(ArrayTy::Elements(b)))
        if a.is_empty() && b.is_empty() =>
      {
        Some(self.clone())
      }
      // `[]` has no elements to differ: it joins to the other side's element type
      // (`[string]` and `[]` to `[string]`).
      (Ty::Array(ArrayTy::Elements(es)), Ty::Array(other))
      | (Ty::Array(other), Ty::Array(ArrayTy::Elements(es)))
        if es.is_empty() =>
      {
        Some(Ty::array_of(other.element().deconst()))
      }
      // Arrays join to an array of their elements' union (`[1]` and `["a"]` to
      // `[number | string]`); an unknown element type stays unknown.
      (Ty::Array(a), Ty::Array(b)) => {
        let (a, b) = (a.element(), b.element());
        Some(Ty::array_of(match (&a, &b) {
          (Ty::Generic, _) | (_, Ty::Generic) => Ty::Generic,
          _ => a.union_of(&b),
        }))
      }
      // Maps join to one of either's keys to either's values, as arrays do.
      (Ty::Map(a, x), Ty::Map(b, y)) => {
        let part = |p: &Ty, q: &Ty| match (p, q) {
          (Ty::Generic, _) | (_, Ty::Generic) => Ty::Generic,
          _ => p.union_of(q),
        };
        Some(Ty::map_of(&part(a, b), &part(x, y)))
      }
      // Channels of one type, or one whose type isn't known yet with one whose is.
      (Ty::Channel(a), Ty::Channel(b)) => match (&**a, &**b) {
        (Ty::Generic, _) => Some(other.deconst()),
        (_, Ty::Generic) => Some(self.deconst()),
        _ if a.type_eq(b) => Some(self.deconst()),
        _ => None,
      },
      // Instances of one struct, of a `[:]` and of what it becomes: argument by argument.
      (Ty::Instance(a, x, _), Ty::Instance(b, y, _))
        if a == b && x.len() == y.len() && (self.has_open_map() || other.has_open_map()) =>
      {
        let args = x.iter().zip(y).map(|(p, q)| p.join(q));
        Some(Ty::Instance(*a, args.collect::<Option<Vec<_>>>()?, None))
      }
      // Instances of one struct: each type argument either knows (`Option::Some` whose
      // argument isn't known yet, and an `Option::Some<number>`, are `Option::Some<number>`).
      (Ty::Instance(a, x, _), Ty::Instance(b, y, _)) if a == b && self.type_eq(other) => {
        let known = |t: &Ty| !matches!(t, Ty::Generic);
        let args = if x.is_empty() {
          y.clone()
        } else if y.is_empty() {
          x.clone()
        } else {
          x.iter()
            .zip(y)
            .map(|(p, q)| match (p, q) {
              // Numbers of types that meet (an `i32` and any number) are what they make.
              (Ty::Number(..), Ty::Number(..)) => p.join(q).unwrap_or_else(|| p.clone()),
              _ if known(p) => p.clone(),
              _ => q.clone(),
            })
            .collect()
        };
        Some(Ty::Instance(
          *a,
          args.iter().map(Ty::deconst).collect(),
          None,
        ))
      }
      // Tuples of as many elements join element by element, when each pair does.
      (Ty::Tuple(a), Ty::Tuple(b)) if a.len() == b.len() => Some(Ty::Tuple(
        a.iter()
          .zip(b)
          .map(|(p, q)| p.join(q))
          .collect::<Option<Vec<_>>>()?,
      )),
      // Objects with the same fields join field by field, when each pair does (others
      // with those fields are just objects). Objects with different fields don't join:
      // either's fields aren't the other's (`{ price: 1, qty: 2 }` and `{ price: 3 }`), so
      // together they're a union, where only a field of both can be read.
      (Ty::Object(Some(a)), Ty::Object(Some(b))) => {
        if a.len() != b.len() || !a.keys().all(|k| b.contains_key(k)) {
          return None;
        }
        let fields = a
          .iter()
          .map(|(k, t)| {
            let joined = t.join(&b[k]).or_else(|| t.either_variant(&b[k]));
            joined.map(|j| (k.clone(), j))
          })
          .collect::<Option<FxIndexMap<_, _>>>();
        match fields {
          Some(fields) => Some(Ty::Object(Some(fields))),
          // (Numbers that don't mix are said to be, so the types they're of are kept.)
          None if crate::inference::mixes_numbers(self, other) => None,
          None => Some(Ty::Object(None)),
        }
      }
      // A union joins a type that one of its members joins with (`number | string` and
      // `number`), and another union with the same members.
      (Ty::Union(ms), t) | (t, Ty::Union(ms)) => {
        let joined = Ty::union(ms.iter().chain(t.each()).cloned());
        (joined.each().len() == ms.len()).then_some(joined)
      }
      // A browser object and one of a type it inherits from.
      (Ty::Host(a), Ty::Host(b)) if a.contains(&b[0]) => Some(other.clone()),
      (Ty::Host(a), Ty::Host(b)) if b.contains(&a[0]) => Some(self.clone()),
      _ if self.type_eq(other) => Some(self.deconst()),
      _ => None,
    }
  }

  /// What a value is that's this or `other`, each some of one enum's variants (`Option::None` and
  /// `Option::Some<i32>`): either, with all that both hold for its type arguments, which its variants
  /// share. `None` if they aren't, or hold numbers that don't mix.
  fn either_variant(&self, other: &Ty) -> Option<Ty> {
    let of = |name: &Name| name.split_once("::").map(|(of, _)| of.to_string());
    let mut variants: Vec<Name> = Vec::new();
    let mut held: Vec<Ty> = Vec::new();
    for ty in self.each().iter().chain(other.each()) {
      let Ty::Instance(name, args, _) = ty else {
        return None;
      };
      if of(name).is_none() || variants.first().is_some_and(|first| of(first) != of(name)) {
        return None;
      }
      if !variants.contains(name) {
        variants.push(*name);
      }
      held.resize(held.len().max(args.len()), Ty::Generic);
      for (held, arg) in held.iter_mut().zip(args) {
        *held = match (&*held, arg) {
          (Ty::Generic, _) => arg.deconst(),
          (_, Ty::Generic) => continue,
          (Ty::Number(..), Ty::Number(..)) => held.join(arg)?,
          _ => held.union_of(arg),
        };
      }
    }
    Some(Ty::union(
      variants
        .into_iter()
        .map(|name| Ty::Instance(name, held.clone(), None)),
    ))
  }

  pub fn deconst(&self) -> Ty {
    match self {
      Ty::Number(t, v) => Ty::num(settle(*t, *v)),
      Ty::String(_) => Ty::String(None),
      Ty::Bytes(_) => Ty::Bytes(None),
      Ty::Boolean(_) => Ty::Boolean(None),
      // Values and the length go; what every element is stays.
      Ty::Array(a) => Ty::array_of(a.element().deconst()),
      // The fields stay, each without its value: an array of objects, or a loop over one,
      // still knows what its elements have.
      Ty::Object(Some(fields)) => Ty::Object(Some(
        fields
          .iter()
          .map(|(k, t)| (k.clone(), t.deconst()))
          .collect(),
      )),
      Ty::Object(None) => Ty::Object(None),
      Ty::Tuple(es) => Ty::Tuple(es.iter().map(Ty::deconst).collect()),
      Ty::Function { params, ret } => Ty::Function {
        params: params.iter().map(|p| p.deconst()).collect(),
        ret: ret.as_ref().map(|r| Box::new(r.deconst())),
      },
      Ty::Instance(name, args, _) => {
        Ty::Instance(*name, args.iter().map(Ty::deconst).collect(), None)
      }
      Ty::Param(name) => Ty::Param(*name),
      Ty::Trait(name) => Ty::Trait(*name),
      Ty::Host(lineage) => Ty::Host(lineage.clone()),
      Ty::Task(t) => Ty::Task(Box::new(t.deconst())),
      Ty::Channel(t) => Ty::Channel(Box::new(t.deconst())),
      Ty::Map(k, v) => Ty::map_of(k, v),
      Ty::Union(ms) if ms.len() > 1 && Ty::are_distinct_atoms(ms) => self.clone(),
      Ty::Union(ms) => Ty::union(ms.iter().cloned()),
      Ty::Void => Ty::Void,
      Ty::Never => Ty::Never,
      Ty::Generic => Ty::Generic,
      Ty::Error => Ty::Error,
    }
  }

  /// This type without the values worked out at compile time, but with an object's
  /// fields (each without its value).
  pub fn shape(&self) -> Ty {
    match self {
      Ty::Object(Some(fields)) => Ty::Object(Some(
        fields.iter().map(|(k, t)| (k.clone(), t.shape())).collect(),
      )),
      Ty::Array(a) => Ty::array_of(a.element().shape()),
      Ty::Tuple(es) => Ty::Tuple(es.iter().map(Ty::shape).collect()),
      Ty::Union(ms) => Ty::union(ms.iter().map(Ty::shape)),
      Ty::Task(t) => Ty::Task(Box::new(t.shape())),
      other => other.deconst(),
    }
  }

  pub fn truthy(&self) -> Truthiness {
    match self {
      Ty::Number(_, Some(val)) => Truthiness::Known(val.truthy()),
      Ty::String(Some(val)) => Truthiness::Known(!val.is_empty()),
      Ty::Bytes(Some(val)) => Truthiness::Known(!val.is_empty()),
      Ty::Boolean(Some(val)) => Truthiness::Known(*val),
      Ty::Array(ArrayTy::Elements(val)) => Truthiness::Known(!val.is_empty()),
      Ty::Object(Some(val)) => Truthiness::Known(!val.is_empty()),
      Ty::Tuple(_) => Truthiness::Known(true),
      Ty::Function { .. } => Truthiness::Known(true),
      Ty::Instance(..) => Truthiness::Unknown,
      Ty::Void => Truthiness::Unknown,
      Ty::Generic => Truthiness::Unknown,
      Ty::Error => Truthiness::Unknown,
      _ => Truthiness::Unknown,
    }
  }

  /// Whether `actual` can satisfy a use site that expects `required` (structural / use-site rules).
  /// A trait type takes any value: whether a type implements one needs the checker's impls
  /// (`assignable_with`).
  pub fn assignable_from(actual: &Ty, required: &Ty) -> bool {
    Self::assignable_with(actual, required, &|_, _| true)
  }

  /// `assignable_from`, with `traits(ty, name)` saying whether `ty` implements trait `name`,
  /// wherever a trait type is in `required` (a function's result, a type argument, ...).
  pub fn assignable_with(actual: &Ty, required: &Ty, traits: &dyn Fn(&Ty, &str) -> bool) -> bool {
    match (required, actual) {
      (Ty::Generic, _) | (_, Ty::Generic) => true,
      (Ty::Error, _) | (_, Ty::Error) => true,
      // A value that's never there fits anywhere.
      (_, Ty::Never) => true,
      // A union fits where every member does; a value fits a union when it fits a member.
      (_, Ty::Union(act)) => act
        .iter()
        .all(|a| Self::assignable_with(a, required, traits)),
      (Ty::Union(req), _) => req.iter().any(|r| Self::assignable_with(actual, r, traits)),
      // A number of the required type, or a flexible one that can be it and whose value
      // it holds (`300` isn't a `u8`). A value of any number type (a `number` parameter)
      // isn't known to be another, but isn't known not to be: it's taken.
      (Ty::Number(rt, rv), Ty::Number(at, av)) => {
        let fits = match av {
          Some(v) if at.is_flexible() => rt.takes(*at) && v.fit(rt.concrete()).is_some(),
          _ => rt.takes(*at) || *at == NumTy::Any,
        };
        fits
          && match (rv, av) {
            (Some(a), Some(b)) => b.fit(rt.concrete()) == Some(*a),
            _ => true,
          }
      }
      (Ty::String(req), Ty::String(act)) => match (req, act) {
        (Some(a), Some(b)) => a == b,
        _ => true,
      },
      (Ty::Bytes(req), Ty::Bytes(act)) => match (req, act) {
        (Some(a), Some(b)) => a == b,
        _ => true,
      },
      (Ty::Boolean(req), Ty::Boolean(act)) => match (req, act) {
        (Some(a), Some(b)) => a == b,
        _ => true,
      },
      (Ty::Array(req), Ty::Array(act)) => match (req, act) {
        // Listed elements against listed elements: the same length, element by element.
        (ArrayTy::Elements(rv), ArrayTy::Elements(av)) => {
          rv.len() == av.len()
            && rv
              .iter()
              .zip(av.iter())
              .all(|(r, a)| Self::assignable_with(a, r, traits))
        }
        // `[T]` takes an array whose every element fits `T`.
        (ArrayTy::Of(r), ArrayTy::Elements(av)) => {
          av.iter().all(|a| Self::assignable_with(a, r, traits))
        }
        (ArrayTy::Of(r), ArrayTy::Of(a)) => Self::assignable_with(a, r, traits),
        // Listed elements required, length unknown: only the element type can be checked.
        (ArrayTy::Elements(rv), ArrayTy::Of(a)) => {
          rv.iter().all(|r| Self::assignable_with(a, r, traits))
        }
      },
      // As many elements, each fitting its place.
      (Ty::Tuple(req), Ty::Tuple(act)) => {
        req.len() == act.len()
          && req
            .iter()
            .zip(act)
            .all(|(r, a)| Self::assignable_with(a, r, traits))
      }
      (Ty::Object(req), Ty::Object(act)) => match (req, act) {
        (None, _) | (_, None) => true,
        // Every required field must be there; one whose type isn't known yet takes any
        // value.
        (Some(rf), Some(af)) => rf.iter().all(|(name, r_ty)| match af.get(name) {
          Some(_) if matches!(r_ty, Ty::Generic) => true,
          Some(a_ty) => Self::assignable_with(a_ty, r_ty, traits),
          None => false,
        }),
      },
      (
        Ty::Function {
          params: rp,
          ret: rr,
        },
        Ty::Function {
          params: ap,
          ret: ar,
        },
      ) => {
        if rp.len() != ap.len() {
          return false;
        }
        let params_ok = rp
          .iter()
          .zip(ap.iter())
          .all(|(r_ty, a_ty)| Self::assignable_with(r_ty, a_ty, traits));
        let ret_ok = match (rr, ar) {
          (None, None) => true,
          (Some(r), Some(a)) => Self::assignable_with(a.as_ref(), r.as_ref(), traits),
          _ => true,
        };
        params_ok && ret_ok
      }
      // Each type argument fits; an unknown one (`_`) or none given fits any.
      (Ty::Instance(r, x, _), Ty::Instance(a, y, _)) => {
        r == a
          && (x.is_empty()
            || y.is_empty()
            || x.iter().zip(y).all(|(want, got)| {
              matches!(want, Ty::Generic | Ty::Param(_))
                || matches!(got, Ty::Generic)
                || Self::assignable_with(got, want, traits)
            }))
      }
      // A type parameter, inside its declaration, takes anything.
      (Ty::Param(_), _) => true,
      // A task fits where its result does (`Task<Result::Ok<..>>` for a
      // `Task<Result<..>>`).
      (Ty::Task(r), Ty::Task(a)) => Self::assignable_with(a, r, traits),
      // A channel is both written and read, so what it carries has to be the same, unless
      // one isn't known yet (`channel()`'s, before an annotation says).
      (Ty::Channel(r), Ty::Channel(a)) => {
        matches!(**r, Ty::Generic | Ty::Param(_))
          || matches!(**a, Ty::Generic)
          || (Self::assignable_with(a, r, traits) && Self::assignable_with(r, a, traits))
      }
      // A map where one of its keys and values is wanted: they're all of one type each, so
      // each has to fit.
      (Ty::Map(rk, rv), Ty::Map(ak, av)) => {
        Self::assignable_with(ak, rk, traits) && Self::assignable_with(av, rv, traits)
      }
      (Ty::Trait(r), Ty::Trait(a)) => r == a,
      // One of the type, or of one that inherits from it.
      (Ty::Host(r), Ty::Host(a)) => a.contains(&r[0]),
      // What a function reads of a browser object is checked where it reads it, in its body as
      // checked for the call: its members aren't fields.
      (Ty::Object(Some(_)), Ty::Host(_)) => true,
      (Ty::Trait(name), a) => traits(a, name),
      (Ty::Void, Ty::Void) => true,
      _ => false,
    }
  }

  /// When a call's argument doesn't meet what its parameter needs: an error title and the
  /// label under the argument. `object_label` is the argument's name, or `anonymous`;
  /// `param` names the parameter (`` `area`'s `shape` parameter ``).
  pub fn parameter_argument_constraint_message(
    actual: &Ty,
    required: &Ty,
    object_label: &str,
    param: Option<&str>,
  ) -> Option<(String, String)> {
    if Self::assignable_from(actual, required) {
      return None;
    }
    // A variable by its name, a struct literal (labeled `struct literal Name`) by its
    // struct, and anything else as "this argument".
    let who = match object_label.strip_prefix("struct literal ") {
      _ if object_label == "anonymous" => "this argument".to_string(),
      Some(name) => format!("this `{}`", name),
      None => format!("`{}`", object_label),
    };
    // The same, under the argument: "the argument" when it has no name.
    let subject = if object_label == "anonymous" {
      "the argument".to_string()
    } else {
      who.clone()
    };
    // What the function does with a field: reads it, or calls it as a method.
    let uses = |name: &str, r_ty: &Ty| {
      if matches!(r_ty, Ty::Function { .. }) {
        format!("`.{}()`", name)
      } else {
        format!("`.{}`", name)
      }
    };
    let missing = |name: &str, r_ty: &Ty| {
      let kind = if matches!(r_ty, Ty::Function { .. }) {
        "method"
      } else {
        "field"
      };
      match param {
        // What the parameter needs, and what the argument lacks.
        Some(param) => (
          format!("{} needs {}", param, uses(name, r_ty)),
          format!("{} is missing {}", subject, uses(name, r_ty)),
        ),
        None => (
          format!("{} has no {} `{}`", who, kind, name),
          format!("the function uses {} on it", uses(name, r_ty)),
        ),
      }
    };

    if let Ty::Object(Some(req_fields)) = required {
      // Every field the function uses must be there, known type or not.
      let needed: Vec<(&String, &Ty)> = req_fields.iter().collect();
      match actual {
        Ty::Object(Some(act_fields)) => {
          for (name, r_ty) in &needed {
            match act_fields.get(*name) {
              None => return Some(missing(name, r_ty)),
              Some(a_ty) if !matches!(r_ty, Ty::Generic) && !Self::assignable_from(a_ty, r_ty) => {
                // A field of the field (`user.address.city`) that isn't there.
                if let Some((path, r_ty)) = missing_inside(a_ty, r_ty) {
                  return Some(missing(&format!("{}.{}", name, path), r_ty));
                }
                let label = if matches!(r_ty, Ty::Function { .. }) {
                  format!(
                    "the function calls `.{}()`, but `{}` is {}",
                    name,
                    name,
                    crate::english::a(a_ty.written())
                  )
                } else {
                  format!("expected `{}`, found `{}`", r_ty.written(), a_ty.written())
                };
                return Some((
                  format!("field `{}` of {} has the wrong type", name, who),
                  label,
                ));
              }
              _ => {}
            }
          }
        }
        // A struct instance has no open field map: a required field it lacks is missing.
        Ty::Instance(..) => {
          if let Some((name, r_ty)) = needed.first() {
            return Some(missing(name, r_ty));
          }
        }
        Ty::Generic | Ty::Error => {}
        _ => {
          // Every field the function uses, known type or not.
          let list: Vec<String> = req_fields.iter().map(|(n, r)| uses(n, r)).collect();
          if let Some(param) = param {
            return Some((
              format!("{} needs {}", param, english_list(&list)),
              format!("{} is {}", subject, crate::english::a(actual.written())),
            ));
          }
          let first = req_fields.iter().next();
          let title = match first {
            Some((name, Ty::Function { .. })) => {
              format!("{} has no method `{}`", who, name)
            }
            Some((name, _)) => format!("{} has no field `{}`", who, name),
            None => format!("{} isn't an object", who),
          };
          return Some((
            title,
            format!(
              "the function uses {}, but this is {}",
              english_list(&list),
              crate::english::a(actual.written())
            ),
          ));
        }
      }
    }

    Some((
      format!("{} doesn't fit {}", who, param.unwrap_or("this parameter")),
      format!(
        "expected `{}`, found `{}`",
        required.written(),
        actual.written()
      ),
    ))
  }
}

/// The first field `required`, an object type, needs that `actual`, another, lacks, at
/// any depth: its path (`address.city`) and what's required of it.
fn missing_inside<'a>(actual: &Ty, required: &'a Ty) -> Option<(String, &'a Ty)> {
  let (Ty::Object(Some(actual)), Ty::Object(Some(required))) = (actual, required) else {
    return None;
  };
  required
    .iter()
    .find_map(|(name, required)| match actual.get(name) {
      None => Some((name.clone(), required)),
      Some(actual) => missing_inside(actual, required)
        .map(|(path, required)| (format!("{}.{}", name, path), required)),
    })
}

/// `a`, `a and b`, `a, b and c`.
fn english_list(items: &[String]) -> String {
  match items {
    [] => String::new(),
    [one] => one.clone(),
    [rest @ .., last] => format!("{} and {}", rest.join(", "), last),
  }
}

pub enum Truthiness {
  Known(bool),
  Unknown,
}

/// A type as it's written in source, for messages: see [`Ty::written`].
pub struct Written<'a>(&'a Ty);

thread_local! {
  /// The enums of the programs checked on this thread, each with its variants' names
  /// (`Result` with `Result::Ok` and `Result::Err`), for writing a union of all of an
  /// enum's variants by the enum's name.
  static ENUMS: std::cell::RefCell<data_structures::FxHashMap<String, Vec<String>>> =
    Default::default();
}

/// Makes these enums (each with its variants' full names) known to [`Ty::written`].
pub fn register_enums(enums: impl IntoIterator<Item = (String, Vec<String>)>) {
  ENUMS.with(|known| known.borrow_mut().extend(enums));
}

/// A union's members as written: a run of all of one enum's variants becomes the enum
/// (its name and the type arguments its variants have between them), in place of its
/// first variant; anything else stays as it is.
enum Shown<'a> {
  Enum(String, Vec<Ty>),
  Member(&'a Ty),
}

fn union_shown(members: &[Ty]) -> Vec<Shown<'_>> {
  let names: Vec<&str> = members
    .iter()
    .filter_map(|m| match m {
      Ty::Instance(name, _, _) => Some(name.as_str()),
      _ => None,
    })
    .collect();
  // The enums all of whose variants (more than one) are members.
  let whole: Vec<String> = ENUMS.with(|known| {
    let known = known.borrow();
    let mut whole: Vec<String> = Vec::new();
    for name in &names {
      let Some((enum_name, _)) = name.split_once("::") else {
        continue;
      };
      if whole.iter().any(|w| w == enum_name) {
        continue;
      }
      if let Some(variants) = known.get(enum_name) {
        if variants.len() > 1 && variants.iter().all(|v| names.contains(&v.as_str())) {
          whole.push(enum_name.to_string());
        }
      }
    }
    whole
  });
  let mut out: Vec<Shown<'_>> = Vec::new();
  for m in members {
    let enum_name = match m {
      Ty::Instance(name, _, _) => name
        .split_once("::")
        .map(|(e, _)| e)
        .filter(|e| whole.iter().any(|w| w == e)),
      _ => None,
    };
    let Some(enum_name) = enum_name else {
      out.push(Shown::Member(m));
      continue;
    };
    if out
      .iter()
      .any(|s| matches!(s, Shown::Enum(e, _) if e == enum_name))
    {
      continue;
    }
    // Each type argument: what the variants that know it say (`_` if none do).
    let variants: Vec<&Vec<Ty>> = members
      .iter()
      .filter_map(|v| match v {
        Ty::Instance(name, args, _) if name.split_once("::").map(|(e, _)| e) == Some(enum_name) => {
          Some(args)
        }
        _ => None,
      })
      .collect();
    let count = variants.iter().map(|a| a.len()).max().unwrap_or(0);
    let args = (0..count)
      .map(|i| {
        let mut seen: Vec<Ty> = Vec::new();
        for a in &variants {
          if let Some(t) = a.get(i).filter(|t| !matches!(t, Ty::Generic)) {
            if !seen.contains(t) {
              seen.push(t.clone());
            }
          }
        }
        match seen.len() {
          0 => Ty::Generic,
          1 => seen.pop().expect("one"),
          _ => Ty::union(seen),
        }
      })
      .collect();
    out.push(Shown::Enum(enum_name.to_string(), args));
  }
  out
}

impl Ty {
  /// Whether any part of it isn't known (`[_]`).
  pub fn has_unknown(&self) -> bool {
    match self {
      Ty::Generic => true,
      Ty::Array(ArrayTy::Of(t)) | Ty::Task(t) | Ty::Channel(t) => t.has_unknown(),
      Ty::Map(k, v) => k.has_unknown() || v.has_unknown(),
      Ty::Array(ArrayTy::Elements(ts)) => ts.iter().any(Ty::has_unknown),
      Ty::Union(ts) => ts.iter().any(Ty::has_unknown),
      Ty::Instance(_, ts, _) => ts.iter().any(Ty::has_unknown),
      Ty::Object(Some(fields)) => fields.values().any(Ty::has_unknown),
      Ty::Tuple(es) => es.iter().any(Ty::has_unknown),
      Ty::Function { params, ret } => {
        params.iter().any(Ty::has_unknown) || ret.as_ref().is_some_and(|r| r.has_unknown())
      }
      _ => false,
    }
  }

  /// This type with what `given` says where it isn't known: `(_, i32)`, told a `(string, i32)`.
  pub fn told(&self, given: &Ty) -> Ty {
    match (self, given) {
      (Ty::Generic, _) => given.clone(),
      (Ty::Array(k), Ty::Array(g)) => Ty::array_of(k.element().told(&g.element())),
      (Ty::Tuple(ks), Ty::Tuple(gs)) if ks.len() == gs.len() => {
        Ty::Tuple(ks.iter().zip(gs).map(|(k, g)| k.told(g)).collect())
      }
      (Ty::Object(Some(ks)), Ty::Object(Some(gs))) => Ty::Object(Some(
        ks.iter()
          .map(|(name, k)| {
            let ty = gs.get(name).map_or_else(|| k.clone(), |g| k.told(g));
            (name.clone(), ty)
          })
          .collect(),
      )),
      (Ty::Union(ks), _) => Ty::Union(ks.iter().map(|k| k.told(given)).collect()),
      (Ty::Instance(name, ks, _), _) => {
        let args = ks.iter().enumerate();
        let args = args.map(|(i, k)| k.told_by_all(given.type_arguments(name, i)));
        Ty::Instance(*name, args.collect(), None)
      }
      (Ty::Map(k, v), _) => {
        let given: Vec<(&Ty, &Ty)> = given
          .each()
          .iter()
          .filter_map(|g| match g {
            Ty::Map(k, v) => Some((k.as_ref(), v.as_ref())),
            _ => None,
          })
          .collect();
        Ty::Map(
          Box::new(k.told_by_all(given.iter().map(|g| g.0))),
          Box::new(v.told_by_all(given.iter().map(|g| g.1))),
        )
      }
      (Ty::Task(k), Ty::Task(g)) => Ty::Task(Box::new(k.told(g))),
      (Ty::Channel(k), Ty::Channel(g)) => Ty::Channel(Box::new(k.told(g))),
      (Ty::Function { params, ret }, Ty::Function { params: ps, ret: r })
        if params.len() == ps.len() =>
      {
        Ty::Function {
          params: params.iter().zip(ps).map(|(k, g)| k.told(g)).collect(),
          ret: match (ret, r) {
            (Some(k), Some(g)) => Some(Box::new(k.told(g))),
            _ => ret.clone(),
          },
        }
      }
      // Of several, those that are one (`[_]`, of an `[i32] | string`).
      (_, Ty::Union(gs)) => {
        let alike = |g: &&Ty| std::mem::discriminant(*g) == std::mem::discriminant(self);
        let told: Vec<Ty> = gs.iter().filter(alike).map(|g| self.told(g)).collect();
        match told.is_empty() {
          true => self.clone(),
          false => Ty::union(told),
        }
      }
      _ => self.clone(),
    }
  }

  /// What each of this type's members says that the type argument `at` of `name` is: of an
  /// enum's variant, what any of its variants does, as they have the same type parameters.
  pub fn type_arguments<'t>(&'t self, name: &'t str, at: usize) -> impl Iterator<Item = &'t Ty> {
    let of = |name: &'t str| name.split_once("::").map(|(of, _)| of);
    self.each().iter().filter_map(move |m| match m {
      Ty::Instance(n, args, _) if **n == *name || (of(n).is_some() && of(n) == of(name)) => {
        args.get(at)
      }
      _ => None,
    })
  }

  /// [`Ty::told`] what each of `given`, which are of values that may be here, says together.
  pub fn told_by_all<'t>(&self, given: impl Iterator<Item = &'t Ty>) -> Ty {
    let known: Vec<Ty> = given
      .filter(|g| !matches!(g, Ty::Generic | Ty::Error))
      .cloned()
      .collect();
    match known.len() {
      0 => self.clone(),
      _ => self.told(&Ty::union(known)),
    }
  }

  /// Whether a part of this is what an error gave.
  pub fn has_error(&self) -> bool {
    match self {
      Ty::Error => true,
      Ty::Array(ArrayTy::Of(t)) | Ty::Task(t) | Ty::Channel(t) => t.has_error(),
      Ty::Map(k, v) => k.has_error() || v.has_error(),
      Ty::Array(ArrayTy::Elements(ts)) => ts.iter().any(Ty::has_error),
      Ty::Union(ts) => ts.iter().any(Ty::has_error),
      Ty::Instance(_, ts, _) => ts.iter().any(Ty::has_error),
      Ty::Object(Some(fields)) => fields.values().any(Ty::has_error),
      Ty::Tuple(es) => es.iter().any(Ty::has_error),
      _ => false,
    }
  }

  /// This type as it's written in source, for error messages: a known value as its type
  /// (`string`, not `'a'`), an array literal as `[number | string]`, an object as
  /// `{ x: number }`, a function as `f(number): string`, and a part not known yet as `_`.
  pub fn written(&self) -> Written<'_> {
    Written(self)
  }
}

impl Display for Written<'_> {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self.0 {
      Ty::Number(t, _) => write!(f, "{}", t),
      Ty::String(_) => write!(f, "string"),
      Ty::Bytes(_) => write!(f, "bytes"),
      Ty::Boolean(_) => write!(f, "boolean"),
      Ty::Array(ArrayTy::Elements(elems)) if elems.is_empty() => write!(f, "[]"),
      Ty::Array(ArrayTy::Of(t)) if matches!(**t, Ty::Generic) => write!(f, "array"),
      Ty::Array(a) => match a.element() {
        // A function type's return type would take the rest of the brackets' union.
        e @ Ty::Union(_) => write!(f, "[{}]", e.written()),
        e => write!(f, "[{}]", e.written()),
      },
      Ty::Object(Some(fields)) if fields.is_empty() => write!(f, "{{}}"),
      Ty::Object(Some(fields)) => {
        write!(f, "{{ ")?;
        for (i, (name, ty)) in fields.iter().enumerate() {
          if i > 0 {
            write!(f, ", ")?;
          }
          write!(f, "{}: {}", name, ty.written())?;
        }
        write!(f, " }}")
      }
      Ty::Object(None) => write!(f, "object"),
      Ty::Tuple(es) => write_tuple(f, es, |t| t.written().to_string()),
      Ty::Function { params, ret } => {
        write!(f, "f(")?;
        for (i, p) in params.iter().enumerate() {
          if i > 0 {
            write!(f, ", ")?;
          }
          write!(f, "{}", p.written())?;
        }
        write!(f, ")")?;
        match ret.as_deref() {
          Some(Ty::Void) | None => Ok(()),
          Some(r) => write!(f, ": {}", r.written()),
        }
      }
      Ty::Instance(name, args, _) => write_instance(f, name, args, |t| t.written().to_string()),
      Ty::Trait(name) | Ty::Param(name) => write!(f, "{}", name),
      Ty::Host(lineage) => write!(f, "{}", hir::own_name(&lineage[0])),
      Ty::Task(t) => write!(f, "Task<{}>", t.written()),
      Ty::Channel(t) => write!(f, "Channel<{}>", t.written()),
      Ty::Map(k, v) => match (&**k, &**v) {
        (Ty::Never, Ty::Never) => write!(f, "[:]"),
        (Ty::Generic, Ty::Generic) => write!(f, "Map"),
        (k, v) => write!(f, "Map<{}, {}>", k.written(), v.written()),
      },
      Ty::Union(members) => {
        for (i, shown) in union_shown(members).into_iter().enumerate() {
          if i > 0 {
            write!(f, " | ")?;
          }
          let m = match shown {
            Shown::Enum(name, args) => {
              write_instance(f, &name, &args, |t| t.written().to_string())?;
              continue;
            }
            Shown::Member(m) => m,
          };
          if matches!(m, Ty::Function { .. }) {
            write!(f, "({})", m.written())?;
          } else {
            write!(f, "{}", m.written())?;
          }
        }
        Ok(())
      }
      Ty::Void => write!(f, "no value"),
      Ty::Never => write!(f, "never"),
      Ty::Generic | Ty::Error => write!(f, "_"),
    }
  }
}

/// A tuple's type, `(A, B)`, or `(A,)` with one element.
fn write_tuple(
  f: &mut std::fmt::Formatter<'_>,
  es: &[Ty],
  shown: impl Fn(&Ty) -> String,
) -> std::fmt::Result {
  let parts: Vec<String> = es.iter().map(shown).collect();
  match parts.as_slice() {
    [one] => write!(f, "({},)", one),
    _ => write!(f, "({})", parts.join(", ")),
  }
}

/// Whether `t` holds `number` (any number type) anywhere.
pub fn holds_any_number(t: &Ty) -> bool {
  match t {
    Ty::Number(n, _) => *n == NumTy::Any,
    Ty::Array(ArrayTy::Elements(elts)) => elts.iter().any(holds_any_number),
    Ty::Array(ArrayTy::Of(t)) | Ty::Task(t) => holds_any_number(t),
    Ty::Object(Some(fields)) => fields.values().any(holds_any_number),
    Ty::Instance(_, args, fields) => {
      args.iter().any(holds_any_number)
        || fields
          .as_ref()
          .is_some_and(|f| f.values().any(holds_any_number))
    }
    Ty::Union(members) => members.iter().any(holds_any_number),
    Ty::Map(k, v) => holds_any_number(k) || holds_any_number(v),
    _ => false,
  }
}

/// A number as written in JavaScript and by `print`: `NaN`, `Infinity` and `-Infinity`
/// rather than Rust's `NaN`, `inf` and `-inf`.
pub fn number_text(n: f64) -> String {
  ast::num::float_text(n)
}

/// The type a flexible number becomes when its value is lost: its default (`i32`,
/// `f64`). Others stay as they are, `number` included.
pub fn settled(t: NumTy) -> NumTy {
  match t {
    NumTy::Int | NumTy::Float => t.concrete(),
    t => t,
  }
}

impl Display for Ty {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self {
      Ty::Number(_, Some(n)) => write!(f, "{}", n.text()),
      Ty::String(Some(s)) => write!(f, "'{}'", s),
      Ty::Bytes(Some(b)) => write!(f, "{}", bytes_text(b)),
      Ty::Boolean(Some(b)) => write!(f, "{}", b),
      Ty::Array(ArrayTy::Elements(a)) => {
        write!(f, "[")?;
        for (i, ty) in a.iter().enumerate() {
          write!(f, "{}", ty)?;
          if i < a.len() - 1 {
            write!(f, ", ")?;
          }
        }
        write!(f, "]")
      }
      Ty::Object(Some(o)) if o.is_empty() => write!(f, "{{}}"),
      Ty::Object(Some(o)) => {
        write!(f, "{{ ")?;
        for (i, (key, ty)) in o.iter().enumerate() {
          write!(f, "{}: {}", key, ty)?;
          if i < o.len() - 1 {
            write!(f, ", ")?;
          }
        }
        write!(f, " }}")
      }
      Ty::Function { params, ret } => {
        write!(f, "(")?;
        for (i, ty) in params.iter().enumerate() {
          write!(f, "{}", ty)?;
          if i < params.len() - 1 {
            write!(f, ", ")?;
          }
        }
        write!(f, ") => ")?;
        if let Some(ret) = ret {
          write!(f, "{}", ret)
        } else {
          write!(f, "void")
        }
      }
      Ty::Number(t, None) => write!(f, "{}", t),
      Ty::String(None) => write!(f, "string"),
      Ty::Bytes(None) => write!(f, "bytes"),
      Ty::Boolean(None) => write!(f, "boolean"),
      Ty::Array(ArrayTy::Of(t)) if matches!(**t, Ty::Generic) => write!(f, "array"),
      Ty::Array(ArrayTy::Of(t)) => write!(f, "[{}]", t),
      Ty::Object(None) => write!(f, "object"),
      Ty::Tuple(es) => write_tuple(f, es, |t| t.to_string()),
      Ty::Instance(name, args, _) => write_instance(f, name, args, |t| t.to_string()),
      Ty::Param(name) => write!(f, "{}", name),
      Ty::Trait(name) => write!(f, "{}", name),
      Ty::Host(_) => write!(f, "{}", self.written()),
      Ty::Task(t) => write!(f, "Task<{}>", t),
      Ty::Channel(t) => write!(f, "Channel<{}>", t),
      Ty::Map(..) => write!(f, "{}", self.written()),
      Ty::Union(ms) => {
        for (i, m) in ms.iter().enumerate() {
          if i > 0 {
            write!(f, " | ")?;
          }
          // A function type's return type would take the rest of the union.
          if matches!(m, Ty::Function { .. }) {
            write!(f, "({})", m)?;
          } else {
            write!(f, "{}", m)?;
          }
        }
        Ok(())
      }
      Ty::Void => write!(f, "void"),
      Ty::Never => write!(f, "never"),
      Ty::Generic => write!(f, "generic"),
      Ty::Error => write!(f, "error"),
    }
  }
}

/// `Name`, or `Name<A, B>` with type arguments (`_` for one not known). Arguments are left
/// out when none is known.
fn write_instance(
  f: &mut std::fmt::Formatter<'_>,
  name: &str,
  args: &[Ty],
  show: impl Fn(&Ty) -> String,
) -> std::fmt::Result {
  if args.iter().all(|a| matches!(a, Ty::Generic)) {
    return write!(f, "{}", name);
  }
  let shown: Vec<String> = args
    .iter()
    .map(|a| match a {
      Ty::Generic => "_".to_string(),
      other => show(other),
    })
    .collect();
  write!(f, "{}<{}>", name, shown.join(", "))
}

/// Known bytes as a byte literal would write them: printable ASCII as itself, the rest as
/// escapes (`b"GET\r\n\x00"`).
pub fn bytes_text(bytes: &[u8]) -> String {
  let mut out = String::from("b\"");
  for b in bytes {
    match b {
      b'\n' => out.push_str("\\n"),
      b'\t' => out.push_str("\\t"),
      b'\r' => out.push_str("\\r"),
      b'"' => out.push_str("\\\""),
      b'\\' => out.push_str("\\\\"),
      b'$' => out.push_str("\\$"),
      0x20..=0x7e => out.push(*b as char),
      _ => out.push_str(&format!("\\x{:02x}", b)),
    }
  }
  out.push('"');
  out
}

#[cfg(test)]
mod union_tests {
  use super::*;

  fn atoms() -> Vec<Ty> {
    let instance = |name: &str| Ty::Instance(Name::new(name), Vec::new(), None);
    vec![
      Ty::String(None),
      Ty::Bytes(None),
      Ty::Boolean(None),
      Ty::Void,
      Ty::Trait(Name::new("Area")),
      Ty::Param(Name::new("T")),
      Ty::Param(Name::new("Area")),
      instance("Area"),
      instance("Circle"),
      instance("Square"),
    ]
  }

  /// Every list of up to `len` of `of`.
  fn lists(of: &[Ty], len: usize) -> Vec<Vec<Ty>> {
    let mut all = vec![Vec::new()];
    let mut last = all.clone();
    for _ in 0..len {
      let mut longer = Vec::new();
      for list in &last {
        longer.extend(
          of.iter()
            .map(|t| [&list[..], std::slice::from_ref(t)].concat()),
        );
      }
      last = longer;
      all.extend(last.iter().cloned());
    }
    all
  }

  /// The union of types that only join with themselves is what joining them one by one
  /// gives, in the same order, also when some come in a union.
  #[test]
  fn a_union_of_atoms_is_what_joining_them_gives() {
    let atoms = atoms();
    for members in lists(&atoms, 3) {
      let joined = Ty::union_by_joining(members.clone());
      assert_eq!(Ty::union(members.clone()), joined, "{:?}", members);
      assert_eq!(joined.deconst(), Ty::union_by_joining(joined.members()));
      // The same members with the first two in a union of their own, and all in one.
      if members.len() == 3 {
        let pair = Ty::union_by_joining(members[..2].to_vec());
        let nested = vec![pair, members[2].clone()];
        assert_eq!(Ty::union(nested.clone()), Ty::union_by_joining(nested));
        assert_eq!(
          Ty::union([joined.clone()]),
          Ty::union_by_joining(vec![joined])
        );
      }
    }
  }

  /// Types that aren't atoms are joined as they were: beside an atom, and by themselves.
  #[test]
  fn other_unions_are_joined() {
    let others = [
      Ty::int(1),
      Ty::i32(),
      Ty::String(Some("a".into())),
      Ty::Boolean(Some(true)),
      Ty::Generic,
      Ty::Never,
      Ty::array_elements(Vec::new()),
      Ty::array_of(Ty::String(None)),
      Ty::Instance(Name::new("Box"), vec![Ty::i32()], None),
      Ty::Instance(Name::new("Box"), vec![Ty::Generic], None),
      Ty::Instance(Name::new("Circle"), Vec::new(), None),
      Ty::String(None),
    ];
    for members in lists(&others, 3) {
      let joined = Ty::union_by_joining(members.clone());
      assert_eq!(Ty::union(members.clone()), joined, "{:?}", members);
      if let Ty::Union(ms) = &joined {
        assert_eq!(joined.deconst(), Ty::union_by_joining(ms.to_vec()));
      }
    }
  }
}
