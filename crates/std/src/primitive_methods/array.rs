//! Arrays' built-in methods: `length`, `push`, `set`, and `join` (an array of strings' elements
//! with `sep` between each two, `""` for none), and `__order`, which the prelude's `sort` and
//! `sort_by` are written with.

use tycheck::typed_hir::{ArrayTy, Num, Ty};

/// The type every element of an array receiver has (`Ty::Generic` when unknown or mixed).
fn array_element_ty(recv: &Ty) -> Ty {
  match recv {
    Ty::Array(a) => a.element(),
    _ => Ty::Generic,
  }
}

pub(super) fn array_length_signature(recv: &Ty) -> Option<Ty> {
  if !matches!(recv, Ty::Array(_)) {
    return None;
  }
  Some(Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::i32())),
  })
}

/// `[a, b, c].length()` collapses to the receiver's static element count even when the
/// individual elements are non-constant (`elems.len()` is known regardless).
pub(super) fn array_length_evaluate(recv: &Ty, _args: &[Ty]) -> Option<Ty> {
  match recv {
    Ty::Array(ArrayTy::Elements(elems)) => Some(Ty::i32_value(elems.len() as i128)),
    _ => None,
  }
}

pub(super) fn array_push_signature(recv: &Ty) -> Option<Ty> {
  if !matches!(recv, Ty::Array(_)) {
    return None;
  }
  // The pushed value must fit the element type (anything, when that isn't known).
  let elem = array_element_ty(recv);
  Some(Ty::Function {
    params: vec![elem.clone()],
    // Duckstruct's `.push` returns the array (unlike JS-native `Array.prototype.push`).
    ret: Some(Box::new(Ty::array_of(elem))),
  })
}

/// `xs.set(i, x)`: the array with `x` at `i`. (The index is any integer, as in `xs[i]`: the
/// checker says so as it does there.)
pub(super) fn array_set_signature(recv: &Ty) -> Option<Ty> {
  if !matches!(recv, Ty::Array(_)) {
    return None;
  }
  let elem = array_element_ty(recv);
  Some(Ty::Function {
    params: vec![Ty::Generic, elem.clone()],
    ret: Some(Box::new(Ty::array_of(elem))),
  })
}

/// `[1, 2].set(0, 3)` is `[3, 2]`. Where the length or the index isn't known, it's an array of
/// what the elements and the value both are.
pub(super) fn array_set_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let [at, value] = args else { return None };
  if let (Ty::Array(ArrayTy::Elements(elems)), Ty::Number(_, Some(Num::Int(at)))) = (recv, at) {
    let mut out = elems.to_vec();
    let old = out.get_mut(usize::try_from(*at).ok()?)?;
    // (One of another type leaves an array of the types there were: setting an `Option::None` to
    // an `Option::Some` doesn't make it an array of `Option::Some`s.)
    if old.deconst() == value.deconst() {
      *old = value.clone();
      return Some(Ty::array_elements(out));
    }
  }
  let elem = array_element_ty(recv);
  Some(Ty::array_of(elem.join(value).unwrap_or(Ty::Generic)))
}

/// `xs.__emptied(i)`: the array holding nothing at `i`, where a `set` is to follow. It's for the
/// prelude's `update`: what was there is then held only by whoever read it before.
pub(super) fn array_emptied_signature(recv: &Ty) -> Option<Ty> {
  if !matches!(recv, Ty::Array(_)) {
    return None;
  }
  Some(Ty::Function {
    params: vec![Ty::Generic],
    ret: Some(Box::new(Ty::array_of(array_element_ty(recv)))),
  })
}

pub(super) fn array_join_signature(recv: &Ty) -> Option<Ty> {
  // Strings only (`[]`, and elements not known yet, may be): a number's text is `"" + n`.
  if !matches!(recv, Ty::Array(_))
    || !matches!(
      array_element_ty(recv),
      Ty::String(_) | Ty::Generic | Ty::Never
    )
  {
    return None;
  }
  Some(Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::String(None))),
  })
}

pub(super) fn array_join_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let Some(Ty::String(Some(sep))) = args.first() else {
    return None;
  };
  let Ty::Array(ArrayTy::Elements(elems)) = recv else {
    return None;
  };
  let parts = elems
    .iter()
    .map(|e| match e {
      Ty::String(Some(s)) => Some(&**s),
      _ => None,
    })
    .collect::<Option<Vec<_>>>()?;
  Some(Ty::String(Some(parts.join(sep).into())))
}

/// `[1, 2].push(3)` folds to the constant array `[1, 2, 3]` so codegen can emit a literal.
/// Onto an array whose length isn't known, the result is an array of the elements' type,
/// which pushing onto an array of unknown elements (a `[]` accumulator) decides.
pub(super) fn array_push_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let pushed = args.first().cloned().unwrap_or(Ty::Generic);
  match recv {
    Ty::Array(ArrayTy::Elements(elems)) => {
      let mut out = elems.to_vec();
      out.push(pushed);
      Some(Ty::array_elements(out))
    }
    Ty::Array(ArrayTy::Of(elem)) => Some(Ty::array_of(elem.join(&pushed).unwrap_or(Ty::Generic))),
    _ => None,
  }
}

/// `xs.__order(descending)`: the positions of the elements in order, for an array of keys
/// (or `[]`, or of elements not known yet). A key is a number or a string, or a tuple or an
/// array of them compared part by part (see [`key_shape`]).
pub(super) fn array_order_signature(recv: &Ty) -> Option<Ty> {
  if !matches!(recv, Ty::Array(_)) || key_shape(&array_element_ty(recv)).is_none() {
    return None;
  }
  Some(Ty::Function {
    params: vec![Ty::Boolean(None)],
    ret: Some(Box::new(Ty::array_of(Ty::i32()))),
  })
}

/// `xs.__sorted(descending)`: the elements themselves in the order `__order` gives, for the
/// same arrays. It's its own, as numbers can be sorted without their positions.
pub(super) fn array_sorted_signature(recv: &Ty) -> Option<Ty> {
  array_order_signature(recv)?;
  Some(Ty::Function {
    params: vec![Ty::Boolean(None)],
    ret: Some(Box::new(match recv {
      Ty::Array(ArrayTy::Elements(elems)) if elems.is_empty() => recv.clone(),
      _ => Ty::array_of(array_element_ty(recv)),
    })),
  })
}

/// What a part of a key is: a number, a string, or not known yet.
#[derive(Clone, Copy, PartialEq)]
enum Part {
  Number,
  String,
  Any,
}

/// What keys of a type are, for sorting: one part, a tuple of parts, or an array of parts
/// of one kind. Parts at the same place must be of one kind, as numbers and strings have no
/// order together.
#[derive(Clone, PartialEq)]
enum Shape {
  One(Part),
  Tuple(Vec<Part>),
  Array(Part),
  Any,
}

fn part_kind(ty: &Ty) -> Option<Part> {
  ty.each().iter().try_fold(Part::Any, |kind, member| {
    let this = match member {
      Ty::Number(..) => Part::Number,
      Ty::String(_) => Part::String,
      Ty::Generic | Ty::Never => Part::Any,
      _ => return None,
    };
    both_parts(kind, this)
  })
}

fn both_parts(a: Part, b: Part) -> Option<Part> {
  match (a, b) {
    (Part::Any, x) | (x, Part::Any) => Some(x),
    (x, y) if x == y => Some(x),
    _ => None,
  }
}

fn both_shapes(a: Shape, b: Shape) -> Option<Shape> {
  match (a, b) {
    (Shape::Any, x) | (x, Shape::Any) => Some(x),
    (Shape::One(x), Shape::One(y)) => both_parts(x, y).map(Shape::One),
    (Shape::Array(x), Shape::Array(y)) => both_parts(x, y).map(Shape::Array),
    (Shape::Tuple(x), Shape::Tuple(y)) if x.len() == y.len() => x
      .iter()
      .zip(&y)
      .map(|(a, b)| both_parts(*a, *b))
      .collect::<Option<_>>()
      .map(Shape::Tuple),
    _ => None,
  }
}

/// What keys of type `ty` are, if they can be put in order.
fn key_shape(ty: &Ty) -> Option<Shape> {
  ty.each().iter().try_fold(Shape::Any, |shape, member| {
    let this = match member {
      Ty::Number(..) => Shape::One(Part::Number),
      Ty::String(_) => Shape::One(Part::String),
      Ty::Generic | Ty::Never => Shape::Any,
      Ty::Tuple(parts) if !parts.is_empty() => {
        Shape::Tuple(parts.iter().map(part_kind).collect::<Option<_>>()?)
      }
      Ty::Array(a) => Shape::Array(match a {
        ArrayTy::Elements(es) => es
          .iter()
          .try_fold(Part::Any, |kind, e| both_parts(kind, part_kind(e)?))?,
        ArrayTy::Of(t) => part_kind(t)?,
      }),
      _ => return None,
    };
    both_shapes(shape, this)
  })
}

/// A known key's parts, in order: its one, or a tuple's or an array's.
fn known_parts(key: &Ty) -> Option<Vec<Known<'_>>> {
  fn part(t: &Ty) -> Option<Known<'_>> {
    match t {
      Ty::Number(_, Some(n)) => Some(Known::Number(*n)),
      Ty::String(Some(s)) => Some(Known::String(s)),
      _ => None,
    }
  }
  match key {
    Ty::Tuple(parts) => parts.iter().map(part).collect(),
    Ty::Array(ArrayTy::Elements(es)) => es.iter().map(part).collect(),
    other => part(other).map(|p| vec![p]),
  }
}

enum Known<'a> {
  Number(Num),
  String(&'a str),
}

/// How key `a` goes with `b`: part by part, the first that differs deciding, and one that
/// runs out first being less. `descending` turns that round, except that `nan` goes after
/// any number either way.
fn compare_keys(a: &[Known<'_>], b: &[Known<'_>], descending: bool) -> std::cmp::Ordering {
  use std::cmp::Ordering;
  let way = |o: Ordering| if descending { o.reverse() } else { o };
  for (x, y) in a.iter().zip(b) {
    let by = match (x, y) {
      (Known::Number(x), Known::Number(y)) => match x.compare(*y) {
        Some(o) => way(o),
        None => x.as_f64().is_nan().cmp(&y.as_f64().is_nan()),
      },
      (Known::String(x), Known::String(y)) => way(x.cmp(y)),
      // (The checker keeps parts at one place to one kind.)
      _ => Ordering::Equal,
    };
    if by != Ordering::Equal {
      return by;
    }
  }
  way(a.len().cmp(&b.len()))
}

/// The most elements sorted at compile time.
const MOST_SORTED: usize = 1024;

/// The order of keys that are known: the smallest first, or the largest if the argument
/// says so. Equal ones keep their order, and NaN goes last, either way (see
/// [`compare_keys`]).
pub(super) fn array_order_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let order = known_order(recv, args)?;
  let order = order.into_iter().map(|i| Ty::i32_value(i as i128));
  Some(Ty::array_elements(order.collect()))
}

/// The elements in that order.
pub(super) fn array_sorted_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let order = known_order(recv, args)?;
  let Ty::Array(ArrayTy::Elements(elems)) = recv else {
    return None;
  };
  let sorted = order.into_iter().map(|i| elems[i].clone());
  Some(Ty::array_elements(sorted.collect()))
}

fn known_order(recv: &Ty, args: &[Ty]) -> Option<Vec<usize>> {
  let (Ty::Array(ArrayTy::Elements(elems)), Some(Ty::Boolean(Some(descending)))) =
    (recv, args.first())
  else {
    return None;
  };
  if elems.len() > MOST_SORTED {
    return None;
  }
  let keys: Vec<Vec<Known<'_>>> = elems.iter().map(known_parts).collect::<Option<_>>()?;
  let mut order: Vec<usize> = (0..elems.len()).collect();
  order.sort_by(|&i, &j| compare_keys(&keys[i], &keys[j], *descending));
  Some(order)
}
