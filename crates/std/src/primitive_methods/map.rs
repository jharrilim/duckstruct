//! Maps' built-in methods. What's in a map isn't worked out while checking, so nothing is
//! computed here: each `_evaluate` gives a better type than the signature's, at most, for a
//! map whose types its first entries decide (`[:]`). `get` and `update` are the prelude's.

use tycheck::typed_hir::Ty;

/// The types of a map's keys and values.
fn parts(recv: &Ty) -> Option<(&Ty, &Ty)> {
  match recv {
    Ty::Map(key, value) => Some((key, value)),
    _ => None,
  }
}

/// What a parameter for one of `[:]`'s takes: anything, which decides it.
fn open(ty: &Ty) -> Ty {
  match ty {
    Ty::Never => Ty::Generic,
    ty => ty.clone(),
  }
}

/// A part of a map once `given` is put in it: `given`'s type for the first, and any more it
/// tells where the map doesn't know (an `Option::None` there, and then an `Option::Some`).
fn with(ty: &Ty, given: Option<&Ty>) -> Ty {
  match (ty, given) {
    (Ty::Never, Some(given)) => given.deconst(),
    (Ty::Generic, _) | (_, None) => ty.clone(),
    (ty, Some(given)) => ty.join(given).unwrap_or_else(|| ty.clone()),
  }
}

fn function(params: Vec<Ty>, ret: Ty) -> Option<Ty> {
  Some(Ty::Function {
    params,
    ret: Some(Box::new(ret)),
  })
}

/// For a method whose signature says all there is to know of its result.
pub(super) fn unknown(_recv: &Ty, _args: &[Ty]) -> Option<Ty> {
  None
}

/// How many keys it has.
pub(super) fn length_signature(recv: &Ty) -> Option<Ty> {
  parts(recv)?;
  function(vec![], Ty::Number(None))
}

/// Whether it has the key.
pub(super) fn has_signature(recv: &Ty) -> Option<Ty> {
  let (key, _) = parts(recv)?;
  function(vec![open(key)], Ty::Boolean(None))
}

/// `[:]` has no key, which says which way an `if` on this goes.
pub(super) fn has_evaluate(recv: &Ty, _args: &[Ty]) -> Option<Ty> {
  matches!(parts(recv)?.0, Ty::Never).then_some(Ty::Boolean(Some(false)))
}

/// The value at the key, or else the one given.
pub(super) fn get_or_signature(recv: &Ty) -> Option<Ty> {
  let (key, value) = parts(recv)?;
  function(vec![open(key), open(value)], open(value))
}

pub(super) fn get_or_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  Some(with(parts(recv)?.1, args.get(1)))
}

/// The map with the value at the key. A key that's there keeps its place in the order; a new
/// one goes last.
pub(super) fn set_signature(recv: &Ty) -> Option<Ty> {
  let (key, value) = parts(recv)?;
  function(
    vec![open(key), open(value)],
    Ty::map_of(&open(key), &open(value)),
  )
}

pub(super) fn set_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let (key, value) = parts(recv)?;
  Some(Ty::map_of(
    &with(key, args.first()),
    &with(value, args.get(1)),
  ))
}

/// The map without the key.
pub(super) fn remove_signature(recv: &Ty) -> Option<Ty> {
  let (key, _) = parts(recv)?;
  function(vec![open(key)], recv.clone())
}

/// Its keys, in the order they were added.
pub(super) fn keys_signature(recv: &Ty) -> Option<Ty> {
  let (key, _) = parts(recv)?;
  function(vec![], Ty::array_of(open(key)))
}

/// Its values, in the order of their keys.
pub(super) fn values_signature(recv: &Ty) -> Option<Ty> {
  let (_, value) = parts(recv)?;
  function(vec![], Ty::array_of(open(value)))
}

/// Its keys and values, as `{ key, value }`.
pub(super) fn entries_signature(recv: &Ty) -> Option<Ty> {
  let (key, value) = parts(recv)?;
  function(vec![], Ty::array_of(Ty::map_entry(key, value)))
}

/// The map without its hold on the value at the key, which it must have: `update` takes the
/// value out, changes it and sets it, and only then may anything look there. Natively, that
/// makes the value the only one of its kind, to be changed in place.
pub(super) fn emptied_signature(recv: &Ty) -> Option<Ty> {
  let (key, _) = parts(recv)?;
  function(vec![open(key)], recv.clone())
}
