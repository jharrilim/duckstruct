//! Arrays' built-in methods: `length`, `push`, and `join` (an array of strings' elements
//! with `sep` between each two, `""` for none).

use tycheck::typed_hir::{ArrayTy, Ty};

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
    ret: Some(Box::new(Ty::Number(None))),
  })
}

/// `[a, b, c].length()` collapses to the receiver's static element count even when the
/// individual elements are non-constant (`elems.len()` is known regardless).
pub(super) fn array_length_evaluate(recv: &Ty, _args: &[Ty]) -> Option<Ty> {
  match recv {
    Ty::Array(ArrayTy::Elements(elems)) => Some(Ty::Number(Some(elems.len() as f64))),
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
      let mut out = elems.clone();
      out.push(pushed);
      Some(Ty::array_elements(out))
    }
    Ty::Array(ArrayTy::Of(elem)) => Some(Ty::array_of(elem.join(&pushed).unwrap_or(Ty::Generic))),
    _ => None,
  }
}
