//! Built-in methods on primitive types: what each one is (its signature, and its result at
//! compile time when the values are known). Add a method by writing a `signature` (and
//! optionally an `evaluate`) and an entry in `PRIMITIVE_METHODS`, then implementing it in
//! both backends (`tests/builtins.rs` checks they do).

use tycheck::primitive_methods::{PrimitiveMethodDescriptor, PrimitiveReceiverKind};
use tycheck::typed_hir::{ArrayTy, Ty};

/// The type every element of an array receiver has (`Ty::Generic` when unknown or mixed).
fn array_element_ty(recv: &Ty) -> Ty {
  match recv {
    Ty::Array(a) => a.element(),
    _ => Ty::Generic,
  }
}

fn array_length_signature(recv: &Ty) -> Option<Ty> {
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
fn array_length_evaluate(recv: &Ty, _args: &[Ty]) -> Option<Ty> {
  match recv {
    Ty::Array(ArrayTy::Elements(elems)) => Some(Ty::Number(Some(elems.len() as f64))),
    _ => None,
  }
}

fn array_push_signature(recv: &Ty) -> Option<Ty> {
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

/// `[1, 2].push(3)` folds to the constant array `[1, 2, 3]` so codegen can emit a literal.
/// Onto an array whose length isn't known, the result is an array of the elements' type,
/// which pushing onto an array of unknown elements (a `[]` accumulator) decides.
fn array_push_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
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

/// Table passed to `TyCheck::infer_with_modules(..., Some(PRIMITIVE_METHODS))`.
pub static PRIMITIVE_METHODS: &[PrimitiveMethodDescriptor] = &[
  PrimitiveMethodDescriptor {
    receiver: PrimitiveReceiverKind::Array,
    name: "length",
    arity: 0,
    signature: array_length_signature,
    evaluate: Some(array_length_evaluate),
  },
  PrimitiveMethodDescriptor {
    receiver: PrimitiveReceiverKind::Array,
    name: "push",
    arity: 1,
    signature: array_push_signature,
    evaluate: Some(array_push_evaluate),
  },
];
