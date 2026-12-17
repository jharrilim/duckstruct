//! Arrays' built-in methods: `length`, `push`, and `join` (an array of strings' elements
//! with `sep` between each two, `""` for none), and `__order`, which the prelude's `sort` and
//! `sort_by` are written with.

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

/// `xs.__order(descending)`: the positions of the elements in order, for an array of numbers
/// or of strings (or `[]`, or of elements not known yet).
pub(super) fn array_order_signature(recv: &Ty) -> Option<Ty> {
  if !matches!(recv, Ty::Array(_)) || !can_be_sorted(&array_element_ty(recv)) {
    return None;
  }
  Some(Ty::Function {
    params: vec![Ty::Boolean(None)],
    ret: Some(Box::new(Ty::array_of(Ty::i32()))),
  })
}

fn can_be_sorted(elem: &Ty) -> bool {
  matches!(
    elem,
    Ty::Number(..) | Ty::String(_) | Ty::Generic | Ty::Never
  )
}

/// The most elements sorted at compile time.
const MOST_SORTED: usize = 1024;

/// The order of elements that are known: the smallest first, or the largest if the argument
/// says so. Equal ones keep their order, and NaN goes last, either way.
pub(super) fn array_order_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let (Ty::Array(ArrayTy::Elements(elems)), Some(Ty::Boolean(Some(descending)))) =
    (recv, args.first())
  else {
    return None;
  };
  if elems.len() > MOST_SORTED {
    return None;
  }
  let numbers: Option<Vec<f64>> = elems
    .iter()
    .map(|e| match e {
      Ty::Number(_, n) => n.map(|n| n.as_f64()),
      _ => None,
    })
    .collect();
  let mut order: Vec<usize> = (0..elems.len()).collect();
  if let Some(xs) = numbers {
    order.sort_by(|&i, &j| {
      let by = xs[i].partial_cmp(&xs[j]);
      let by = by.map(|o| if *descending { o.reverse() } else { o });
      by.unwrap_or_else(|| xs[i].is_nan().cmp(&xs[j].is_nan()))
    });
  } else {
    let texts: Vec<&str> = elems
      .iter()
      .map(|e| match e {
        Ty::String(Some(s)) => Some(&**s),
        _ => None,
      })
      .collect::<Option<_>>()?;
    order.sort_by(|&i, &j| match descending {
      true => texts[j].cmp(texts[i]),
      false => texts[i].cmp(texts[j]),
    });
  }
  let order = order.into_iter().map(|i| Ty::i32_value(i as i128));
  Some(Ty::array_elements(order.collect()))
}
