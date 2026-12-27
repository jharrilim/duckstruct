//! `simd`'s types (`f32x8`): a few numbers that a processor works with at once (see
//! docs/design/simd.md). Each is an `opaque struct` of that module, known here by its name, as the
//! prelude's `Ptr` is: it says what the numbers are and how many, which is all there is to one.

use crate::typed_hir::{ArrayTy, Num, NumTy, Ty};

/// What the numbers of the vector type `name` are, and how many: `None` for any other name. `name` is
/// as it's known in a program that `simd` is linked into.
pub fn vector_type(name: &str) -> Option<(NumTy, u32)> {
  own_type(name.strip_prefix("simd/")?)
}

/// [`vector_type`] of a type, if it's that of a vector.
pub fn vector_of(ty: &Ty) -> Option<(NumTy, u32)> {
  match ty {
    Ty::Instance(name, _, _) => vector_type(name),
    _ => None,
  }
}

/// How many answers a mask has, what comparing two vectors gives (`mask8`), where `name` is the type of one.
pub fn mask_type(name: &str) -> Option<u32> {
  own_mask(name.strip_prefix("simd/")?)
}

/// [`mask_type`] of a type, if it's that of a mask.
pub fn mask_of(ty: &Ty) -> Option<u32> {
  match ty {
    Ty::Instance(name, _, _) => mask_type(name),
    _ => None,
  }
}

/// Whether a vector or a mask has a method of this name.
pub fn is_vector_method(name: &str) -> bool {
  !matches!(name, "splat" | "load" | "of") && LEAVES.iter().any(|(leaf, _)| *leaf == name)
}

/// `simd`'s leaves, `__simd_sum` and so on, but for those that make a vector of a type (`__f32x8_splat`), and how many
/// arguments each takes. The first is the vector or the mask.
pub const LEAVES: [(&str, usize); 31] = [
  ("store", 3),
  ("at", 2),
  ("to_array", 1),
  ("mul_add", 3),
  ("sum", 1),
  ("min", 2),
  ("max", 2),
  ("abs", 1),
  ("sqrt", 1),
  ("min_lane", 1),
  ("max_lane", 1),
  ("wrapping_add", 2),
  ("wrapping_sub", 2),
  ("wrapping_mul", 2),
  ("saturating_add", 2),
  ("saturating_sub", 2),
  ("less", 2),
  ("at_most", 2),
  ("same", 2),
  ("low", 1),
  ("high", 1),
  ("join", 2),
  ("interleave", 2),
  ("swizzle", 2),
  ("dot4", 2),
  ("dot2", 2),
  ("lookup", 2),
  ("any", 1),
  ("all", 1),
  ("count", 1),
  ("choose", 3),
];

/// The numbers that `places`, given to `swizzle`, is known to have: `None` if they aren't all.
pub fn known_places(places: &Ty) -> Option<Vec<i64>> {
  let Ty::Array(ArrayTy::Elements(places)) = places else {
    return None;
  };
  let known = places.iter().map(|p| match p {
    Ty::Number(_, Some(Num::Int(n))) => i64::try_from(*n).ok(),
    _ => None,
  });
  known.collect()
}

/// What `simd`'s leaf `name` does, and the type it's of if it's one that makes a vector: `__f32x8_load` is `load` of
/// 8 `f32`s, and `__simd_sum` is `sum` of whatever it's given.
pub fn vector_leaf(name: &str) -> Option<(Option<(NumTy, u32)>, &str)> {
  let (of, op) = name.strip_prefix("__")?.split_once('_')?;
  match of {
    "simd" => Some((None, op)),
    _ => Some((Some(own_type(of)?), op)),
  }
}

/// The name of the type of `count` `num`s in a program that `simd` is linked into: [`vector_type`] the other way.
pub fn vector_item(of: (NumTy, u32)) -> String {
  format!("simd/{}", vector_name(of))
}

/// What `simd` itself calls the type of `count` `num`s.
pub fn vector_name((num, count): (NumTy, u32)) -> String {
  format!("{}x{}", num.name(), count)
}

/// The name of the type of a mask of `count` answers in a program that `simd` is linked into.
pub fn mask_item(count: u32) -> String {
  format!("simd/{}", mask_name(count))
}

/// What `simd` itself calls that.
pub fn mask_name(count: u32) -> String {
  format!("mask{count}")
}

/// The type `name` of `simd`, as the module itself knows it.
pub(crate) fn own_type(name: &str) -> Option<(NumTy, u32)> {
  let (num, count) = name.split_once('x')?;
  Some((NumTy::from_name(num)?, count.parse().ok()?))
}

pub(crate) fn own_mask(name: &str) -> Option<u32> {
  name.strip_prefix("mask")?.parse().ok()
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn a_vector_is_known_by_its_name() {
    assert_eq!(vector_type("simd/f32x8"), Some((NumTy::F32, 8)));
    assert_eq!(vector_type("simd/f64x2"), Some((NumTy::F64, 2)));
    assert_eq!(vector_name((NumTy::F32, 16)), "f32x16");
    assert_eq!(vector_item((NumTy::F32, 16)), "simd/f32x16");
    // Another module's, the program's own, and what isn't a type's name.
    for other in [
      "f32x8",
      "mine/f32x8",
      "simd/f32",
      "simd/x8",
      "simd/f32x",
      "simd/Mask",
    ] {
      assert_eq!(vector_type(other), None, "{other}");
    }
    assert_eq!(
      vector_leaf("__f32x8_load"),
      Some((Some((NumTy::F32, 8)), "load"))
    );
    assert_eq!(vector_leaf("__simd_min_lane"), Some((None, "min_lane")));
    assert_eq!(mask_type("simd/mask8"), Some(8));
    assert_eq!(mask_item(8), "simd/mask8");
    assert_eq!(mask_type("simd/f32x8"), None);
    assert_eq!(mask_type("simd/masks"), None);
    assert!(is_vector_method("choose") && !is_vector_method("load"));
    assert_eq!(vector_leaf("__io_read"), None);
  }
}
