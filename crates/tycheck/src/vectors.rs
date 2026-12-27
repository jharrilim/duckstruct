//! `simd`'s types (`f32x8`): a few numbers that a processor works with at once (see
//! docs/design/simd.md). Each is an `opaque struct` of that module, known here by its name, as the
//! prelude's `Ptr` is: it says what the numbers are and how many, which is all there is to one.

use crate::typed_hir::{NumTy, Ty};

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

/// Whether a vector has a method of this name.
pub fn is_vector_method(name: &str) -> bool {
  matches!(name, "at" | "mul_add" | "store" | "sum")
}

/// The type and the operation that `simd`'s leaf `name` is of: `__f32x8_load` is `load` of 8 `f32`s.
pub fn vector_leaf(name: &str) -> Option<((NumTy, u32), &str)> {
  let (of, op) = name.strip_prefix("__")?.split_once('_')?;
  Some((own_type(of)?, op))
}

/// The name of the type of `count` `num`s in a program that `simd` is linked into: [`vector_type`] the other way.
pub fn vector_item(of: (NumTy, u32)) -> String {
  format!("simd/{}", vector_name(of))
}

/// What `simd` itself calls the type of `count` `num`s.
pub fn vector_name((num, count): (NumTy, u32)) -> String {
  format!("{}x{}", num.name(), count)
}

fn own_type(name: &str) -> Option<(NumTy, u32)> {
  let (num, count) = name.split_once('x')?;
  Some((NumTy::from_name(num)?, count.parse().ok()?))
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
    assert_eq!(vector_leaf("__f32x8_load"), Some(((NumTy::F32, 8), "load")));
    assert_eq!(vector_leaf("__io_read"), None);
  }
}
