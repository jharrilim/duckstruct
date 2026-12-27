//! Standard library `math` module (`use math::{ pi, Math }`): mathematical constants, and
//! the `Math` trait, which gives numbers their methods.
//!
//! The methods are each platform's own, for speed: a leaf (`__floor`, `__exp`, ...) that
//! JavaScript compiles to `Math.floor`, `Math.exp`, ..., and LLVM to its intrinsics
//! (`llvm.floor.f64`, `llvm.exp.f64`, ...). The exact ones (`floor`, `ceil`, `trunc`,
//! `round`, `round_even`, `abs`, `sqrt`, `fma`) give the same number everywhere, and the checker works
//! them out for known numbers. `exp`, the logarithms, `pow`, `cbrt`, `hypot`, `erf`, `gamma` and the
//! trigonometric and hyperbolic methods can differ between platforms in the last digit, so they're only worked out when the
//! program runs: a program never mixes a value worked out when compiling with one from its
//! platform.
//!
//! The methods' rules: a `nan` in gives `nan` out (or `false`, for the questions), and so
//! does a range that's backwards (`clamp` with `low > high`); `round` rounds halves away
//! from zero. `sqrt`, `ln`, `log2` and `log10` of a negative number are `nan`. `pow`'s
//! special cases are JavaScript's (`**`).
//!
//! `abs`, `sign`, `min`, `max` and `clamp` give a number of the type they're called on
//! (an `i32`'s is an `i32`). The others work in `f64`s, and give a float of the type they're
//! called on, or an `f64` for an integer: `__own(x, y)` is `y` as that type of `x`'s. LLVM's `exp`
//! of an `f32` is written out (`exp.rs`), so that a loop works out many at a time. `erf` and `erfc` are
//! written in Duckstruct (fdlibm's approximations, as Go has them), since JavaScript has neither:
//! arithmetic below 1.25, and `exp` above. So are `gamma` and `ln_gamma` (Cephes' and fdlibm's, as Go has
//! them too), and what's exact without the platform: `remainder`, `ldexp` and `frexp`. JavaScript has no
//! `fma` or rounding of halves to even either: `js/math.js` works them out.

use tycheck::typed_hir::{NumTy, Ty};

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

/// Each constant is written with the digits that give back Rust's `f64` exactly.
///
/// The methods are written as private functions the impl calls: an impl's methods can't
/// call each other yet.
const SOURCE: &str = include_str!("../ds/math.ds");

/// The leaves, and how many numbers each takes: each backend implements them by name.
const LEAVES: [(&str, usize); 32] = [
  ("__floor", 1),
  ("__ceil", 1),
  ("__trunc", 1),
  ("__round", 1),
  ("__abs", 1),
  ("__sqrt", 1),
  ("__exp", 1),
  ("__ln", 1),
  ("__log2", 1),
  ("__log10", 1),
  ("__pow", 2),
  ("__sin", 1),
  ("__cos", 1),
  ("__tan", 1),
  ("__asin", 1),
  ("__acos", 1),
  ("__atan", 1),
  ("__atan2", 2),
  ("__sinh", 1),
  ("__cosh", 1),
  ("__tanh", 1),
  ("__asinh", 1),
  ("__acosh", 1),
  ("__atanh", 1),
  ("__log1p", 1),
  ("__expm1", 1),
  ("__cbrt", 1),
  ("__round_even", 1),
  ("__hypot", 2),
  ("__fma", 3),
  ("__own", 2),
  ("__own_exp", 2),
];

/// The first of those that give a number of the type of their first.
const OWN: usize = 30;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "math",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    leaf(0),
    leaf(1),
    leaf(2),
    leaf(3),
    leaf(4),
    leaf(5),
    leaf(6),
    leaf(7),
    leaf(8),
    leaf(9),
    leaf(10),
    leaf(11),
    leaf(12),
    leaf(13),
    leaf(14),
    leaf(15),
    leaf(16),
    leaf(17),
    leaf(18),
    leaf(19),
    leaf(20),
    leaf(21),
    leaf(22),
    leaf(23),
    leaf(24),
    leaf(25),
    leaf(26),
    leaf(27),
    leaf(28),
    leaf(29),
    leaf(30),
    leaf(31),
  ],
};

const fn leaf(i: usize) -> ExternalDescriptor {
  ExternalDescriptor {
    name: LEAVES[i].0,
    backends: BackendSet::ALL,
    signature: if i >= OWN {
      own_and_number_to_own
    } else {
      match LEAVES[i].1 {
        3 => three_to_number,
        2 => two_to_number,
        _ => one_to_number,
      }
    },
  }
}

fn one_to_number() -> Ty {
  numbers_to_number(1)
}

fn two_to_number() -> Ty {
  numbers_to_number(2)
}

fn three_to_number() -> Ty {
  numbers_to_number(3)
}

fn numbers_to_number(n: usize) -> Ty {
  Ty::Function {
    params: vec![Ty::f64(); n],
    ret: Some(Box::new(Ty::f64())),
  }
}

/// Of a number of any type, and an `f64`. The checker makes it the first one's type if that's a
/// float (see `own_float` there).
fn own_and_number_to_own() -> Ty {
  Ty::Function {
    params: vec![Ty::num(NumTy::Any), Ty::f64()],
    ret: Some(Box::new(Ty::num(NumTy::Any))),
  }
}

#[cfg(test)]
mod tests {
  /// The constant written as `pub let <name> = <digits>`, read as Rust reads it.
  fn written(name: &str) -> f64 {
    let prefix = format!("pub let {} = ", name);
    let line = super::SOURCE
      .lines()
      .find_map(|l| l.strip_prefix(&prefix))
      .unwrap_or_else(|| panic!("no `{}`", name));
    line.parse().unwrap()
  }

  #[test]
  fn constants_are_rusts_exactly() {
    for (name, value) in [
      ("pi", std::f64::consts::PI),
      ("tau", std::f64::consts::TAU),
      ("e", std::f64::consts::E),
      ("ln2", std::f64::consts::LN_2),
      ("ln10", std::f64::consts::LN_10),
      ("sqrt2", std::f64::consts::SQRT_2),
      ("max_finite", f64::MAX),
      ("epsilon", f64::EPSILON),
    ] {
      assert_eq!(written(name).to_bits(), value.to_bits(), "{}", name);
    }
  }
}
