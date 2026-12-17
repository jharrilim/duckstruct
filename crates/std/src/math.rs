//! Standard library `math` module (`use math::{ pi, Math }`): mathematical constants, and
//! the `Math` trait, which gives numbers their methods.
//!
//! The methods are each platform's own, for speed: a leaf (`__floor`, `__exp`, ...) that
//! JavaScript compiles to `Math.floor`, `Math.exp`, ..., and LLVM to its intrinsics
//! (`llvm.floor.f64`, `llvm.exp.f64`, ...). The exact ones (`floor`, `ceil`, `trunc`,
//! `round`, `abs`, `sqrt`) give the same number everywhere, and the checker works them out
//! for known numbers. `exp`, `ln`, `log2`, `log10`, `pow` and the trigonometric methods
//! can differ between platforms in the last digit, so they're only worked out when the
//! program runs: a program never mixes a value worked out when compiling with one from its
//! platform.
//!
//! The methods' rules: a `nan` in gives `nan` out (or `false`, for the questions), and so
//! does a range that's backwards (`clamp` with `low > high`); `round` rounds halves away
//! from zero. `sqrt`, `ln`, `log2` and `log10` of a negative number are `nan`. `pow`'s
//! special cases are JavaScript's (`**`).
//!
//! `abs`, `sign`, `min`, `max` and `clamp` give a number of the type they're called on
//! (an `i32`'s is an `i32`); the others work in `f64`s, converting the number they're
//! called on.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

/// Each constant is written with the digits that give back Rust's `f64` exactly.
///
/// The methods are written as private functions the impl calls: an impl's methods can't
/// call each other yet.
const SOURCE: &str = r#"
pub let pi = 3.141592653589793
pub let tau = 6.283185307179586
pub let e = 2.718281828459045
pub let infinity = 1.0 / 0.0
pub let nan = 0.0 / 0.0

pub trait Math {
  f floor(self): f64;
  f ceil(self): f64;
  f trunc(self): f64;
  f round(self): f64;
  f abs(self): number;
  f sign(self): number;
  f min(self, other: number): number;
  f max(self, other: number): number;
  f clamp(self, low: number, high: number): number;
  f is_nan(self): boolean;
  f is_finite(self): boolean;
  f sqrt(self): f64;
  f exp(self): f64;
  f ln(self): f64;
  f pow(self, exponent: f64): f64;
  f log2(self): f64;
  f log10(self): f64;
  f sin(self): f64;
  f cos(self): f64;
  f tan(self): f64;
  f asin(self): f64;
  f acos(self): f64;
  f atan(self): f64;
  f atan2(self, x: f64): f64;
}

impl Math for number {
  f floor(self) = floor_of(self as f64)
  f ceil(self) = ceil_of(self as f64)
  f trunc(self) = trunc_of(self as f64)
  f round(self) = round_of(self as f64)
  f abs(self) = abs_of(self)
  f sign(self) = sign_of(self)
  f min(self, other) = min_of(self, other)
  f max(self, other) = max_of(self, other)
  f clamp(self, low, high) = clamp_of(self, low, high)
  f is_nan(self) = nan_of(self)
  f is_finite(self) = finite_of(self)
  f sqrt(self) = sqrt_of(self as f64)
  f exp(self) = exp_of(self as f64)
  f ln(self) = ln_of(self as f64)
  f pow(self, exponent) = pow_of(self as f64, exponent)
  f log2(self) = log2_of(self as f64)
  f log10(self) = log10_of(self as f64)
  f sin(self) = sin_of(self as f64)
  f cos(self) = cos_of(self as f64)
  f tan(self) = tan_of(self as f64)
  f asin(self) = asin_of(self as f64)
  f acos(self) = acos_of(self as f64)
  f atan(self) = atan_of(self as f64)
  f atan2(self, x) = atan2_of(self as f64, x)
}

f nan_of(x: number) = x != x
f finite_of(x: number) = x - x == 0
f floor_of(x: f64) = __floor(x)
f ceil_of(x: f64) = __ceil(x)
f trunc_of(x: f64) = __trunc(x)
// Halves away from zero: `__round` is only given numbers that aren't negative, where
// JavaScript's `Math.round` (halves up) and LLVM's `llvm.round` agree.
f round_of(x: f64) = if x < 0 { -__round(-x) } else { __round(x) }
// `+ 0` makes `-0.0` `0`; `0 - x` rather than `-x`, which an unsigned type doesn't have
// (and never gets here).
f abs_of(x: number) = if x < 0 { 0 - x } else { x + 0 }
f sign_of(x: number) = if x > 0 { 1 } else if x < 0 { -1 } else if x == 0 { 0 } else { x }
// A `nan` in is the `nan` out: the side that is one.
f min_of(x: number, y: number) = if nan_of(x) { x } else if nan_of(y) { y } else if y < x { y } else { x }
f max_of(x: number, y: number) = if nan_of(x) { x } else if nan_of(y) { y } else if y > x { y } else { x }
// A backwards range is `nan` for floats (`0 / 0`); for integers, dividing by zero stops the
// program.
f clamp_of(x: number, low: number, high: number) =
  if nan_of(x) { x } else if nan_of(low) { low } else if nan_of(high) { high }
  else if low > high { (x - x) / (x - x) }
  else if x < low { low } else if x > high { high } else { x }
f sqrt_of(x: f64) = __sqrt(x)
f exp_of(x: f64) = __exp(x)
f ln_of(x: f64) = __ln(x)
f log2_of(x: f64) = __log2(x)
f log10_of(x: f64) = __log10(x)
f sin_of(x: f64) = __sin(x)
f cos_of(x: f64) = __cos(x)
f tan_of(x: f64) = __tan(x)
f asin_of(x: f64) = __asin(x)
f acos_of(x: f64) = __acos(x)
f atan_of(x: f64) = __atan(x)
// The angle of the point (x, y), with `self` as y: Rust's `y.atan2(x)`, JavaScript's
// `Math.atan2(y, x)`.
f atan2_of(y: f64, x: f64) = __atan2(y, x)
// JavaScript's `**`: C's `pow` (LLVM's) gives 1 for these two, JavaScript `nan`.
f pow_of(x: f64, y: f64) =
  if nan_of(y) || ((x == 1 || x == -1) && (y == infinity || y == -infinity)) { nan }
  else { __pow(x, y) }
"#;

/// The leaves, and how many numbers each takes: each backend implements them by name.
const LEAVES: [(&str, usize); 18] = [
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
];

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
  ],
};

const fn leaf(i: usize) -> ExternalDescriptor {
  ExternalDescriptor {
    name: LEAVES[i].0,
    backends: BackendSet::ALL,
    signature: if LEAVES[i].1 == 2 {
      numbers_to_number
    } else {
      number_to_number
    },
  }
}

fn number_to_number() -> Ty {
  Ty::Function {
    params: vec![Ty::f64()],
    ret: Some(Box::new(Ty::f64())),
  }
}

fn numbers_to_number() -> Ty {
  Ty::Function {
    params: vec![Ty::f64(), Ty::f64()],
    ret: Some(Box::new(Ty::f64())),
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
    ] {
      assert_eq!(written(name).to_bits(), value.to_bits(), "{}", name);
    }
  }
}
