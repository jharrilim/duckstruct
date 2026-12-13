//! Standard library `math` module (`use math::{ pi, Math }`): mathematical constants, and
//! the `Math` trait, which gives numbers their methods. All written in duckstruct, so a call
//! with numbers known when compiling is worked out then, on both backends.
//!
//! The methods' rules: a `nan` in gives `nan` out (or `false`, for the questions), and so
//! does a range that's backwards (`clamp` with `low > high`); `round` rounds halves away
//! from zero. `sqrt` of a negative number is `nan`.
//!
//! Where duckstruct can't express a calculation, the source calls a leaf each backend
//! implements by name (`__sqrt`), and the checker works out for known numbers.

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
pub let infinity = 1 / 0
pub let nan = 0 / 0

pub trait Math {
  f floor(self): number;
  f ceil(self): number;
  f trunc(self): number;
  f round(self): number;
  f abs(self): number;
  f sign(self): number;
  f min(self, other: number): number;
  f max(self, other: number): number;
  f clamp(self, low: number, high: number): number;
  f is_nan(self): boolean;
  f is_finite(self): boolean;
  f sqrt(self): number;
}

impl Math for number {
  f floor(self) = floor_of(self)
  f ceil(self) = ceil_of(self)
  f trunc(self) = trunc_of(self)
  f round(self) = round_of(self)
  f abs(self) = abs_of(self)
  f sign(self) = sign_of(self)
  f min(self, other) = min_of(self, other)
  f max(self, other) = max_of(self, other)
  f clamp(self, low, high) = clamp_of(self, low, high)
  f is_nan(self) = nan_of(self)
  f is_finite(self) = finite_of(self)
  f sqrt(self) = sqrt_of(self)
}

f nan_of(x: number) = x != x
f finite_of(x: number) = x - x == 0
f trunc_of(x: number) = if finite_of(x) { x - x % 1 } else { x }
f floor_of(x: number) = {
  let t = trunc_of(x)
  if x < t { t - 1 } else { t }
}
f ceil_of(x: number) = {
  let t = trunc_of(x)
  if x > t { t + 1 } else { t }
}
f round_of(x: number) = {
  let t = trunc_of(x)
  let d = x - t
  if d >= 0.5 { t + 1 } else if d <= -0.5 { t - 1 } else { t }
}
f abs_of(x: number) = if x <= 0 { 0 - x } else { x }
f sign_of(x: number) = if x > 0 { 1 } else if x < 0 { -1 } else if x == 0 { 0 } else { x }
f min_of(x: number, y: number) = if nan_of(x) || nan_of(y) { nan } else if y < x { y } else { x }
f max_of(x: number, y: number) = if nan_of(x) || nan_of(y) { nan } else if y > x { y } else { x }
f clamp_of(x: number, low: number, high: number) =
  if nan_of(x) || nan_of(low) || nan_of(high) || low > high { nan }
  else if x < low { low } else if x > high { high } else { x }
f sqrt_of(x: number) = __sqrt(x)
"#;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "math",
  source: SOURCE,
  globals: &[],
  externals: &[ExternalDescriptor {
    name: "__sqrt",
    backends: BackendSet::ALL,
    signature: number_to_number,
  }],
};

fn number_to_number() -> Ty {
  Ty::Function {
    params: vec![Ty::Number(None)],
    ret: Some(Box::new(Ty::Number(None))),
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
