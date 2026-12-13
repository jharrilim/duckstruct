//! Standard library `math` module (`use math::{ pi, Math }`): mathematical constants, and
//! the `Math` trait, which gives numbers their methods. All written in duckstruct, so a call
//! with numbers known when compiling is worked out then, on both backends.
//!
//! The methods' rules: a `nan` in gives `nan` out (or `false`, for the questions), and so
//! does a range that's backwards (`clamp` with `low > high`); `round` rounds halves away
//! from zero. `sqrt` and `ln` of a negative number are `nan`.
//!
//! `exp` and `ln` are fdlibm's (by way of musl), written with `+`, `-`, `*`, `/` and `%`
//! alone, which IEEE 754 rounds exactly: so they give the same bits on both backends and
//! when the checker works them out, and are within one unit in the last place.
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
  f exp(self): number;
  f ln(self): number;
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
  f exp(self) = exp_of(self)
  f ln(self) = ln_of(self)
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

// 2^n for a whole n from 0 to 1023, by halving n: every product is a power of two, so exact.
f two_to(n: number): number =
  if n == 0 { 1 } else {
    let half = two_to(trunc_of(n / 2))
    if n % 2 == 1 { half * half * 2 } else { half * half }
  }

// 2^n for a whole n from -1022 to 1023: exact, as 2^-n's reciprocal is.
f power_of_two(n: number) = if n >= 0 { two_to(n) } else { 1 / two_to(0 - n) }

// x * 2^n, rounded once (musl's scalbn).
f scale(x: number, n: number) = {
  let big = two_to(1023)
  let small = 1 / two_to(1022) * two_to(53)
  if n > 1023 {
    let y = x * big
    let m = n - 1023
    if m > 1023 {
      let m2 = m - 1023
      y * big * power_of_two(if m2 > 1023 { 1023 } else { m2 })
    } else { y * power_of_two(m) }
  } else if n < -1022 {
    let y = x * small
    let m = n + 1022 - 53
    if m < -1022 {
      let m2 = m + 1022 - 53
      y * small * power_of_two(if m2 < -1022 { -1022 } else { m2 })
    } else { y * power_of_two(m) }
  } else { x * power_of_two(n) }
}

// e^x (musl's exp, from fdlibm): x = k ln 2 + r, e^r by a rational approximation.
f exp_of(x: number) = {
  let ln2_hi = 0.6931471803691238
  let ln2_lo = 0.00000000019082149292705877
  let ax = if x < 0 { 0 - x } else { x }
  if nan_of(x) { x }
  else if x > 709.782712893384 { infinity }
  else if x < -745.1332191019411 { 0 }
  else if ax < 0.000000003725293851175593 { 1 + x }
  else {
    let k =
      if ax < 0.3465735912322998 { 0 }
      else if ax >= 1.0397205352783203 {
        trunc_of(1.4426950408889634 * x + (if x < 0 { -0.5 } else { 0.5 }))
      } else if x < 0 { -1 } else { 1 }
    let hi = x - k * ln2_hi
    let lo = k * ln2_lo
    let r = hi - lo
    let rr = r * r
    let c = r - rr * (0.16666666666666602 + rr * (-0.0027777777777015593 + rr * (0.00006613756321437934 + rr * (-0.0000016533902205465252 + rr * 0.000000041381367970572385))))
    let y = 1 + (r * c / (2 - c) - lo + hi)
    if k == 0 { y } else { scale(y, k) }
  }
}

// The whole k with 2^k <= x < 2^(k+1), for a normal positive x, by bisection.
f floor_log2(x: number, low: number, high: number): number =
  if low == high { low } else {
    // The middle, rounded up, so each step narrows the range.
    let sum = low + high + 1
    let mid = if sum % 2 == 0 { sum / 2 } else { (sum - 1) / 2 }
    if x >= power_of_two(mid) { floor_log2(x, mid, high) } else { floor_log2(x, low, mid - 1) }
  }

// The natural logarithm (musl's log, from fdlibm): x = 2^k (1 + g), with 1 + g near 1.
f ln_of(x: number) = {
  let ln2_hi = 0.6931471803691238
  let ln2_lo = 0.00000000019082149292705877
  if nan_of(x) || x < 0 { nan }
  else if x == 0 { 0 - infinity }
  else if x == infinity { x }
  else if x == 1 { 0 }
  else {
    // A subnormal x is scaled up first.
    let tiny = x < 1 / two_to(1022)
    let n = if tiny { x * two_to(54) } else { x }
    let e = floor_log2(n, -1022, 1023)
    let m0 = n * power_of_two(0 - e)
    let wide = m0 >= 1.4142131805419922
    let m = if wide { m0 / 2 } else { m0 }
    let k = (if wide { e + 1 } else { e }) - (if tiny { 54 } else { 0 })
    let g = m - 1
    let hfsq = 0.5 * g * g
    let s = g / (2 + g)
    let z = s * s
    let w = z * z
    let t1 = w * (0.3999999999940942 + w * (0.22222198432149784 + w * 0.15313837699209373))
    let t2 = z * (0.6666666666666735 + w * (0.2857142874366239 + w * (0.1818357216161805 + w * 0.14798198605116586)))
    let r = t2 + t1
    s * (hfsq + r) + k * ln2_lo - hfsq + g + k * ln2_hi
  }
}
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
