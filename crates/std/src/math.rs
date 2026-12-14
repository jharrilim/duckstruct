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
  f pow(self, exponent: number): number;
  f log2(self): number;
  f log10(self): number;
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
  f pow(self, exponent) = pow_of(self, exponent)
  f log2(self) = log_in(self, false)
  f log10(self) = log_in(self, true)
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

// 2^(2^i), for building powers of two.
let two_1 = 2
let two_2 = 4
let two_4 = 16
let two_8 = 256
let two_16 = 65536
let two_32 = two_16 * two_16
let two_64 = two_32 * two_32
let two_128 = two_64 * two_64
let two_256 = two_128 * two_128
let two_512 = two_256 * two_256

// 2^n for a whole n from 0 to 1023: the product of the 2^(2^i) its binary digits pick.
// Products of powers of two are exact.
f two_to(n: number) = {
  let n0 = n
  let p0 = 1
  let p1 = if n0 >= 512 { p0 * two_512 } else { p0 }
  let n1 = if n0 >= 512 { n0 - 512 } else { n0 }
  let p2 = if n1 >= 256 { p1 * two_256 } else { p1 }
  let n2 = if n1 >= 256 { n1 - 256 } else { n1 }
  let p3 = if n2 >= 128 { p2 * two_128 } else { p2 }
  let n3 = if n2 >= 128 { n2 - 128 } else { n2 }
  let p4 = if n3 >= 64 { p3 * two_64 } else { p3 }
  let n4 = if n3 >= 64 { n3 - 64 } else { n3 }
  let p5 = if n4 >= 32 { p4 * two_32 } else { p4 }
  let n5 = if n4 >= 32 { n4 - 32 } else { n4 }
  let p6 = if n5 >= 16 { p5 * two_16 } else { p5 }
  let n6 = if n5 >= 16 { n5 - 16 } else { n5 }
  let p7 = if n6 >= 8 { p6 * two_8 } else { p6 }
  let n7 = if n6 >= 8 { n6 - 8 } else { n6 }
  let p8 = if n7 >= 4 { p7 * two_4 } else { p7 }
  let n8 = if n7 >= 4 { n7 - 4 } else { n7 }
  let p9 = if n8 >= 2 { p8 * two_2 } else { p8 }
  let n9 = if n8 >= 2 { n8 - 2 } else { n8 }
  let p10 = if n9 >= 1 { p9 * two_1 } else { p9 }
  p10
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

// The whole k with 2^k <= x < 2^(k+1), for a normal positive x: x is brought to [1, 2)
// by the powers 2^(2^i), largest first, counting them. Dividing or multiplying by a power
// of two is exact.
f floor_log2(x: number) = if x >= 1 {
  let a0 = x
  let e0 = 0
  let a1 = if a0 >= two_512 { a0 / two_512 } else { a0 }
  let e1 = if a0 >= two_512 { e0 + 512 } else { e0 }
  let a2 = if a1 >= two_256 { a1 / two_256 } else { a1 }
  let e2 = if a1 >= two_256 { e1 + 256 } else { e1 }
  let a3 = if a2 >= two_128 { a2 / two_128 } else { a2 }
  let e3 = if a2 >= two_128 { e2 + 128 } else { e2 }
  let a4 = if a3 >= two_64 { a3 / two_64 } else { a3 }
  let e4 = if a3 >= two_64 { e3 + 64 } else { e3 }
  let a5 = if a4 >= two_32 { a4 / two_32 } else { a4 }
  let e5 = if a4 >= two_32 { e4 + 32 } else { e4 }
  let a6 = if a5 >= two_16 { a5 / two_16 } else { a5 }
  let e6 = if a5 >= two_16 { e5 + 16 } else { e5 }
  let a7 = if a6 >= two_8 { a6 / two_8 } else { a6 }
  let e7 = if a6 >= two_8 { e6 + 8 } else { e6 }
  let a8 = if a7 >= two_4 { a7 / two_4 } else { a7 }
  let e8 = if a7 >= two_4 { e7 + 4 } else { e7 }
  let a9 = if a8 >= two_2 { a8 / two_2 } else { a8 }
  let e9 = if a8 >= two_2 { e8 + 2 } else { e8 }
  let a10 = if a9 >= two_1 { a9 / two_1 } else { a9 }
  let e10 = if a9 >= two_1 { e9 + 1 } else { e9 }
  e10
} else {
  let a0 = x
  let e0 = 0
  let a1 = if a0 * two_512 < 2 { a0 * two_512 } else { a0 }
  let e1 = if a0 * two_512 < 2 { e0 - 512 } else { e0 }
  let a2 = if a1 * two_256 < 2 { a1 * two_256 } else { a1 }
  let e2 = if a1 * two_256 < 2 { e1 - 256 } else { e1 }
  let a3 = if a2 * two_128 < 2 { a2 * two_128 } else { a2 }
  let e3 = if a2 * two_128 < 2 { e2 - 128 } else { e2 }
  let a4 = if a3 * two_64 < 2 { a3 * two_64 } else { a3 }
  let e4 = if a3 * two_64 < 2 { e3 - 64 } else { e3 }
  let a5 = if a4 * two_32 < 2 { a4 * two_32 } else { a4 }
  let e5 = if a4 * two_32 < 2 { e4 - 32 } else { e4 }
  let a6 = if a5 * two_16 < 2 { a5 * two_16 } else { a5 }
  let e6 = if a5 * two_16 < 2 { e5 - 16 } else { e5 }
  let a7 = if a6 * two_8 < 2 { a6 * two_8 } else { a6 }
  let e7 = if a6 * two_8 < 2 { e6 - 8 } else { e6 }
  let a8 = if a7 * two_4 < 2 { a7 * two_4 } else { a7 }
  let e8 = if a7 * two_4 < 2 { e7 - 4 } else { e7 }
  let a9 = if a8 * two_2 < 2 { a8 * two_2 } else { a8 }
  let e9 = if a8 * two_2 < 2 { e8 - 2 } else { e8 }
  let a10 = if a9 * two_1 < 2 { a9 * two_1 } else { a9 }
  let e10 = if a9 * two_1 < 2 { e9 - 1 } else { e9 }
  e10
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
    let e = floor_log2(n)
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
// log2(x), or log10(x) when `ten` (FreeBSD's log2 and log10, as musl had them): x = 2^k m as
// for ln, ln(m) as hi + lo with hi to 21 significant bits, so the product with 1 / ln 2 or
// 1 / ln 10 keeps extra precision; then k, or k log10(2), added in two parts.
f log_in(x: number, ten: boolean) =
  if nan_of(x) || x < 0 { nan }
  else if x == 0 { 0 - infinity }
  else if x == infinity { x }
  else if x == 1 { 0 }
  else {
    let tiny = x < 1 / two_to(1022)
    let n = if tiny { x * two_to(54) } else { x }
    let e = floor_log2(n)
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
    let hi = high_part(g - hfsq)
    let lo = g - hi - hfsq + s * (hfsq + r)
    if ten {
      let val_hi = hi * 0.4342944818781689
      let y = k * 0.30102999566361177
      let val_lo = k * 0.0000000000003694239077158931 + (lo + hi) * 0.000000000025082946711645275 + lo * 0.4342944818781689
      let sum = y + val_hi
      val_lo + ((y - sum) + val_hi) + sum
    } else {
      let val_hi = hi * 1.4426950407214463
      let val_lo = (lo + hi) * 0.00000000016751713164886512 + lo * 1.4426950407214463
      let sum = k + val_hi
      val_lo + ((k - sum) + val_hi) + sum
    }
  }

// Whether x is negative, -0 included.
f signed_of(x: number) = x < 0 || (x == 0 && 1 / x < 0)

// v with only its top 21 significant bits (fdlibm's SET_LOW_WORD(v, 0): the low 32 of its
// 64 bits cleared). Exact, as `%` is: products of such numbers are exact too.
f high_part(v: number) =
  if v == 0 || nan_of(v) || v - v != 0 { v } else {
    let a = if v < 0 { 0 - v } else { v }
    let e = if a < power_of_two(-1022) { -1022 } else { floor_log2(a) }
    let unit = if e >= -1002 { power_of_two(e - 20) } else { power_of_two(e) / two_to(20) }
    v - v % unit
  }

// 1 when y is an odd whole number, 2 when an even one, 0 otherwise.
f parity_of(y: number) = {
  let ay = if y < 0 { 0 - y } else { y }
  if ay >= 9007199254740992 { 2 }
  else if ay < 1 || trunc_of(y) != y { 0 }
  else if y % 2 == 0 { 2 } else { 1 }
}

// x^y (musl's pow, from fdlibm): log2(|x|) to extra precision as t1 + t2, times y, then 2^z.
f pow_of(x: number, y: number) = {
  let ax = abs_of(x)
  let ay = abs_of(y)
  let negative = signed_of(x)
  let parity = if negative { parity_of(y) } else { 0 }
  if y == 0 { 1 }
  else if x == 1 { 1 }
  else if nan_of(x) || nan_of(y) { nan }
  else if ay == infinity {
    if ax == 1 { 1 }
    else if ax > 1 { if y > 0 { y } else { 0 } }
    else if y < 0 { 0 - y } else { 0 }
  }
  else if ay == 1 { if y < 0 { 1 / x } else { x } }
  else if y == 2 { x * x }
  else if y == 0.5 && x >= 0 && 1 / x > 0 { __sqrt(x) }
  else if ax == 0 || ax == infinity || ax == 1 {
    let z = if y < 0 { 1 / ax } else { ax }
    if negative && ax == 1 && parity == 0 { nan }
    else if negative && parity == 1 { -z } else { z }
  }
  else if negative && parity == 0 { nan }
  else {
    let s = if negative && parity == 1 { -1 } else { 1 }
    if ay >= 2147485696 {
      // |y| is huge: x^y over- or underflows unless x is very near 1.
      if ay >= 18446761665895596000 {
        if ax < 1 { if y < 0 { infinity } else { 0 } } else if y > 0 { infinity } else { 0 }
      }
      else if ax < 0.9999995231628418 { if y < 0 { s * infinity } else { s * 0 } }
      else if ax >= 1.0000009536743164 { if y > 0 { s * infinity } else { s * 0 } }
      else {
        // log2(x) by its series near 1. fdlibm takes ivln2_h * t as exact, but t can have 33
        // significant bits, and the rounding, times a y this large, costs up to hundreds of
        // units in the last place: so t is split, making ivln2_h * t_h exact.
        let t = ax - 1
        let t_h = high_part(t)
        let w = t * t * (0.5 - t * (0.3333333333333333 - t * 0.25))
        let u = 1.4426950216293335 * t_h
        let v = (t - t_h) * 1.4426950216293335 + t * 0.000000019259629911266175 - w * 1.4426950408889634
        let t1 = high_part(u + v)
        pow_finish(y, t1, v - (t1 - u), s)
      }
    } else {
      // |x| = 2^n m, with m from sqrt(3)/2 to sqrt(3); bp is 1 or 1.5, near m.
      let tiny = ax < power_of_two(-1022)
      let a0 = if tiny { ax * 9007199254740992 } else { ax }
      let e = floor_log2(a0)
      let m0 = a0 * power_of_two(0 - e)
      let k = if m0 < 1.224745750427246 { 0 } else if m0 < 1.7320499420166016 { 1 } else { 2 }
      let m = if k == 2 { m0 / 2 } else { m0 }
      let n = e - (if tiny { 53 } else { 0 }) + (if k == 2 { 1 } else { 0 })
      let bp = if k == 1 { 1.5 } else { 1 }
      let dp_h = if k == 1 { 0.5849624872207642 } else { 0 }
      let dp_l = if k == 1 { 0.00000001350039202129749 } else { 0 }
      // ss = s_h + s_l = (m - bp) / (m + bp)
      let u0 = m - bp
      let v0 = 1 / (m + bp)
      let ss = u0 * v0
      let s_h = high_part(ss)
      // t_h: m + bp to 20 bits after its point, from m's top bits.
      let grid = if k == 2 { power_of_two(-20) } else { power_of_two(-19) }
      let t_h0 = m - m % grid + bp
      let t_l0 = m - (t_h0 - bp)
      let s_l = v0 * ((u0 - s_h * t_h0) - s_h * t_l0)
      // log(m / bp)
      let s2 = ss * ss
      let r0 = s2 * s2 * (0.5999999999999946 + s2 * (0.4285714285785502 + s2 * (0.33333332981837743 + s2 * (0.272728123808534 + s2 * (0.23066074577556175 + s2 * 0.20697501780033842)))))
      let r = r0 + s_l * (s_h + ss)
      let sh2 = s_h * s_h
      let t_h = high_part(3 + sh2 + r)
      let t_l = r - ((t_h - 3) - sh2)
      let u = s_h * t_h
      let v = s_l * t_h + t_l * ss
      // 2 / (3 ln 2) (ss + ...) = log2(m / bp)
      let p_h = high_part(u + v)
      let p_l = v - (p_h - u)
      let z_h = 0.9617967009544373 * p_h
      let z_l = -0.000000007028461650952758 * p_h + p_l * 0.9617966939259756 + dp_l
      // log2(|x|) = n + dp_h + z_h + z_l
      let t1 = high_part(((z_h + z_l) + dp_h) + n)
      let t2 = z_l - (((t1 - n) - dp_h) - z_h)
      pow_finish(y, t1, t2, s)
    }
  }
}

// s 2^(y (t1 + t2)), where t1 + t2 is log2(|x|) and s the result's sign.
f pow_finish(y: number, t1: number, t2: number, s: number) = {
  let y1 = high_part(y)
  let p_l = (y - y1) * t1 + y * t2
  let p_h0 = y1 * t1
  let z = p_l + p_h0
  // Past 2^1024, or exactly at it with what's left over above the threshold: overflow.
  if z > 1024 || (z == 1024 && p_l + 0.00000000000000008008566259537294 > z - p_h0) { s * infinity }
  else if z < -1075 || (z == -1075 && p_l <= z - p_h0) { s * 0 }
  else {
    // z = n + p_h + p_l, with n the whole number nearest z.
    let az = if z < 0 { 0 - z } else { z }
    let n = if az >= 0.5000004768371582 { (if z < 0 { -1 } else { 1 }) * trunc_of(az + 0.5) } else { 0 }
    let p_h = p_h0 - n
    let t = high_part(p_l + p_h)
    let u = t * 0.6931471824645996
    let v = (p_l - (t - p_h)) * 0.6931471805599453 + t * -0.000000001904654299957768
    let z1 = u + v
    let w = v - (z1 - u)
    let tt = z1 * z1
    let t1 = z1 - tt * (0.16666666666666602 + tt * (-0.0027777777777015593 + tt * (0.00006613756321437934 + tt * (-0.0000016533902205465252 + tt * 0.000000041381367970572385))))
    let r = (z1 * t1) / (t1 - 2) - (w + z1 * w)
    s * scale(1 - (r - z1), n)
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
