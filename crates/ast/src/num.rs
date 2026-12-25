//! Number types (`i32`, `u8`, `f64`, ...), number values and the arithmetic on them, shared
//! by the checker, which works values out while compiling, and the code generators. See
//! `docs/design/numeric-types.md`.

use std::fmt::Display;

/// Whether a literal without a suffix and without a fraction (`5`) is a flexible integer.
/// Off, it's a flexible decimal, as every number was before number types.
pub const PLAIN_INTEGERS: bool = true;

/// The type of a number.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum NumTy {
  I8,
  I16,
  I32,
  I64,
  U8,
  U16,
  U32,
  U64,
  /// IEEE 754 half precision: 5 bits of exponent, 10 of fraction.
  F16,
  /// bfloat16: an `f32`'s 8 bits of exponent, and 7 of fraction.
  BF16,
  F32,
  F64,
  /// A literal integer without a suffix (`5`): it becomes the number type of what it
  /// meets, or an `i32`. Only a known value has it.
  Int,
  /// A literal decimal without a suffix (`2.5`): it becomes the float type of what it
  /// meets, or an `f64`. Only a known value has it.
  Float,
  /// `number`: any number type, as a parameter's or a field's written type.
  Any,
}

/// The concrete number types, in the order they're listed to people.
pub const NUM_TYS: [NumTy; 12] = [
  NumTy::I8,
  NumTy::I16,
  NumTy::I32,
  NumTy::I64,
  NumTy::U8,
  NumTy::U16,
  NumTy::U32,
  NumTy::U64,
  NumTy::F16,
  NumTy::BF16,
  NumTy::F32,
  NumTy::F64,
];

impl NumTy {
  /// The type named `name` (`i32`), or `number` for any. `None` for other names.
  pub fn from_name(name: &str) -> Option<NumTy> {
    Some(match name {
      "number" => NumTy::Any,
      _ => *NUM_TYS.iter().find(|t| t.name() == name)?,
    })
  }

  /// How it's written: `i32`, or `number` for the flexible ones and any.
  pub fn name(self) -> &'static str {
    match self {
      NumTy::I8 => "i8",
      NumTy::I16 => "i16",
      NumTy::I32 => "i32",
      NumTy::I64 => "i64",
      NumTy::U8 => "u8",
      NumTy::U16 => "u16",
      NumTy::U32 => "u32",
      NumTy::U64 => "u64",
      NumTy::F16 => "f16",
      NumTy::BF16 => "bf16",
      NumTy::F32 => "f32",
      NumTy::F64 => "f64",
      NumTy::Int | NumTy::Float | NumTy::Any => "number",
    }
  }

  /// The type it is when nothing decided another: `i32` for a flexible integer, `f64` for
  /// a flexible decimal or any number, itself otherwise.
  pub fn concrete(self) -> NumTy {
    match self {
      NumTy::Int => NumTy::I32,
      NumTy::Float | NumTy::Any => NumTy::F64,
      t => t,
    }
  }

  pub fn is_flexible(self) -> bool {
    matches!(self, NumTy::Int | NumTy::Float)
  }

  /// Whether it holds whole numbers: an integer type, or a flexible integer.
  pub fn is_int(self) -> bool {
    !matches!(
      self,
      NumTy::F16 | NumTy::BF16 | NumTy::F32 | NumTy::F64 | NumTy::Float | NumTy::Any
    )
  }

  pub fn is_float(self) -> bool {
    matches!(
      self,
      NumTy::F16 | NumTy::BF16 | NumTy::F32 | NumTy::F64 | NumTy::Float
    )
  }

  pub fn is_signed(self) -> bool {
    !matches!(self, NumTy::U8 | NumTy::U16 | NumTy::U32 | NumTy::U64)
  }

  /// The width in bits of a concrete type (a flexible one's default's).
  pub fn bits(self) -> u32 {
    match self.concrete() {
      NumTy::I8 | NumTy::U8 => 8,
      NumTy::I16 | NumTy::U16 | NumTy::F16 | NumTy::BF16 => 16,
      NumTy::I32 | NumTy::U32 | NumTy::F32 => 32,
      _ => 64,
    }
  }

  /// The smallest and largest values an integer type holds. A flexible integer holds any
  /// value one of the integer types does.
  pub fn int_range(self) -> (i128, i128) {
    match self {
      NumTy::Int => (i64::MIN as i128, u64::MAX as i128),
      t if t.is_signed() => {
        let b = t.bits();
        (-(1i128 << (b - 1)), (1i128 << (b - 1)) - 1)
      }
      t => (0, (1i128 << t.bits()) - 1),
    }
  }

  /// Whether this type can take a value of type `from` without `as`: the same type, or
  /// `from` a flexible value this type can be (an integer any number type, a decimal any
  /// float type), or this type any number.
  pub fn takes(self, from: NumTy) -> bool {
    self == from
      || self == NumTy::Any
      || (from == NumTy::Int && self != NumTy::Float)
      || (from == NumTy::Float && self.is_float())
  }

  /// The type two operands of types `self` and `other` are worked out in: the same type,
  /// a flexible one becoming the other's, a flexible integer and decimal a flexible
  /// decimal. `None` when they don't mix (`i32` and `f64`).
  pub fn meet(self, other: NumTy) -> Option<NumTy> {
    if self == other {
      return Some(self);
    }
    match (self, other) {
      (NumTy::Int, NumTy::Float) | (NumTy::Float, NumTy::Int) => Some(NumTy::Float),
      (NumTy::Any, _) | (_, NumTy::Any) => Some(NumTy::Any),
      (a, b) if a.takes(b) => Some(a),
      (a, b) if b.takes(a) => Some(b),
      _ => None,
    }
  }
}

impl Display for NumTy {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    f.write_str(self.name())
  }
}

/// The type a number of type `t` with value `v` is once it can't stay flexible: a
/// flexible integer is an `i32`, or the first of `i64` and `u64` that holds its value; a
/// flexible decimal an `f64`. Others stay as they are, `number` included.
pub fn settle(t: NumTy, v: Option<Num>) -> NumTy {
  match (t, v) {
    (NumTy::Int, Some(v)) => [NumTy::I32, NumTy::I64, NumTy::U64]
      .into_iter()
      .find(|t| v.fit(*t).is_some())
      .unwrap_or(NumTy::I32),
    (NumTy::Int | NumTy::Float, _) => t.concrete(),
    (t, _) => t,
  }
}

/// The type flexible integers with these values are together (an array's elements, the
/// branches of an `if`): the first of `i32`, `i64` and `u64` that holds every one. An `i64`
/// when none does (`-1` beside `u64`'s largest), which the one it can't hold is reported for.
pub fn settle_together(values: impl IntoIterator<Item = Num> + Clone) -> NumTy {
  [NumTy::I32, NumTy::I64, NumTy::U64]
    .into_iter()
    .find(|t| values.clone().into_iter().all(|v| v.fit(*t).is_some()))
    .unwrap_or(NumTy::I64)
}

/// `x` rounded to a float with `precision` bits of significand (its leading 1 included)
/// and exponents from `min_exp` to `max_exp`, to the nearest, ties to even, as IEEE 754
/// rounds: below the smallest normal number it's to a multiple of the smallest subnormal
/// one, and from halfway past the largest finite number up it's an infinity. One rounding
/// from the `f64`, never two (through an `f32`, say), which can differ at a tie. The
/// JavaScript runtime's `roundFloat` is the same.
pub fn round_float(x: f64, precision: i32, min_exp: i32, max_exp: i32) -> f64 {
  if !x.is_finite() || x == 0.0 {
    return x;
  }
  let a = x.abs();
  let mut e = a.log2().floor() as i32;
  if 2f64.powi(e) > a {
    e -= 1;
  } else if 2f64.powi(e + 1) <= a {
    e += 1;
  }
  let e = e.max(min_exp);
  // The distance between neighbouring values at that exponent; `a / q` is exact.
  let q = 2f64.powi(e - precision + 1);
  let r = a / q;
  let whole = r.floor();
  let n = match (r - whole).partial_cmp(&0.5) {
    Some(std::cmp::Ordering::Less) => whole,
    Some(std::cmp::Ordering::Greater) => whole + 1.0,
    _ if whole % 2.0 == 0.0 => whole,
    _ => whole + 1.0,
  };
  let y = n * q;
  let y = if y >= 2f64.powi(max_exp + 1) {
    f64::INFINITY
  } else {
    y
  };
  y.copysign(x)
}

/// A number's value: whole for the integer types, a float for the others (an `f32`'s
/// rounded to what an `f32` holds). Equal as numbers: `1` is `1.0`.
#[derive(Clone, Copy, Debug)]
pub enum Num {
  Int(i128),
  Float(f64),
}

/// Why arithmetic has no value.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NumError {
  /// The result doesn't fit its type.
  Overflow,
  /// An integer divided by zero (`/` or `%`).
  DivideByZero,
  /// A shift by a negative amount, or by at least the left side's width in bits.
  ShiftAmount,
  /// A bitwise operator on a float.
  NotInteger,
}

/// An arithmetic operator on two numbers.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Arith {
  Add,
  Sub,
  Mul,
  Div,
  Rem,
  BitAnd,
  BitOr,
  BitXor,
  /// `<<`: `ty` is the left side's type, and the right side may be any integer.
  Shl,
  /// `>>`: arithmetic for a signed type, logical for an unsigned one.
  Shr,
}

impl Arith {
  pub fn is_bitwise(self) -> bool {
    matches!(
      self,
      Arith::BitAnd | Arith::BitOr | Arith::BitXor | Arith::Shl | Arith::Shr
    )
  }

  pub fn is_shift(self) -> bool {
    matches!(self, Arith::Shl | Arith::Shr)
  }
}

/// How far a value of type `ty` may be shifted: less than its width in bits, or than 64
/// for a flexible integer, whose value must then fit some integer type.
pub fn shift_limit(ty: NumTy) -> i128 {
  if ty == NumTy::Int {
    64
  } else {
    ty.bits() as i128
  }
}

impl PartialEq for Num {
  fn eq(&self, other: &Num) -> bool {
    match (self, other) {
      (Num::Int(a), Num::Int(b)) => a == b,
      (a, b) => a.as_f64() == b.as_f64(),
    }
  }
}

impl Num {
  pub fn as_f64(self) -> f64 {
    match self {
      Num::Int(i) => i as f64,
      Num::Float(f) => f,
    }
  }

  /// How it goes with `other`, by their exact values: a whole number isn't rounded to a
  /// float to compare it, as one beyond 2^53 may not be a float. `None` when either is NaN.
  pub fn compare(self, other: Num) -> Option<std::cmp::Ordering> {
    use std::cmp::Ordering;
    match (self, other) {
      (Num::Int(a), Num::Int(b)) => Some(a.cmp(&b)),
      (Num::Float(a), Num::Float(b)) => a.partial_cmp(&b),
      (Num::Float(_), Num::Int(_)) => other.compare(self).map(Ordering::reverse),
      (Num::Int(a), Num::Float(b)) => {
        if b.is_nan() {
          return None;
        }
        // (A float beyond an `i128` becomes the nearest one, which no integer type reaches.)
        let whole = b.trunc();
        a.cmp(&(whole as i128))
          .then_with(|| whole.total_cmp(&b))
          .into()
      }
    }
  }

  /// Whether it isn't zero, as a condition reads it.
  pub fn truthy(self) -> bool {
    match self {
      Num::Int(i) => i != 0,
      Num::Float(f) => f != 0.0,
    }
  }

  /// This value, written as type `ty` holds it: an `f32`'s rounded, an integer checked
  /// to fit. `None` when it doesn't fit or isn't whole for an integer type.
  pub fn fit(self, ty: NumTy) -> Option<Num> {
    if ty.is_int() {
      let i = match self {
        Num::Int(i) => i,
        Num::Float(_) => return None,
      };
      let (lo, hi) = ty.int_range();
      (lo..=hi).contains(&i).then_some(Num::Int(i))
    } else {
      Some(Num::Float(Self::rounded(self.as_f64(), ty)))
    }
  }

  fn rounded(f: f64, ty: NumTy) -> f64 {
    match ty {
      NumTy::F32 => f as f32 as f64,
      NumTy::F16 => round_float(f, 11, -14, 15),
      NumTy::BF16 => round_float(f, 8, -126, 127),
      _ => f,
    }
  }

  /// `self op other`, both of type `ty` (what `NumTy::meet` gave for their types).
  pub fn arith(self, op: Arith, other: Num, ty: NumTy) -> Result<Num, NumError> {
    if op.is_bitwise() {
      return self.bitwise(op, other, ty);
    }
    if !ty.is_int() {
      let (a, b) = (self.as_f64(), other.as_f64());
      let r = match op {
        Arith::Add => a + b,
        Arith::Sub => a - b,
        Arith::Mul => a * b,
        Arith::Div => a / b,
        Arith::Rem => a % b,
        _ => unreachable!("bitwise operators are worked out by `bitwise`"),
      };
      return Ok(Num::Float(Self::rounded(r, ty)));
    }
    let (Num::Int(a), Num::Int(b)) = (self, other) else {
      return Err(NumError::Overflow);
    };
    let r = match op {
      Arith::Add => a.checked_add(b),
      Arith::Sub => a.checked_sub(b),
      Arith::Mul => a.checked_mul(b),
      // Truncating toward zero, and `%` with the left side's sign, as `i128`'s do.
      Arith::Div | Arith::Rem if b == 0 => return Err(NumError::DivideByZero),
      Arith::Div => a.checked_div(b),
      Arith::Rem => a.checked_rem(b),
      _ => unreachable!("bitwise operators are worked out by `bitwise`"),
    }
    .ok_or(NumError::Overflow)?;
    Num::Int(r).fit(ty).ok_or(NumError::Overflow)
  }

  /// `self op other` for a bitwise operator: `&`, `|` and `^` on two values of type `ty`,
  /// whose results always fit it (a negative value is its two's complement); a shift of
  /// a value of type `ty` by any integer, the bits shifted past its width dropped.
  fn bitwise(self, op: Arith, other: Num, ty: NumTy) -> Result<Num, NumError> {
    let (Num::Int(a), Num::Int(b)) = (self, other) else {
      return Err(NumError::NotInteger);
    };
    if !ty.is_int() {
      return Err(NumError::NotInteger);
    }
    if op.is_shift() && !(0..shift_limit(ty)).contains(&b) {
      return Err(NumError::ShiftAmount);
    }
    let r = match op {
      Arith::BitAnd => a & b,
      Arith::BitOr => a | b,
      Arith::BitXor => a ^ b,
      // A flexible integer keeps every bit: it's an overflow when no type holds it.
      Arith::Shl if ty == NumTy::Int => {
        return a
          .checked_mul(1i128 << b)
          .and_then(|r| Num::Int(r).fit(ty))
          .ok_or(NumError::Overflow)
      }
      Arith::Shl => return Ok(Num::Int(((a as u128) << b) as i128).cast(ty)),
      // An `i128` keeps the sign, and an unsigned value is never negative.
      Arith::Shr => a >> b,
      _ => unreachable!("not a bitwise operator"),
    };
    Ok(Num::Int(r))
  }

  /// `!self` for an integer of type `ty`: every bit flipped. A flexible integer is worked
  /// out as a signed one, so `~0` is -1.
  pub fn bit_not(self, ty: NumTy) -> Result<Num, NumError> {
    match self {
      Num::Int(i) if ty.is_int() => {
        Ok(Num::Int(!i).cast(if ty == NumTy::Int { NumTy::I64 } else { ty }))
      }
      _ => Err(NumError::NotInteger),
    }
  }

  /// `-self`, of type `ty`.
  pub fn neg(self, ty: NumTy) -> Result<Num, NumError> {
    match self {
      Num::Float(f) => Ok(Num::Float(-f)),
      Num::Int(i) => Num::Int(-i).fit(ty).ok_or(NumError::Overflow),
    }
  }

  /// `self as to`, `self` being of type `from`, as Rust's `as` works it out: a float to an
  /// integer truncates and saturates (`NaN` is 0), an integer to a narrower one wraps.
  pub fn cast(self, to: NumTy) -> Num {
    let to = to.concrete();
    if !to.is_int() {
      return Num::Float(Self::rounded(self.as_f64(), to));
    }
    let (lo, hi) = to.int_range();
    match self {
      Num::Float(f) if f.is_nan() => Num::Int(0),
      Num::Float(f) => {
        let t = f.trunc();
        Num::Int(if t <= lo as f64 {
          lo
        } else if t >= hi as f64 {
          hi
        } else {
          t as i128
        })
      }
      Num::Int(i) => {
        let bits = to.bits();
        let modulus = 1i128 << bits;
        let mut w = i.rem_euclid(modulus);
        if to.is_signed() && w > hi {
          w -= modulus;
        }
        Num::Int(w)
      }
    }
  }

  /// How the program writes it: an integer as one, a float as JavaScript does (`NaN`,
  /// `Infinity`, `-Infinity`, and `3` for 3.0).
  pub fn text(self) -> String {
    match self {
      Num::Int(i) => i.to_string(),
      Num::Float(n) => float_text(n),
    }
  }
}

/// A float as written in JavaScript and by `print`: `NaN`, `Infinity` and `-Infinity` by
/// those names, others as Rust writes them.
pub fn float_text(n: f64) -> String {
  if n.is_nan() {
    "NaN".to_string()
  } else if n.is_infinite() {
    if n > 0.0 { "Infinity" } else { "-Infinity" }.to_string()
  } else {
    n.to_string()
  }
}

/// What's wrong in a number literal.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum NumProblem {
  /// A suffix that isn't a number type (`5x`).
  UnknownSuffix(String),
  /// An integer type's suffix on a decimal (`1.5i32`).
  IntSuffixOnDecimal(NumTy),
  /// A value its type can't hold (`300u8`).
  OutOfRange(NumTy),
  /// A float past the largest its type holds (`1e400`, `1e39f32`), which would be infinity.
  TooLarge(NumTy),
  /// A `0x` or `0b` literal with no digits, a digit its base doesn't have (`0b12`), or
  /// something other than an integer type after its digits: the base, 16 or 2.
  BadRadix(u32),
}

/// A `0x` or `0b` literal's base and what follows the prefix.
fn radix_prefix(text: &str) -> Option<(u32, &str)> {
  if let Some(rest) = text.strip_prefix("0x") {
    Some((16, rest))
  } else {
    text.strip_prefix("0b").map(|rest| (2, rest))
  }
}

/// A `0x` or `0b` literal's digits (without separators) and suffix.
fn radix_parts(rest: &str, radix: u32) -> (String, &str) {
  let split = rest
    .char_indices()
    .find(|(_, c)| !(c.is_digit(radix) || *c == '_'))
    .map(|(i, _)| i)
    .unwrap_or(rest.len());
  let (digits, suffix) = rest.split_at(split);
  (digits.chars().filter(|c| *c != '_').collect(), suffix)
}

/// An integer literal's value without its suffix or a `-` in front (`0x80` of `-0x80i8`):
/// what the `-` may make fit its type.
pub fn literal_magnitude(text: &str) -> Option<i128> {
  if let Some((radix, rest)) = radix_prefix(text) {
    return i128::from_str_radix(&radix_parts(rest, radix).0, radix).ok();
  }
  let digits: String = text
    .chars()
    .take_while(|c| c.is_ascii_digit() || *c == '_')
    .filter(|c| *c != '_')
    .collect();
  digits.parse::<i128>().ok()
}

/// Where a decimal literal's suffix starts, after its digits and its exponent if it has one.
fn suffix_start(text: &str) -> usize {
  let letter = |s: &str| s.find(|c: char| c.is_ascii_alphabetic());
  let Some(at) = letter(text) else {
    return text.len();
  };
  let power = text[at..].strip_prefix(['e', 'E']).unwrap_or_default();
  let digits = power.strip_prefix(['+', '-']).unwrap_or(power);
  if !digits.starts_with(|c: char| c.is_ascii_digit()) {
    return at;
  }
  let digits_at = text.len() - digits.len();
  letter(digits).map_or(text.len(), |end| digits_at + end)
}

/// A number literal's text (`1_000u16`, `2.5`, `1e30`) as its value and type: a suffix's type, or
/// a flexible integer or decimal.
pub fn parse_literal(text: &str) -> Result<(Num, NumTy), NumProblem> {
  // `0xff`, `0b1010_0000u8`: whole numbers written in base 16 or 2.
  if let Some((radix, rest)) = radix_prefix(text) {
    let (digits, suffix) = radix_parts(rest, radix);
    let ty = match suffix {
      "" => NumTy::Int,
      s => match NumTy::from_name(s) {
        Some(t) if t.is_int() && t != NumTy::Any => t,
        _ => return Err(NumProblem::BadRadix(radix)),
      },
    };
    if digits.is_empty() {
      return Err(NumProblem::BadRadix(radix));
    }
    // Too many digits for an `i128` is out of range for every type.
    let value = Num::Int(i128::from_str_radix(&digits, radix).unwrap_or(i128::MAX));
    let value = value.fit(ty).ok_or(NumProblem::OutOfRange(ty))?;
    return Ok((value, ty));
  }
  let (digits, suffix) = text.split_at(suffix_start(text));
  let digits: String = digits.chars().filter(|c| *c != '_').collect();
  let decimal = digits.contains(['.', 'e', 'E']);
  let ty = if suffix.is_empty() {
    if decimal || !PLAIN_INTEGERS {
      NumTy::Float
    } else {
      NumTy::Int
    }
  } else {
    match NumTy::from_name(suffix) {
      Some(t) if t != NumTy::Any => t,
      _ => return Err(NumProblem::UnknownSuffix(suffix.to_string())),
    }
  };
  if decimal && ty.is_int() {
    return Err(NumProblem::IntSuffixOnDecimal(ty));
  }
  let value = if ty.is_int() {
    // Too many digits for an `i128` is out of range for every type.
    Num::Int(digits.parse::<i128>().unwrap_or(i128::MAX))
  } else {
    Num::Float(digits.parse::<f64>().unwrap_or(f64::NAN))
  };
  let value = value.fit(ty).ok_or(NumProblem::OutOfRange(ty))?;
  if matches!(value, Num::Float(x) if x.is_infinite()) {
    return Err(NumProblem::TooLarge(ty));
  }
  Ok((value, ty))
}

#[cfg(test)]
mod tests {

  #[test]
  fn half_floats_round_once_to_the_nearest_even() {
    let f16 = |x: f64| round_float(x, 11, -14, 15);
    let bf16 = |x: f64| round_float(x, 8, -126, 127);
    assert_eq!(f16(0.1), 0.0999755859375);
    assert_eq!(bf16(0.1), 0.10009765625);
    // Just past halfway: up, where rounding through an `f32` first would make it a tie.
    assert_eq!(
      f16(1.0 + 2f64.powi(-11) + 2f64.powi(-40)),
      1.0 + 2f64.powi(-10)
    );
    assert_eq!(f16(1.0 + 2f64.powi(-11)), 1.0);
    assert_eq!(f16(1.0 + 3.0 * 2f64.powi(-11)), 1.0 + 2f64.powi(-9));
    // The largest finite `f16`, and halfway past it.
    assert_eq!(f16(65519.0), 65504.0);
    assert_eq!(f16(65520.0), f64::INFINITY);
    assert_eq!(f16(-1e9), f64::NEG_INFINITY);
    // Subnormals: multiples of 2^-24.
    assert_eq!(f16(2f64.powi(-25)), 0.0);
    assert_eq!(f16(3.0 * 2f64.powi(-26)), 2f64.powi(-24));
    assert_eq!(f16(5e-324), 0.0);
    assert!(f16(-1e-30).is_sign_negative());
    assert_eq!(bf16(3.4e38), f64::INFINITY);
    assert_eq!(bf16(3.38e38), 3.3762391092936863e38);
    assert!(f16(f64::NAN).is_nan());
    assert_eq!(Num::Float(0.1).cast(NumTy::F16).as_f64(), 0.0999755859375);
    assert_eq!(
      parse_literal("0.1bf16"),
      Ok((Num::Float(0.10009765625), NumTy::BF16))
    );
  }
  use super::*;

  #[test]
  fn literals() {
    assert_eq!(parse_literal("2.5"), Ok((Num::Float(2.5), NumTy::Float)));
    assert_eq!(parse_literal("1e30"), Ok((Num::Float(1e30), NumTy::Float)));
    assert_eq!(
      parse_literal("2.5E-7"),
      Ok((Num::Float(2.5e-7), NumTy::Float))
    );
    assert_eq!(
      parse_literal("1_0e+0_3f32"),
      Ok((Num::Float(1e4), NumTy::F32))
    );
    assert_eq!(parse_literal("0x1e3"), Ok((Num::Int(0x1e3), NumTy::Int)));
    assert_eq!(parse_literal("1e-400"), Ok((Num::Float(0.0), NumTy::Float)));
    let problem = |text| parse_literal(text).unwrap_err();
    assert_eq!(
      problem("1e3i32"),
      NumProblem::IntSuffixOnDecimal(NumTy::I32)
    );
    assert_eq!(problem("1e400"), NumProblem::TooLarge(NumTy::Float));
    assert_eq!(problem("1e39f32"), NumProblem::TooLarge(NumTy::F32));
    assert_eq!(problem("1e3x"), NumProblem::UnknownSuffix("x".to_string()));
    assert_eq!(problem("5e"), NumProblem::UnknownSuffix("e".to_string()));
    assert_eq!(parse_literal("255u8"), Ok((Num::Int(255), NumTy::U8)));
    assert_eq!(parse_literal("1_000_i64"), Ok((Num::Int(1000), NumTy::I64)));
    assert_eq!(parse_literal("3f32"), Ok((Num::Float(3.0), NumTy::F32)));
    assert_eq!(
      parse_literal("256u8"),
      Err(NumProblem::OutOfRange(NumTy::U8))
    );
    assert_eq!(
      parse_literal("1.5i32"),
      Err(NumProblem::IntSuffixOnDecimal(NumTy::I32))
    );
    assert_eq!(
      parse_literal("5x"),
      Err(NumProblem::UnknownSuffix("x".to_string()))
    );
    assert_eq!(parse_literal("0xff"), Ok((Num::Int(255), NumTy::Int)));
    assert_eq!(parse_literal("0xFF_u8"), Ok((Num::Int(255), NumTy::U8)));
    assert_eq!(
      parse_literal("0b1010_0000u8"),
      Ok((Num::Int(160), NumTy::U8))
    );
    assert_eq!(
      parse_literal("0x100u8"),
      Err(NumProblem::OutOfRange(NumTy::U8))
    );
    assert_eq!(parse_literal("0b12"), Err(NumProblem::BadRadix(2)));
    assert_eq!(parse_literal("0x"), Err(NumProblem::BadRadix(16)));
    assert_eq!(parse_literal("0b1f32"), Err(NumProblem::BadRadix(2)));
    assert_eq!(parse_literal("0xg"), Err(NumProblem::BadRadix(16)));
    assert_eq!(literal_magnitude("0x80i8"), Some(128));
    assert_eq!(literal_magnitude("1_28i8"), Some(128));
    assert_eq!(
      parse_literal("5number"),
      Err(NumProblem::UnknownSuffix("number".to_string()))
    );
  }

  #[test]
  fn bitwise() {
    let i = |n| Num::Int(n);
    assert_eq!(
      i(0b1100).arith(Arith::BitAnd, i(0b1010), NumTy::U8),
      Ok(i(0b1000))
    );
    assert_eq!(
      i(0b1100).arith(Arith::BitOr, i(0b1010), NumTy::U8),
      Ok(i(0b1110))
    );
    assert_eq!(
      i(0b1100).arith(Arith::BitXor, i(0b1010), NumTy::U8),
      Ok(i(0b0110))
    );
    assert_eq!(i(-1).arith(Arith::BitAnd, i(0xff), NumTy::I32), Ok(i(0xff)));
    assert_eq!(i(0x81).arith(Arith::Shl, i(1), NumTy::U8), Ok(i(2)));
    assert_eq!(i(1).arith(Arith::Shl, i(7), NumTy::I8), Ok(i(-128)));
    assert_eq!(
      i(-1).arith(Arith::Shl, i(63), NumTy::I64),
      Ok(i(i64::MIN as i128))
    );
    assert_eq!(
      i(u64::MAX as i128).arith(Arith::Shl, i(63), NumTy::U64),
      Ok(i(1 << 63))
    );
    assert_eq!(i(-16).arith(Arith::Shr, i(2), NumTy::I32), Ok(i(-4)));
    assert_eq!(i(0xf0).arith(Arith::Shr, i(4), NumTy::U8), Ok(i(0x0f)));
    assert_eq!(i(1).arith(Arith::Shl, i(40), NumTy::Int), Ok(i(1 << 40)));
    assert_eq!(
      i(1).arith(Arith::Shl, i(8), NumTy::U8),
      Err(NumError::ShiftAmount)
    );
    assert_eq!(
      i(1).arith(Arith::Shr, i(-1), NumTy::I32),
      Err(NumError::ShiftAmount)
    );
    assert_eq!(
      i(-1).arith(Arith::Shl, i(64), NumTy::Int),
      Err(NumError::ShiftAmount)
    );
    assert_eq!(
      i(u64::MAX as i128).arith(Arith::Shl, i(1), NumTy::Int),
      Err(NumError::Overflow)
    );
    assert_eq!(i(0).bit_not(NumTy::U8), Ok(i(255)));
    assert_eq!(i(0).bit_not(NumTy::I8), Ok(i(-1)));
    assert_eq!(i(0).bit_not(NumTy::Int), Ok(i(-1)));
    assert_eq!(i(5).bit_not(NumTy::U32), Ok(i(0xffff_fffa)));
    assert_eq!(
      Num::Float(1.0).bit_not(NumTy::F64),
      Err(NumError::NotInteger)
    );
  }

  #[test]
  fn arithmetic() {
    let i = |n| Num::Int(n);
    assert_eq!(i(7).arith(Arith::Div, i(2), NumTy::I32), Ok(i(3)));
    assert_eq!(i(-7).arith(Arith::Div, i(2), NumTy::I32), Ok(i(-3)));
    assert_eq!(i(-7).arith(Arith::Rem, i(2), NumTy::I32), Ok(i(-1)));
    assert_eq!(
      i(1).arith(Arith::Div, i(0), NumTy::I32),
      Err(NumError::DivideByZero)
    );
    assert_eq!(
      i(255).arith(Arith::Add, i(1), NumTy::U8),
      Err(NumError::Overflow)
    );
    assert_eq!(
      i(0).arith(Arith::Sub, i(1), NumTy::U32),
      Err(NumError::Overflow)
    );
    assert_eq!(
      Num::Float(0.1).arith(Arith::Add, Num::Float(0.2), NumTy::F64),
      Ok(Num::Float(0.30000000000000004))
    );
    assert_eq!(i(5).neg(NumTy::U8), Err(NumError::Overflow));
  }

  #[test]
  fn casts() {
    assert_eq!(Num::Int(300).cast(NumTy::U8), Num::Int(44));
    assert_eq!(Num::Int(-1).cast(NumTy::U8), Num::Int(255));
    assert_eq!(Num::Int(200).cast(NumTy::I8), Num::Int(-56));
    assert_eq!(Num::Float(-1.9).cast(NumTy::I32), Num::Int(-1));
    assert_eq!(
      Num::Float(1e20).cast(NumTy::I32),
      Num::Int(i32::MAX as i128)
    );
    assert_eq!(Num::Float(f64::NAN).cast(NumTy::U8), Num::Int(0));
    assert_eq!(Num::Int(3).cast(NumTy::F64), Num::Float(3.0));
  }

  #[test]
  fn comparing_by_exact_values() {
    use std::cmp::Ordering::*;
    let two_53 = 1i128 << 53;
    let int = |i| Num::Int(i);
    let float = |f| Num::Float(f);
    assert_eq!(int(two_53 + 1).compare(int(two_53)), Some(Greater));
    assert_eq!(int(two_53 + 1).compare(float(two_53 as f64)), Some(Greater));
    assert_eq!(float(two_53 as f64).compare(int(two_53 + 1)), Some(Less));
    assert_eq!(
      int(u64::MAX as i128).compare(float(2f64.powi(64))),
      Some(Less)
    );
    assert_eq!(int(0).compare(float(-0.0)), Some(Equal));
    assert_eq!(int(0).compare(float(-0.5)), Some(Greater));
    assert_eq!(int(2).compare(float(2.5)), Some(Less));
    assert_eq!(
      int(i64::MAX as i128).compare(float(f64::INFINITY)),
      Some(Less)
    );
    assert_eq!(
      int(i64::MIN as i128).compare(float(f64::NEG_INFINITY)),
      Some(Greater)
    );
    assert_eq!(int(1).compare(float(f64::NAN)), None);
    assert_eq!(float(f64::NAN).compare(float(f64::NAN)), None);
  }

  #[test]
  fn settling_together() {
    let big = Num::Int(9_007_199_254_740_993);
    let top = Num::Int(u64::MAX as i128);
    assert_eq!(settle_together([Num::Int(1), Num::Int(-2)]), NumTy::I32);
    assert_eq!(settle_together([Num::Int(1), big]), NumTy::I64);
    assert_eq!(settle_together([big, Num::Int(-1)]), NumTy::I64);
    assert_eq!(settle_together([Num::Int(1), top]), NumTy::U64);
    assert_eq!(settle_together([Num::Int(-1), top]), NumTy::I64);
  }

  #[test]
  fn meeting() {
    assert_eq!(NumTy::Int.meet(NumTy::F64), Some(NumTy::F64));
    assert_eq!(NumTy::Float.meet(NumTy::I32), None);
    assert_eq!(NumTy::Int.meet(NumTy::Float), Some(NumTy::Float));
    assert_eq!(NumTy::I32.meet(NumTy::I64), None);
    assert_eq!(NumTy::U8.meet(NumTy::Int), Some(NumTy::U8));
  }
}
