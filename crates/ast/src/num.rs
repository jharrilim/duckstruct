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
pub const NUM_TYS: [NumTy; 10] = [
  NumTy::I8,
  NumTy::I16,
  NumTy::I32,
  NumTy::I64,
  NumTy::U8,
  NumTy::U16,
  NumTy::U32,
  NumTy::U64,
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
    !matches!(self, NumTy::F32 | NumTy::F64 | NumTy::Float | NumTy::Any)
  }

  pub fn is_float(self) -> bool {
    matches!(self, NumTy::F32 | NumTy::F64 | NumTy::Float)
  }

  pub fn is_signed(self) -> bool {
    !matches!(self, NumTy::U8 | NumTy::U16 | NumTy::U32 | NumTy::U64)
  }

  /// The width in bits of a concrete type (a flexible one's default's).
  pub fn bits(self) -> u32 {
    match self.concrete() {
      NumTy::I8 | NumTy::U8 => 8,
      NumTy::I16 | NumTy::U16 => 16,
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
}

/// An arithmetic operator on two numbers.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Arith {
  Add,
  Sub,
  Mul,
  Div,
  Rem,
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
    if ty == NumTy::F32 {
      f as f32 as f64
    } else {
      f
    }
  }

  /// `self op other`, both of type `ty` (what `NumTy::meet` gave for their types).
  pub fn arith(self, op: Arith, other: Num, ty: NumTy) -> Result<Num, NumError> {
    if !ty.is_int() {
      let (a, b) = (self.as_f64(), other.as_f64());
      let r = match op {
        Arith::Add => a + b,
        Arith::Sub => a - b,
        Arith::Mul => a * b,
        Arith::Div => a / b,
        Arith::Rem => a % b,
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
    }
    .ok_or(NumError::Overflow)?;
    Num::Int(r).fit(ty).ok_or(NumError::Overflow)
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
}

/// A number literal's text (`1_000u16`, `2.5`) as its value and type: a suffix's type, or
/// a flexible integer or decimal.
pub fn parse_literal(text: &str) -> Result<(Num, NumTy), NumProblem> {
  let split = text
    .char_indices()
    .find(|(_, c)| c.is_ascii_alphabetic())
    .map(|(i, _)| i)
    .unwrap_or(text.len());
  let (digits, suffix) = text.split_at(split);
  let digits: String = digits.chars().filter(|c| *c != '_').collect();
  let decimal = digits.contains('.');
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
  Ok((value, ty))
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn literals() {
    assert_eq!(parse_literal("2.5"), Ok((Num::Float(2.5), NumTy::Float)));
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
    assert_eq!(
      parse_literal("5number"),
      Err(NumProblem::UnknownSuffix("number".to_string()))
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
  fn meeting() {
    assert_eq!(NumTy::Int.meet(NumTy::F64), Some(NumTy::F64));
    assert_eq!(NumTy::Float.meet(NumTy::I32), None);
    assert_eq!(NumTy::Int.meet(NumTy::Float), Some(NumTy::Float));
    assert_eq!(NumTy::I32.meet(NumTy::I64), None);
    assert_eq!(NumTy::U8.meet(NumTy::Int), Some(NumTy::U8));
  }
}
