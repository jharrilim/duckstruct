//! Many numbers as bytes at once, and back: `xs.to_le_bytes()`, `xs.to_be_bytes()`, and what the
//! prelude's `b.read_f32s_le(at, count)` and the like are written with, once they've checked that
//! the bytes are there (`b.__f32s_le(at, count)`).
//!
//! Each number is the bytes of its type, as the prelude's `x.to_le_bytes()` makes one's: an
//! integer's two's complement, or a float's bits, every NaN's the same.

use tycheck::typed_hir::{ArrayTy, Num, NumTy, Ty};

/// What's longer than this is left to the program, as other methods on bytes do.
const FOLD_LIMIT: usize = 4096;

pub(super) fn to_bytes_signature(recv: &Ty) -> Option<Ty> {
  let Ty::Array(a) = recv else {
    return None;
  };
  matches!(a.element(), Ty::Number(..) | Ty::Generic | Ty::Never).then(|| Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::Bytes(None))),
  })
}

pub(super) fn to_le_bytes_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  written(recv, false)
}

pub(super) fn to_be_bytes_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  written(recv, true)
}

fn written(recv: &Ty, big: bool) -> Option<Ty> {
  let Ty::Array(ArrayTy::Elements(xs)) = recv else {
    return None;
  };
  if xs.is_empty() {
    return Some(Ty::Bytes(Some(vec![])));
  }
  // (The type they have together: `[1, 2.5]` is of `f64`s.)
  let Ty::Number(ty, _) = super::array::array_element_ty(recv).deconst() else {
    return None;
  };
  let mut out = Vec::new();
  for x in xs.iter() {
    let Ty::Number(_, Some(x)) = x else {
      return None;
    };
    let bits = bits(*x, ty)?.to_le_bytes();
    let own = &bits[..ty.bits() as usize / 8];
    match big {
      true => out.extend(own.iter().rev()),
      false => out.extend(own),
    }
  }
  (out.len() <= FOLD_LIMIT).then_some(Ty::Bytes(Some(out)))
}

/// The bits of `x` as a `ty`, in the low ones of a `u64`. `None` for the 16-bit floats, which are
/// left to the program.
fn bits(x: Num, ty: NumTy) -> Option<u64> {
  Some(match (ty, x.fit(ty)?) {
    (NumTy::F64, x) if x.as_f64().is_nan() => 0x7ff8 << 48,
    (NumTy::F64, x) => x.as_f64().to_bits(),
    (NumTy::F32, x) if x.as_f64().is_nan() => 0x7fc0 << 16,
    (NumTy::F32, x) => u64::from((x.as_f64() as f32).to_bits()),
    (_, Num::Int(n)) if !ty.is_float() => n as u64,
    _ => return None,
  })
}

/// The `ty` whose bits are the low ones of `bits`.
fn number(bits: u64, ty: NumTy) -> Option<Num> {
  Some(match ty {
    NumTy::F64 => Num::Float(f64::from_bits(bits)),
    NumTy::F32 => Num::Float(f64::from(f32::from_bits(bits as u32))),
    NumTy::I8 => Num::Int(i128::from(bits as i8)),
    NumTy::I16 => Num::Int(i128::from(bits as i16)),
    NumTy::I32 => Num::Int(i128::from(bits as i32)),
    NumTy::I64 => Num::Int(i128::from(bits as i64)),
    NumTy::U8 | NumTy::U16 | NumTy::U32 | NumTy::U64 => Num::Int(i128::from(bits)),
    _ => return None,
  })
}

fn read_signature(recv: &Ty, ty: NumTy) -> Option<Ty> {
  matches!(recv, Ty::Bytes(_)).then(|| Ty::Function {
    params: vec![Ty::i32(), Ty::i32()],
    ret: Some(Box::new(Ty::array_of(Ty::num(ty)))),
  })
}

fn read_one_signature(recv: &Ty, ty: NumTy) -> Option<Ty> {
  matches!(recv, Ty::Bytes(_)).then(|| Ty::Function {
    params: vec![Ty::i32()],
    ret: Some(Box::new(Ty::num(ty))),
  })
}

fn read_one(recv: &Ty, args: &[Ty], ty: NumTy, big: bool) -> Option<Ty> {
  let one = Ty::i32_value(1);
  match read(recv, &[args.first()?.clone(), one], ty, big)? {
    Ty::Array(ArrayTy::Elements(xs)) => xs.first().cloned(),
    _ => None,
  }
}

fn read(recv: &Ty, args: &[Ty], ty: NumTy, big: bool) -> Option<Ty> {
  let (Ty::Bytes(Some(b)), [Ty::Number(_, Some(at)), Ty::Number(_, Some(count))]) = (recv, args)
  else {
    return None;
  };
  let size = ty.bits() as usize / 8;
  let (at, count) = (at.as_f64() as usize, count.as_f64() as usize);
  let of = b.get(at..at.checked_add(count.checked_mul(size)?)?)?;
  if of.len() > FOLD_LIMIT {
    return None;
  }
  let one = |own: &[u8]| {
    let add = |sum: u64, byte: &u8| sum << 8 | u64::from(*byte);
    let bits = match big {
      true => own.iter().fold(0, add),
      false => own.iter().rev().fold(0, add),
    };
    Some(Ty::num_value(ty, number(bits, ty)?))
  };
  let read: Option<Vec<Ty>> = of.chunks_exact(size).map(one).collect();
  Some(Ty::array_elements(read?))
}

/// What reads each type: its signature, and what evaluates it, the least significant byte first
/// and last.
macro_rules! reads {
  ($($name:ident = $ty:ident;)*) => {
    $(pub(super) mod $name {
      use super::*;
      pub fn signature(recv: &Ty) -> Option<Ty> {
        read_signature(recv, NumTy::$ty)
      }
      pub fn le(recv: &Ty, args: &[Ty]) -> Option<Ty> {
        read(recv, args, NumTy::$ty, false)
      }
      #[allow(dead_code)] // (One byte has no order.)
      pub fn be(recv: &Ty, args: &[Ty]) -> Option<Ty> {
        read(recv, args, NumTy::$ty, true)
      }
    })*
  };
}

/// The same for what reads one number: its bits, which the prelude makes any type of.
macro_rules! reads_one {
  ($($name:ident = $ty:ident;)*) => {
    $(pub(super) mod $name {
      use super::*;
      pub fn signature(recv: &Ty) -> Option<Ty> {
        read_one_signature(recv, NumTy::$ty)
      }
      pub fn le(recv: &Ty, args: &[Ty]) -> Option<Ty> {
        read_one(recv, args, NumTy::$ty, false)
      }
      pub fn be(recv: &Ty, args: &[Ty]) -> Option<Ty> {
        read_one(recv, args, NumTy::$ty, true)
      }
    })*
  };
}

reads_one! {
  u16 = U16;
  u32 = U32;
  u64 = U64;
}

reads! {
  i8s = I8;
  u8s = U8;
  i16s = I16;
  u16s = U16;
  i32s = I32;
  u32s = U32;
  i64s = I64;
  u64s = U64;
  f16s = F16;
  bf16s = BF16;
  f32s = F32;
  f64s = F64;
}
