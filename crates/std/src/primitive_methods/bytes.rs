//! Bytes' built-in methods, and the two that make bytes (`s.to_bytes()`, `xs.to_bytes()`).
//! Positions and lengths count bytes:
//!
//! | Method | Gives |
//! |---|---|
//! | `b.length()` | how many bytes |
//! | `b.slice(start, end)` | the bytes from `start` up to `end` (positions rounded down and clamped; `end` defaults to the end) |
//! | `b.index_of(x)` | where the bytes `x` first start, or `-1` |
//! | `b.contains(x)`, `b.starts_with(x)`, `b.ends_with(x)` | whether it does |
//! | `b.split(sep)` | the pieces between `sep`s (each byte alone when `sep` is `b""`) |
//! | `b.to_text_lossy()` | the bytes as UTF-8 text, each invalid part as `�` |
//! | `b.to_array()` | the bytes as numbers |
//! | `b.to_hex()` | lowercase hex, two digits a byte |
//! | `s.to_bytes()` | a string's UTF-8 bytes |
//! | `xs.to_bytes()` | an array of numbers as bytes; one that isn't a whole number from 0 to 255 stops the program |
//!
//! `b.to_text()` is the prelude's (`impl ToText for bytes`), written with
//! `b.__text_error_at()`: where the bytes stop being UTF-8, or `-1`.
//!
//! An invalid part of UTF-8 is a "maximal subpart", as the Unicode standard and the WHATWG
//! encoding standard define it (and Rust's [`String::from_utf8_lossy`] and JavaScript's
//! `TextDecoder` follow): the longest start of a valid character there, or else one byte.

use tycheck::typed_hir::{ArrayTy, Num, NumTy, Ty};

use super::string::clamp_position;

/// Known bytes no longer than this fold while compiling; a longer result is left to the
/// program, so a huge constant isn't copied through the checker.
const FOLD_LIMIT: usize = 4096;

fn method(recv: &Ty, params: Vec<Ty>, ret: Ty) -> Option<Ty> {
  matches!(recv, Ty::Bytes(_)).then(|| Ty::Function {
    params,
    ret: Some(Box::new(ret)),
  })
}

fn known_bytes(ty: &Ty) -> Option<&[u8]> {
  match ty {
    Ty::Bytes(Some(b)) => Some(b),
    _ => None,
  }
}

fn known_num(ty: &Ty) -> Option<f64> {
  match ty {
    Ty::Number(_, Some(n)) => Some(n.as_f64()),
    _ => None,
  }
}

pub(super) fn bytes(b: Vec<u8>) -> Option<Ty> {
  (b.len() <= FOLD_LIMIT).then_some(Ty::Bytes(Some(b)))
}

/// Where `needle` first starts in `hay` (at 0 when it's empty).
pub fn find(hay: &[u8], needle: &[u8]) -> Option<usize> {
  if needle.is_empty() {
    return Some(0);
  }
  hay.windows(needle.len()).position(|w| w == needle)
}

/// Where `b` stops being UTF-8, if it does.
pub fn text_error_at(b: &[u8]) -> Option<usize> {
  std::str::from_utf8(b).err().map(|e| e.valid_up_to())
}

pub(super) fn length_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![], Ty::i32())
}

pub(super) fn length_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  Some(Ty::i32_value(known_bytes(recv)?.len() as i128))
}

pub(super) fn slice_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![Ty::number(), Ty::number()], Ty::Bytes(None))
}

pub(super) fn slice_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let b = known_bytes(recv)?;
  let start = clamp_position(known_num(args.first()?)?, b.len());
  let end = match args.get(1) {
    Some(end) => clamp_position(known_num(end)?, b.len()),
    None => b.len(),
  };
  bytes(b[start..end.max(start)].to_vec())
}

pub(super) fn index_of_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![Ty::Bytes(None)], Ty::i32())
}

pub(super) fn index_of_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let at = find(known_bytes(recv)?, known_bytes(args.first()?)?);
  Some(Ty::i32_value(at.map_or(-1, |i| i as i128)))
}

pub(super) fn test_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![Ty::Bytes(None)], Ty::Boolean(None))
}

pub(super) fn contains_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let found = find(known_bytes(recv)?, known_bytes(args.first()?)?).is_some();
  Some(Ty::Boolean(Some(found)))
}

pub(super) fn starts_with_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  Some(Ty::Boolean(Some(
    known_bytes(recv)?.starts_with(known_bytes(args.first()?)?),
  )))
}

pub(super) fn ends_with_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  Some(Ty::Boolean(Some(
    known_bytes(recv)?.ends_with(known_bytes(args.first()?)?),
  )))
}

pub(super) fn split_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![Ty::Bytes(None)], Ty::array_of(Ty::Bytes(None)))
}

pub(super) fn split_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let b = known_bytes(recv)?;
  let sep = known_bytes(args.first()?)?;
  if b.len() > FOLD_LIMIT {
    return None;
  }
  let pieces: Vec<Vec<u8>> = if sep.is_empty() {
    b.iter().map(|x| vec![*x]).collect()
  } else {
    let mut out = Vec::new();
    let mut rest = b;
    while let Some(at) = find(rest, sep) {
      out.push(rest[..at].to_vec());
      rest = &rest[at + sep.len()..];
    }
    out.push(rest.to_vec());
    out
  };
  Some(Ty::array_elements(
    pieces.into_iter().map(|p| Ty::Bytes(Some(p))).collect(),
  ))
}

pub(super) fn to_text_lossy_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![], Ty::String(None))
}

pub(super) fn to_text_lossy_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  Some(Ty::String(Some(
    String::from_utf8_lossy(known_bytes(recv)?).into(),
  )))
}

pub(super) fn text_error_at_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![], Ty::i32())
}

pub(super) fn text_error_at_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  let at = text_error_at(known_bytes(recv)?);
  Some(Ty::i32_value(at.map_or(-1, |i| i as i128)))
}

pub(super) fn to_array_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![], Ty::array_of(Ty::num(NumTy::U8)))
}

pub(super) fn to_array_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  let b = known_bytes(recv)?;
  (b.len() <= FOLD_LIMIT).then(|| {
    Ty::array_elements(
      b.iter()
        .map(|x| Ty::num_value(NumTy::U8, Num::Int(*x as i128)))
        .collect(),
    )
  })
}

pub(super) fn to_hex_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![], Ty::String(None))
}

pub(super) fn to_hex_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  let hex: String = known_bytes(recv)?
    .iter()
    .map(|x| format!("{:02x}", x))
    .collect();
  Some(Ty::String(Some(hex.into())))
}

/// `b.__from_hex()`: the bytes that two hex digits each say, of either case, for `hex::decode`. `b""` if
/// anything else is among them, or one is left over.
pub(super) fn from_hex_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![], Ty::Bytes(None))
}

pub(super) fn from_hex_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  let text = known_bytes(recv)?;
  let digit = |c: &u8| (*c as char).to_digit(16);
  let pairs = text.chunks(2).map(|pair| match pair {
    [high, low] => Some((digit(high)? * 16 + digit(low)?) as u8),
    _ => None,
  });
  bytes(pairs.collect::<Option<Vec<u8>>>().unwrap_or_default())
}

pub(super) fn string_to_bytes_signature(recv: &Ty) -> Option<Ty> {
  matches!(recv, Ty::String(_)).then(|| Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::Bytes(None))),
  })
}

pub(super) fn string_to_bytes_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  match recv {
    Ty::String(Some(s)) => bytes(s.as_bytes().to_vec()),
    _ => None,
  }
}

/// `xs.to_bytes()` on an array that may hold numbers: one known to hold something else
/// has no such method.
pub(super) fn array_to_bytes_signature(recv: &Ty) -> Option<Ty> {
  let Ty::Array(a) = recv else {
    return None;
  };
  let elem = a.element();
  let numbers = elem
    .members()
    .iter()
    .any(|m| matches!(m, Ty::Number(..) | Ty::Generic | Ty::Error | Ty::Never));
  numbers.then(|| Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::Bytes(None))),
  })
}

/// Known when every element is a known byte. Anything else is checked when the program
/// runs, which stops at the first that isn't a byte.
pub(super) fn array_to_bytes_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  let Ty::Array(ArrayTy::Elements(elems)) = recv else {
    return None;
  };
  let out: Option<Vec<u8>> = elems
    .iter()
    .map(|e| match e {
      Ty::Number(_, Some(Num::Int(n))) if (0..=255).contains(n) => Some(*n as u8),
      _ => None,
    })
    .collect();
  bytes(out?)
}
