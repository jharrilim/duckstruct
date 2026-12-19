//! Strings' built-in methods. Positions and lengths count characters (Unicode code
//! points), so no method splits one, and both backends agree on any text:
//!
//! | Method | Gives |
//! |---|---|
//! | `s.length()` | how many characters |
//! | `s.slice(start, end)` | the characters from `start` up to `end` (positions rounded down and clamped to the string; `end` defaults to the end) |
//! | `s.index_of(t, from)` | where the first `t` at or after character `from` (rounded down and clamped; 0 by default) starts, or `-1` |
//! | `s.contains(t)`, `s.starts_with(t)`, `s.ends_with(t)` | whether it does |
//! | `s.split(sep, times)` | the pieces between `sep`s (its characters when `sep` is `""`); with `times` (rounded down, and 0 below 0), cut at most that many times, the rest whole in the last piece |
//! | `s.chars()` | its characters |
//! | `s.trim()` | without ASCII whitespace (space, tab, newlines, form feed) at either end |
//! | `s.trim_start()`, `s.trim_end()` | without it at that end |
//! | `s.repeat(n)` | `n` copies joined (`""` for `n` of 0 or less; `n` rounded down) |
//! | `s.__is_decimal()`, `s.__to_number()` | whether `s` writes a number in decimal (see [`decimal`]), and that number: the prelude's `to_number` is written with them |
//! | `s.to_uppercase()`, `s.to_lowercase()` | each character in upper or lower case, by Unicode's mappings without a locale; one may become several (`ß` to `SS`) |
//!
//! Case is converted one character at a time, so context doesn't change a mapping: `Σ`
//! lowercases to `σ` even at the end of a word. LLVM uses tables the compiler builds from
//! Rust's [`char::to_uppercase`] and [`char::to_lowercase`]; JavaScript converts each
//! character with its own `toUpperCase` and `toLowerCase`. They agree except on case pairs
//! new in the latest Unicode release that the JavaScript engine doesn't know yet (41 code
//! points, as of Rust 1.100 and Node 26).
//!
//! Each `*_evaluate` computes the result when the string and arguments are known, by the
//! same rules the backends follow.

use tycheck::typed_hir::Ty;

fn method(recv: &Ty, params: Vec<Ty>, ret: Ty) -> Option<Ty> {
  matches!(recv, Ty::String(_)).then(|| Ty::Function {
    params,
    ret: Some(Box::new(ret)),
  })
}

fn known_str(ty: &Ty) -> Option<&str> {
  match ty {
    Ty::String(Some(s)) => Some(s),
    _ => None,
  }
}

fn known_num(ty: &Ty) -> Option<f64> {
  match ty {
    Ty::Number(_, Some(n)) => Some(n.as_f64()),
    _ => None,
  }
}

fn string(s: impl Into<String>) -> Ty {
  Ty::String(Some(s.into().into()))
}

fn strings(items: impl IntoIterator<Item = String>) -> Ty {
  Ty::array_elements(items.into_iter().map(string).collect())
}

/// A position as the methods take it: rounded down, and clamped to `0..=len` (`NaN` is 0).
pub fn clamp_position(x: f64, len: usize) -> usize {
  if x.is_nan() || x <= 0.0 {
    0
  } else if x >= len as f64 {
    len
  } else {
    x.floor() as usize
  }
}

/// The whitespace `trim` removes.
pub fn is_trimmed(c: char) -> bool {
  matches!(c, ' ' | '\t' | '\n' | '\r' | '\x0b' | '\x0c')
}

pub(super) fn length_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![], Ty::i32())
}

pub(super) fn length_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  Some(Ty::i32_value(known_str(recv)?.chars().count() as i128))
}

pub(super) fn slice_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![Ty::number(), Ty::number()], Ty::String(None))
}

pub(super) fn slice_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let chars: Vec<char> = known_str(recv)?.chars().collect();
  let start = clamp_position(known_num(args.first()?)?, chars.len());
  let end = match args.get(1) {
    Some(end) => clamp_position(known_num(end)?, chars.len()),
    None => chars.len(),
  };
  Some(string(
    chars[start..end.max(start)].iter().collect::<String>(),
  ))
}

pub(super) fn index_of_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![Ty::String(None), Ty::number()], Ty::i32())
}

pub(super) fn index_of_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let s = known_str(recv)?;
  let from = match args.get(1) {
    Some(from) => clamp_position(known_num(from)?, s.chars().count()),
    None => 0,
  };
  // Where character `from` starts, in bytes.
  let start = s.char_indices().nth(from).map_or(s.len(), |(byte, _)| byte);
  let found = s[start..]
    .find(known_str(args.first()?)?)
    .map(|byte| (from + s[start..start + byte].chars().count()) as i128)
    .unwrap_or(-1);
  Some(Ty::i32_value(found))
}

pub(super) fn test_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![Ty::String(None)], Ty::Boolean(None))
}

pub(super) fn contains_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  Some(Ty::Boolean(Some(
    known_str(recv)?.contains(known_str(args.first()?)?),
  )))
}

pub(super) fn starts_with_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  Some(Ty::Boolean(Some(
    known_str(recv)?.starts_with(known_str(args.first()?)?),
  )))
}

pub(super) fn ends_with_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  Some(Ty::Boolean(Some(
    known_str(recv)?.ends_with(known_str(args.first()?)?),
  )))
}

pub(super) fn split_signature(recv: &Ty) -> Option<Ty> {
  method(
    recv,
    vec![Ty::String(None), Ty::number()],
    Ty::array_of(Ty::String(None)),
  )
}

pub(super) fn split_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let s = known_str(recv)?;
  let sep = known_str(args.first()?)?;
  let mut pieces: Vec<String> = if sep.is_empty() {
    s.chars().map(String::from).collect()
  } else {
    s.split(sep).map(String::from).collect()
  };
  if let Some(times) = args.get(1) {
    // The pieces after the first `times`, joined back.
    let cuts = clamp_position(known_num(times)?, pieces.len());
    if pieces.len() > cuts + 1 {
      let rest = pieces.split_off(cuts).join(sep);
      pieces.push(rest);
    }
  }
  Some(strings(pieces.into_iter()))
}

pub(super) fn chars_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![], Ty::array_of(Ty::String(None)))
}

pub(super) fn chars_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  Some(strings(known_str(recv)?.chars().map(String::from)))
}

pub(super) fn trim_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![], Ty::String(None))
}

pub(super) fn trim_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  Some(string(known_str(recv)?.trim_matches(is_trimmed)))
}

pub(super) fn trim_start_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  Some(string(known_str(recv)?.trim_start_matches(is_trimmed)))
}

pub(super) fn trim_end_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  Some(string(known_str(recv)?.trim_end_matches(is_trimmed)))
}

pub(super) fn to_uppercase_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![], Ty::String(None))
}

pub(super) fn to_uppercase_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  Some(string(
    known_str(recv)?
      .chars()
      .flat_map(char::to_uppercase)
      .collect::<String>(),
  ))
}

pub(super) fn to_lowercase_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![], Ty::String(None))
}

pub(super) fn to_lowercase_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  Some(string(
    known_str(recv)?
      .chars()
      .flat_map(char::to_lowercase)
      .collect::<String>(),
  ))
}

/// The number `s` writes, when it's decimal notation as both backends read it: a sign or
/// none, digits with a `.` among or after them (or a `.` and digits), and an exponent
/// (`e` or `E`, a sign or none, digits) or none. Nothing else: no spaces, `0x`, `_`,
/// `Infinity` or `NaN`.
pub fn decimal(s: &str) -> Option<f64> {
  let b = s.as_bytes();
  let mut i = 0;
  if matches!(b.first(), Some(b'+' | b'-')) {
    i += 1;
  }
  let digits = |i: &mut usize| {
    let from = *i;
    while b.get(*i).is_some_and(u8::is_ascii_digit) {
      *i += 1;
    }
    *i - from
  };
  let mut n = digits(&mut i);
  if b.get(i) == Some(&b'.') {
    i += 1;
    n += digits(&mut i);
  }
  if n == 0 {
    return None;
  }
  if matches!(b.get(i), Some(b'e' | b'E')) {
    i += 1;
    if matches!(b.get(i), Some(b'+' | b'-')) {
      i += 1;
    }
    if digits(&mut i) == 0 {
      return None;
    }
  }
  if i != b.len() {
    return None;
  }
  // Rust reads `+.5` and `1.` as the backends do.
  s.parse().ok()
}

pub(super) fn is_decimal_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![], Ty::Boolean(None))
}

pub(super) fn is_decimal_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  Some(Ty::Boolean(Some(decimal(known_str(recv)?).is_some())))
}

pub(super) fn to_number_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![], Ty::f64())
}

pub(super) fn to_number_evaluate(recv: &Ty, _: &[Ty]) -> Option<Ty> {
  Some(Ty::f64_value(decimal(known_str(recv)?).unwrap_or(f64::NAN)))
}

pub(super) fn repeat_signature(recv: &Ty) -> Option<Ty> {
  method(recv, vec![Ty::number()], Ty::String(None))
}

pub(super) fn repeat_evaluate(recv: &Ty, args: &[Ty]) -> Option<Ty> {
  let s = known_str(recv)?;
  let n = known_num(args.first()?)?;
  let times = if n.is_nan() || n <= 0.0 {
    0
  } else {
    n.floor() as usize
  };
  // Only small results are worth building at compile time.
  if s.len().saturating_mul(times) > 4096 {
    return None;
  }
  Some(string(s.repeat(times)))
}
