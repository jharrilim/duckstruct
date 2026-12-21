//! Checking a `re"..."` literal's pattern as the program is compiled.
//!
//! This reads the pattern as the `regex` module's parser does (`crates/std/ds/regex.ds`,
//! `__compile`), and reports the same problem at the same character, so a literal that
//! passes here compiles there. It keeps only the size of what each piece compiles to,
//! which is all a problem can depend on (`the pattern is too large`). A test runs the
//! same patterns through both (`tests/programs/regex_errors.ds`).

/// What's wrong with a pattern, and at which of its characters (counted from 0).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RegexProblem {
  pub reason: String,
  pub at: usize,
}

/// The most instructions a compiled pattern can have (the module's `__limit`).
const LIMIT: usize = 20000;

/// The most a count (`{m,n}`) can be.
const MAX_COUNT: usize = 1000;

/// A group being read: the sizes of its finished alternatives, of the sequence so far, and
/// of its last piece (which a quantifier repeats if `can`).
struct Frame {
  alts: Vec<usize>,
  seq: usize,
  atom: usize,
  can: bool,
  group: bool,
  at: usize,
}

impl Frame {
  fn new(group: bool, at: usize) -> Self {
    Frame {
      alts: Vec::new(),
      seq: 0,
      atom: 0,
      can: false,
      group,
      at,
    }
  }

  /// The size of the group, all read.
  fn finish(&self) -> usize {
    let last = self.seq + self.atom;
    let body = self.alts.iter().sum::<usize>() + last + 2 * self.alts.len();
    if self.group {
      body + 2
    } else {
      body
    }
  }

  fn put(&mut self, size: usize, can: bool) {
    self.seq += self.atom;
    self.atom = size;
    self.can = can;
  }
}

enum Esc {
  Char(u32),
  Class,
  Assertion,
}

fn fail<T>(reason: impl Into<String>, at: usize) -> Result<T, RegexProblem> {
  Err(RegexProblem {
    reason: reason.into(),
    at,
  })
}

fn hex_value(c: char) -> Option<u32> {
  c.to_digit(16)
}

/// The escape at `i` (a `\`), and where the pattern goes on after it.
fn escape(cs: &[char], i: usize) -> Result<(Esc, usize), RegexProblem> {
  let Some(&c) = cs.get(i + 1) else {
    return fail("a `\\` at the end of the pattern", i);
  };
  let next = i + 2;
  Ok(match c {
    'd' | 'D' | 'w' | 'W' | 's' | 'S' => (Esc::Class, next),
    'b' | 'B' => (Esc::Assertion, next),
    'n' => (Esc::Char(10), next),
    't' => (Esc::Char(9), next),
    'r' => (Esc::Char(13), next),
    'f' => (Esc::Char(12), next),
    'v' => (Esc::Char(11), next),
    'x' => return hex_escape(cs, i),
    '0'..='9' => return fail(format!("backreferences like `\\{}` aren't supported", c), i),
    c if c.is_ascii_alphanumeric() => return fail(format!("unknown escape `\\{}`", c), i),
    c => (Esc::Char(c as u32), next),
  })
}

fn hex_escape(cs: &[char], i: usize) -> Result<(Esc, usize), RegexProblem> {
  if cs.get(i + 2) == Some(&'{') {
    let end = (i + 3..cs.len())
      .find(|&j| cs[j] == '}')
      .unwrap_or(cs.len());
    if end >= cs.len() {
      return fail("unclosed `\\x{`", i);
    }
    let digits = &cs[i + 3..end];
    if digits.is_empty() || digits.len() > 6 || digits.iter().any(|c| hex_value(*c).is_none()) {
      return fail("expected 1 to 6 hex digits in `\\x{...}`", i);
    }
    let code = digits
      .iter()
      .fold(0, |n, c| n * 16 + hex_value(*c).unwrap_or(0));
    if char::from_u32(code).is_none() {
      return fail("`\\x{...}` isn't a character", i);
    }
    return Ok((Esc::Char(code), end + 1));
  }
  match (
    cs.get(i + 2).copied().and_then(hex_value),
    cs.get(i + 3).copied().and_then(hex_value),
  ) {
    (Some(a), Some(b)) => Ok((Esc::Char(a * 16 + b), i + 4)),
    _ => fail("expected two hex digits or `{...}` after `\\x`", i),
  }
}

/// One of a class's characters or classes, at `j`.
fn class_atom(cs: &[char], j: usize) -> Result<(Esc, usize), RegexProblem> {
  match cs[j] {
    '\\' => escape(cs, j),
    '[' => fail("write `\\[` for a `[` in a class", j),
    c => Ok((Esc::Char(c as u32), j + 1)),
  }
}

/// The class whose `[` is at `open`, read to where the pattern goes on after it.
fn class(cs: &[char], open: usize) -> Result<usize, RegexProblem> {
  let first = if cs.get(open + 1) == Some(&'^') {
    open + 2
  } else {
    open + 1
  };
  let mut j = first;
  loop {
    if j >= cs.len() {
      return fail("unclosed `[`", open);
    }
    if cs[j] == ']' && j > first {
      return Ok(j + 1);
    }
    let (a, next) = class_atom(cs, j)?;
    match a {
      Esc::Assertion => return fail("an assertion can't be in a class", j),
      Esc::Class => j = next,
      Esc::Char(lo) => {
        if next + 1 < cs.len() && cs[next] == '-' && cs[next + 1] != ']' {
          let (b, after) = class_atom(cs, next + 1)?;
          match b {
            Esc::Char(hi) if hi < lo => return fail("range out of order", j),
            Esc::Char(_) => j = after,
            _ => return fail("a range needs a character at each end", next + 1),
          }
        } else {
          j = next;
        }
      }
    }
  }
}

/// A count at `i` (a `{`): its least and most (`None` for no limit), and where the
/// pattern goes on after it. `None` when it isn't one.
fn count(cs: &[char], i: usize) -> Option<(usize, Option<usize>, usize)> {
  let digits_from = |from: usize| {
    let end = (from..cs.len())
      .find(|&j| !cs[j].is_ascii_digit())
      .unwrap_or(cs.len());
    // As the module reads them: digit by digit, saturating far past any limit.
    let n = cs[from..end].iter().fold(0usize, |n, c| {
      n.saturating_mul(10)
        .saturating_add(c.to_digit(10).unwrap_or(0) as usize)
    });
    (end, n)
  };
  let (a, lo) = digits_from(i + 1);
  if a == i + 1 || a >= cs.len() {
    return None;
  }
  match cs[a] {
    '}' => Some((lo, Some(lo), a + 1)),
    ',' => {
      let (b, hi) = digits_from(a + 1);
      if b >= cs.len() || cs[b] != '}' {
        None
      } else if b == a + 1 {
        Some((lo, None, b + 1))
      } else {
        Some((lo, Some(hi), b + 1))
      }
    }
    _ => None,
  }
}

/// The size of `size` instructions repeated from `lo` to `hi` times (as `__quantify`
/// compiles them).
fn quantified(size: usize, lo: usize, hi: Option<usize>) -> usize {
  match hi {
    None if lo == 0 => size + 2,
    None => lo * size + 1,
    Some(hi) => lo * size + (hi - lo) * (size + 1),
  }
}

fn is_flag(c: char) -> bool {
  matches!(c, 'i' | 'm' | 's')
}

/// Whether `pattern` compiles, and if not, what's wrong with it first.
pub fn check(pattern: &str) -> Result<(), RegexProblem> {
  let cs: Vec<char> = pattern.chars().collect();
  // Flags at the start, `(?ims)` or some of them.
  let end = (2..cs.len()).find(|&j| !is_flag(cs[j])).unwrap_or(cs.len());
  let mut i = if cs.len() > 3
    && cs[0] == '('
    && cs[1] == '?'
    && end > 2
    && end < cs.len()
    && cs[end] == ')'
  {
    end + 1
  } else {
    0
  };
  let mut stack: Vec<Frame> = Vec::new();
  let mut cur = Frame::new(false, 0);
  while i < cs.len() {
    let c = cs[i];
    match c {
      '(' => {
        if cs.get(i + 1) == Some(&'?') {
          if cs.get(i + 2) == Some(&':') {
            stack.push(std::mem::replace(&mut cur, Frame::new(false, i)));
            i += 3;
          } else if cs.get(i + 2).is_some_and(|c| is_flag(*c)) {
            if i == 0 {
              return fail(
                "flags are written `(?i)`, `(?ms)` and the like, on their own",
                i,
              );
            }
            return fail("flags like `(?i)` go at the start of the pattern", i);
          } else {
            return fail(
              "only `(?:...)` groups and flags at the start are supported",
              i,
            );
          }
        } else {
          stack.push(std::mem::replace(&mut cur, Frame::new(true, i)));
          i += 1;
        }
      }
      ')' => {
        let Some(parent) = stack.pop() else {
          return fail("unmatched `)`", i);
        };
        let size = cur.finish();
        cur = parent;
        cur.put(size, true);
        i += 1;
      }
      '|' => {
        cur.alts.push(cur.seq + cur.atom);
        cur.seq = 0;
        cur.atom = 0;
        cur.can = false;
        i += 1;
      }
      '*' | '+' | '?' | '{' => {
        let (lo, hi, next) = match c {
          '*' => (0, None, i + 1),
          '+' => (1, None, i + 1),
          '?' => (0, Some(1), i + 1),
          _ => match count(&cs, i) {
            Some(n) => n,
            None => {
              return fail(
                "expected a count like `{2}`, `{2,}` or `{2,5}`: write `\\{` for a `{`",
                i,
              )
            }
          },
        };
        if !cur.can {
          return fail("nothing to repeat", i);
        }
        if hi.is_some_and(|hi| hi < lo) {
          return fail("a count's least is more than its most", i);
        }
        if lo > MAX_COUNT || hi.is_some_and(|hi| hi > MAX_COUNT) {
          return fail("a count can be at most 1000", i);
        }
        let times = hi.unwrap_or(lo + 1);
        if cur.atom.saturating_mul(times) > LIMIT {
          return fail("the pattern is too large", i);
        }
        cur.atom = quantified(cur.atom, lo, hi);
        cur.can = false;
        i = if cs.get(next) == Some(&'?') {
          next + 1
        } else {
          next
        };
      }
      '.' => {
        cur.put(1, true);
        i += 1;
      }
      '^' | '$' => {
        cur.put(1, false);
        i += 1;
      }
      '[' => {
        i = class(&cs, i)?;
        cur.put(1, true);
      }
      '\\' => {
        let (e, next) = escape(&cs, i)?;
        cur.put(1, !matches!(e, Esc::Assertion));
        i = next;
      }
      ']' | '}' => {
        return fail(
          format!("unmatched `{0}`: write `\\{0}` for the character", c),
          i,
        )
      }
      _ => {
        cur.put(1, true);
        i += 1;
      }
    }
  }
  if !stack.is_empty() {
    return fail("unclosed `(`", cur.at);
  }
  if cur.finish() + 3 > LIMIT {
    return fail("the pattern is too large", 0);
  }
  Ok(())
}

#[cfg(test)]
mod tests {
  use super::*;

  fn problem(pattern: &str) -> String {
    match check(pattern) {
      Ok(()) => "ok".to_string(),
      Err(p) => format!("{} at character {}", p.reason, p.at),
    }
  }

  /// The same patterns as `tests/programs/regex_errors.ds`, which runs them through the
  /// module's own parser: each line of its `.out` is what this gives.
  #[test]
  fn reports_what_the_module_reports() {
    let expected = include_str!("../../../tests/programs/regex_errors.out");
    let patterns = include_str!("../../../tests/programs/regex_errors.ds")
      .lines()
      .filter_map(|l| l.strip_prefix("  \""))
      .filter_map(|l| l.strip_suffix("\","))
      .map(|p| ast::expr::unescape(p).unwrap())
      .collect::<Vec<_>>();
    let got: Vec<String> = patterns
      .iter()
      .map(|p| format!("{}: {}", p, problem(p)))
      .collect();
    assert_eq!(got.join("\n") + "\n", expected);
  }
}
