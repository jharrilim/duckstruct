//! Function values with versions for what they're called with (see
//! `tycheck`'s `function_values.rs`).
//!
//! A function given as a value can't be called by the name of one of its versions, so it
//! carries them, each as a property, and a call asks for the one it needs:
//!
//! ```js
//! call(Object.assign((a) => a / 2, { __n1: (a) => Math.trunc(a / 2) }), n)
//! function call__n1(by, a) { return (by.__n1 || by)(a); }
//! ```
//!
//! Most do the same whatever they're given, and most of what a call could ask for is never
//! there to be had. Which is only known once everything is written. So a function is written
//! with marks around each version, and a call with marks around what it calls, and then both
//! are written as what's needed: nothing, for a version that no call asks for, or that does
//! what the function itself does, and the call alone for one that no function has.

use std::collections::{HashMap, HashSet};

use super::versions::NamedVersions;

// Around a call's function, with the number of what it asks for between the first two. (Not in
// the output otherwise: see `versions::MARK`.)
const CALL: char = '\u{2}';
const CALLS: char = '\u{3}';
const CALLED: char = '\u{4}';
// Around a function with its versions.
const FUNCTION: char = '\u{5}';
const FUNCTION_END: char = '\u{6}';
/// Before the name of the function that's given the versions, where they're not its own
/// expression's.
const NAMED: char = '\u{11}';
// Around a version, with its number between the first two.
const VERSION: char = '\u{7}';
const VERSION_IS: char = '\u{e}';
const VERSION_END: char = '\u{f}';

/// Around the number of what a call of a trait's method asks for.
const DISPATCH: char = '\u{12}';

/// `function`, JavaScript that gives one, called with what has the number `asks`.
pub(super) fn call(asks: usize, function: &str) -> String {
  format!("{CALL}{asks}{CALLS}{function}{CALLED}")
}

/// The function `own`, with `versions`.
pub(super) fn with_versions(own: &str, versions: &[(usize, String)]) -> String {
  if versions.is_empty() {
    return own.to_string();
  }
  format!("{FUNCTION}{own}{}{FUNCTION_END}", list(versions))
}

/// A statement that gives the function called `name`, which does what `own` does, `versions`.
pub(super) fn give_versions(name: &str, own: &str, versions: &[(usize, String)]) -> String {
  if versions.is_empty() {
    return String::new();
  }
  format!(
    "{FUNCTION}{own}{NAMED}{name}{}{FUNCTION_END}",
    list(versions)
  )
}

/// The same as the last argument of a call, after the others: an object with them.
pub(super) fn argument(own: &str, versions: &[(usize, String)]) -> String {
  give_versions("", own, versions)
}

/// The function of the trait runtime that calls a method, up to its first argument, for a call
/// that asks for what has the number `asks`.
pub(super) fn dispatch(asks: Option<usize>) -> String {
  match asks {
    Some(asks) => format!("{DISPATCH}{asks}{DISPATCH}"),
    None => "call(".to_string(),
  }
}

fn list(versions: &[(usize, String)]) -> String {
  let mark = |(n, js): &(usize, String)| format!("{VERSION}{n}{VERSION_IS}{js}{VERSION_END}");
  versions.iter().map(mark).collect()
}

/// The numbers of what's asked for by a call, and of the versions there are.
#[derive(Default)]
pub(super) struct Numbers {
  pub(super) asked: HashSet<usize>,
  pub(super) versions: HashSet<usize>,
}

/// A version: of a function value, by its number, or of a function called by name, by its.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Any {
  Value(usize),
  Named(usize),
}

impl Numbers {
  /// Leaves only what's asked for by something that runs: a call in one of `texts`, or in a
  /// version that's asked for itself. (A function that calls what it's given may ask for a
  /// version in its own version alone.) `named` has the versions of functions called by name,
  /// each with its number.
  pub(super) fn keep_reached<'a>(
    &mut self,
    texts: impl Iterator<Item = &'a str>,
    named: impl Iterator<Item = (usize, &'a str)>,
  ) {
    // What's asked for, with the versions it's in.
    let mut asks: Vec<(Any, Vec<Any>)> = Vec::new();
    for text in texts {
      asked_in(text, None, &mut asks);
    }
    for (n, text) in named {
      asked_in(text, Some(Any::Named(n)), &mut asks);
    }
    let mut reached: HashSet<Any> = HashSet::new();
    loop {
      let before = (reached.len(), asks.len());
      asks.retain(|(asked, within)| {
        let runs = within.iter().all(|version| reached.contains(version));
        if runs {
          reached.insert(*asked);
        }
        !runs
      });
      if (reached.len(), asks.len()) == before {
        break;
      }
    }
    self.asked.retain(|n| reached.contains(&Any::Value(*n)));
  }
}

/// Adds the versions that `js`, which is in the version `of` if that's given, asks for.
fn asked_in(js: &str, of: Option<Any>, asks: &mut Vec<(Any, Vec<Any>)>) {
  let mut within: Vec<Any> = of.into_iter().collect();
  let mut rest = js;
  while let Some(at) = rest.find([CALL, DISPATCH, VERSION, VERSION_END, super::versions::MARK]) {
    let from = &rest[at..];
    let mark = from.chars().next().unwrap_or_default();
    rest = &from[mark.len_utf8()..];
    if mark == VERSION_END {
      within.pop();
      continue;
    }
    let digits = rest.find(|c: char| !c.is_ascii_digit());
    let (n, after) = rest.split_at(digits.unwrap_or(rest.len()));
    let n = n.parse().expect("a mark holds a number");
    rest = after;
    match mark {
      CALL => asks.push((Any::Value(n), within.clone())),
      DISPATCH => {
        asks.push((Any::Value(n), within.clone()));
        rest = &rest[DISPATCH.len_utf8()..];
      }
      VERSION => within.push(Any::Value(n)),
      _ => {
        asks.push((Any::Named(n), within.clone()));
        let end = rest.find(super::versions::MARK).unwrap_or(rest.len());
        rest = &rest[(end + 1).min(rest.len())..];
      }
    }
  }
}

/// Writes what the marks are for.
pub(super) struct Resolver {
  numbers: Numbers,
  /// The versions written.
  kept: HashSet<usize>,
  /// What each property is called: `__n1` is the first met.
  names: HashMap<usize, String>,
}

/// Something begun, with what's written of it so far.
enum Open {
  Call {
    asks: usize,
    js: String,
  },
  Function {
    own: String,
    name: Option<String>,
    versions: Vec<(usize, String)>,
  },
  Version {
    n: usize,
    js: String,
  },
}

impl Open {
  fn js(&mut self) -> &mut String {
    match self {
      Open::Call { js, .. } | Open::Version { js, .. } => js,
      Open::Function {
        name: Some(name), ..
      } => name,
      Open::Function { own, .. } => own,
    }
  }
}

impl Resolver {
  pub(super) fn new(mut numbers: Numbers) -> Self {
    numbers.versions.retain(|n| numbers.asked.contains(n));
    Resolver {
      numbers,
      kept: HashSet::new(),
      names: HashMap::new(),
    }
  }

  /// Whether there's nothing that has a version and is asked for it.
  pub(super) fn is_empty(&self) -> bool {
    self.numbers.versions.is_empty()
  }

  /// Leaves only the versions that have been written since the last time: whether that's
  /// fewer.
  pub(super) fn keep_written(&mut self) -> bool {
    let kept = std::mem::take(&mut self.kept);
    let fewer = kept.len() < self.numbers.versions.len();
    self.numbers.versions = kept;
    self.names.clear();
    fewer
  }

  /// The property that's the version with number `n`.
  fn name(&mut self, n: usize) -> String {
    let next = self.names.len() + 1;
    let name = self.names.entry(n);
    name.or_insert_with(|| format!("__n{}", next)).clone()
  }

  /// `js` without marks. `names`: the versions of the functions called by name, where they're
  /// known, which say whether two bodies that call them do the same.
  pub(super) fn resolve(&mut self, js: &str, names: Option<&NamedVersions>) -> String {
    let is_mark = |c: char| matches!(c, '\u{2}'..='\u{7}' | '\u{e}' | '\u{f}' | NAMED | DISPATCH);
    let mut out = String::with_capacity(js.len());
    let mut open: Vec<Open> = Vec::new();
    let mut rest = js;
    while let Some(at) = rest.find(is_mark) {
      let (before, from) = rest.split_at(at);
      open.last_mut().map_or(&mut out, Open::js).push_str(before);
      let mark = from.chars().next().unwrap_or_default();
      rest = &from[mark.len_utf8()..];
      if let Some((n, after)) = rest.split_once(DISPATCH).filter(|_| mark == DISPATCH) {
        let n: usize = n.parse().expect("a mark holds a number");
        let js = match self.numbers.versions.contains(&n) {
          true => format!("ask(\"{}\", ", self.name(n)),
          false => dispatch(None),
        };
        open.last_mut().map_or(&mut out, Open::js).push_str(&js);
        rest = after;
        continue;
      }
      let end = match mark {
        CALL => Some(CALLS),
        VERSION => Some(VERSION_IS),
        _ => None,
      };
      if let Some((n, after)) = end.and_then(|end| rest.split_once(end)) {
        let n = n.parse().expect("a mark holds a number");
        let js = String::new();
        open.push(match mark {
          CALL => Open::Call { asks: n, js },
          _ => Open::Version { n, js },
        });
        rest = after;
        continue;
      }
      if mark == FUNCTION {
        open.push(Open::Function {
          own: String::new(),
          name: None,
          versions: Vec::new(),
        });
        continue;
      }
      if mark == NAMED {
        if let Some(Open::Function { name, .. }) = open.last_mut() {
          *name = Some(String::new());
        }
        continue;
      }
      let done = match open.pop().expect("a mark ends what one began") {
        Open::Call { asks, js } => self.called(asks, js),
        Open::Function {
          own,
          name,
          versions,
        } => self.function(own, name, versions, names),
        Open::Version { n, js } => {
          if let Some(Open::Function { versions, .. }) = open.last_mut() {
            versions.push((n, js));
          }
          continue;
        }
      };
      open.last_mut().map_or(&mut out, Open::js).push_str(&done);
    }
    out.push_str(rest);
    out
  }

  /// `function`, called with what has the number `asks`.
  fn called(&mut self, asks: usize, function: String) -> String {
    if !self.numbers.versions.contains(&asks) {
      return function;
    }
    let version = self.name(asks);
    let within = function.strip_prefix('(').and_then(|f| f.strip_suffix(')'));
    match within.unwrap_or(&function) {
      name if is_name(name) => format!("({name}.{version} || {name})"),
      _ => format!("((f) => f.{version} || f)({function})"),
    }
  }

  /// The function `own`, or the one called `name`, with those of `versions` it needs.
  fn function(
    &mut self,
    own: String,
    name: Option<String>,
    versions: Vec<(usize, String)>,
    names: Option<&NamedVersions>,
  ) -> String {
    let named = |js: &str| names.map_or_else(|| js.to_string(), |names| names.with_names(js));
    let does = named(&own);
    let mut needed = Vec::new();
    for (n, js) in versions {
      if self.numbers.versions.contains(&n) && named(&js) != does {
        self.kept.insert(n);
        needed.push(format!("{}: {}", self.name(n), js));
      }
    }
    let needed = needed.join(", ");
    match (name, needed.is_empty()) {
      (None, true) => own,
      (None, false) => format!("Object.assign({own}, {{ {needed} }})"),
      (Some(_), true) => String::new(),
      (Some(name), false) if name.is_empty() => format!(", {{ {needed} }}"),
      (Some(name), false) => format!("Object.assign({name}, {{ {needed} }});"),
    }
  }
}

fn is_name(js: &str) -> bool {
  js.chars()
    .all(|c| c.is_alphanumeric() || c == '_' || c == '$')
}

#[cfg(test)]
mod tests {
  use super::*;

  fn resolve(js: &str, asked: &[usize], versions: &[usize]) -> String {
    let numbers = Numbers {
      asked: asked.iter().copied().collect(),
      versions: versions.iter().copied().collect(),
    };
    Resolver::new(numbers).resolve(js, None)
  }

  #[test]
  fn a_call_asks_only_for_what_there_is() {
    let js = format!("{}(1) + {}(2)", call(7, "by"), call(9, "pick(x)"));
    assert_eq!(resolve(&js, &[7, 9], &[]), "by(1) + pick(x)(2)");
    assert_eq!(
      resolve(&js, &[7, 9], &[7, 9]),
      "(by.__n1 || by)(1) + ((f) => f.__n2 || f)(pick(x))(2)"
    );
  }

  #[test]
  fn a_function_has_only_what_is_asked_for() {
    let versions = [(3, "b".to_string()), (4, "c".to_string())];
    let js = format!("go({})", with_versions("a", &versions));
    assert_eq!(resolve(&js, &[], &[3, 4]), "go(a)");
    assert_eq!(
      resolve(&js, &[4], &[3, 4]),
      "go(Object.assign(a, { __n1: c }))"
    );
  }

  #[test]
  fn a_statement_gives_a_function_its_versions() {
    let versions = [(5, "half__n1".to_string()), (6, "half".to_string())];
    let js = give_versions("half", "half", &versions);
    assert_eq!(resolve(&js, &[], &[5, 6]), "");
    assert_eq!(resolve(&js, &[6], &[5, 6]), "");
    assert_eq!(
      resolve(&js, &[5, 6], &[5, 6]),
      "Object.assign(half, { __n1: half__n1 });"
    );
  }

  #[test]
  fn only_what_runs_asks() {
    let again = |n| with_versions("f", &[(n, call(n, "g"))]);
    let mut numbers = Numbers {
      asked: [1, 2, 3].into(),
      versions: [1, 2, 3].into(),
    };
    // 1 is only asked for in itself, 2 is by what runs, and 3 is in a version that 2 calls.
    let text = format!(
      "{} {} {}",
      again(1),
      call(2, "h"),
      with_versions("f", &[(2, "\u{1}0\u{1}".to_string())])
    );
    let named = [(0, call(3, "k")), (1, call(1, "k"))];
    let named = named.iter().map(|(n, js)| (*n, js.as_str()));
    numbers.keep_reached([text.as_str()].into_iter(), named);
    assert_eq!(numbers.asked, [2, 3].into());
  }

  #[test]
  fn functions_and_calls_in_others() {
    let inner = with_versions("x => x", &[(1, format!("x => {}(x)", call(2, "g")))]);
    let js = format!("{}(0)", call(2, &format!("make({})", inner)));
    assert_eq!(
      resolve(&js, &[1, 2], &[1, 2]),
      "((f) => f.__n1 || f)(make(Object.assign(x => x, { __n2: x => (g.__n1 || g)(x) })))(0)"
    );
  }
}
