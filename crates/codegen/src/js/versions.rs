//! The versions of a function made for the number types of its calls' arguments
//! (`half__n1`; see `JsGenerator::version_of`): which of them do the same, and what each is
//! called.
//!
//! What a version does isn't known until its body is written, and the body may call other
//! versions, or itself. So a call is written with a mark for the version it runs, the bodies
//! are written one after another, and only once there are no more of them is each given a
//! name, and the marks replaced.

use std::collections::{HashMap, HashSet};

use data_structures::FxIndexMap;
use tycheck::typed_db::TypedDatabaseIdx;

/// What's around a version's number in its mark. Never in the output otherwise: strings are
/// written with their control characters escaped.
pub(super) const MARK: char = '\u{1}';

/// In a mark, what's between the version's number and what the call has the function by, where
/// that isn't its name: a parameter it was given for, say. That's called if the version is no
/// other than the function, whose name may mean something else there.
const OR: char = '\u{10}';

/// A version of a function.
#[derive(Clone)]
struct Version {
  /// The function it's of.
  of: Of,
  /// Its body, as checked for the arguments' types.
  body: TypedDatabaseIdx,
  written: Option<Written>,
}

/// A version as written, with marks for the versions it calls.
#[derive(Clone)]
struct Written {
  /// What the body returns: what's compared with the others'.
  text: String,
  /// The parameters, as in the function's own definition.
  params: String,
  /// The runtimes it needs.
  runtimes: HashSet<&'static str>,
}

/// A function as definition, and whether it's the one that blocks (`name__sync`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(super) struct Of {
  pub(super) def: TypedDatabaseIdx,
  pub(super) blocking: bool,
}

/// A function that has versions.
#[derive(Clone)]
struct Shared {
  /// What it goes by in the output.
  name: String,
  /// Its own body, as written, for calls that have no version.
  text: Option<String>,
}

#[derive(Clone, Default)]
pub(super) struct Versions {
  all: Vec<Version>,
  by_body: HashMap<(TypedDatabaseIdx, bool), usize>,
  /// In the order their first versions were met, so that what's named as they're written has the
  /// same names every time.
  shared: FxIndexMap<Of, Shared>,
}

/// A body to be written.
pub(super) enum Unwritten {
  /// The function's own.
  Shared { of: Of },
  Version {
    n: usize,
    of: Of,
    body: TypedDatabaseIdx,
  },
}

impl Versions {
  /// The mark of the version checked as `body`, if a call of it has been met. `by` is what the
  /// call has the function by, where that isn't its name.
  pub(super) fn mark_of(
    &self,
    body: &TypedDatabaseIdx,
    blocking: bool,
    by: Option<&str>,
  ) -> Option<String> {
    let n = self.by_body.get(&(*body, blocking))?;
    Some(mark(*n, by))
  }

  /// Adds the version of a function (`name` in the output) checked as `body`: its mark.
  pub(super) fn add(
    &mut self,
    of: Of,
    name: String,
    body: TypedDatabaseIdx,
    by: Option<&str>,
  ) -> String {
    let n = self.all.len();
    self.all.push(Version {
      of,
      body,
      written: None,
    });
    self.by_body.insert((body, of.blocking), n);
    self.shared.entry(of).or_insert(Shared { name, text: None });
    mark(n, by)
  }

  /// Each version written, by its number.
  pub(super) fn texts(&self) -> impl Iterator<Item = (usize, &str)> {
    let texts = self.all.iter().enumerate();
    texts.filter_map(|(n, v)| Some((n, v.written.as_ref()?.text.as_str())))
  }

  /// Has each body written be what `rewrite` gives for it.
  pub(super) fn rewrite(&mut self, mut rewrite: impl FnMut(&str) -> String) {
    for text in self.shared.values_mut().filter_map(|s| s.text.as_mut()) {
      *text = rewrite(text);
    }
    for written in self.all.iter_mut().filter_map(|v| v.written.as_mut()) {
      written.text = rewrite(&written.text);
    }
  }

  /// The next body to write, from the `from`th version on.
  pub(super) fn unwritten(&self, from: usize) -> Option<Unwritten> {
    let (n, v) = (from..).zip(self.all.get(from..)?).next()?;
    Some(if self.shared[&v.of].text.is_none() {
      Unwritten::Shared { of: v.of }
    } else {
      Unwritten::Version {
        n,
        of: v.of,
        body: v.body,
      }
    })
  }

  pub(super) fn write_shared(&mut self, of: Of, text: String) {
    if let Some(shared) = self.shared.get_mut(&of) {
      shared.text = Some(text);
    }
  }

  pub(super) fn write(
    &mut self,
    n: usize,
    text: String,
    params: String,
    runtimes: HashSet<&'static str>,
  ) {
    self.all[n].written = Some(Written {
      text,
      params,
      runtimes,
    });
  }

  /// Which version each is emitted as, the first of those that do the same, or `None` for
  /// one that does what its function's own body does.
  ///
  /// They're all taken to be the same as their function until they turn out not to be, by
  /// their text or by the versions they call: so two that call themselves, and are otherwise
  /// alike, are one.
  fn emitted_as(&self) -> Vec<Option<usize>> {
    let shared_names: Vec<&str> = self
      .all
      .iter()
      .map(|v| self.shared[&v.of].name.as_str())
      .collect();
    let parts = |text: &str| {
      let mut calls = Vec::new();
      let plain = replace_marks(text, |n, by, at| {
        calls.push((at, n));
        by.unwrap_or(shared_names[n]).to_string()
      });
      (plain, calls)
    };
    let shared: Vec<_> = self
      .shared
      .iter()
      .map(|(of, s)| (*of, parts(s.text.as_deref().unwrap_or_default())))
      .collect();
    let versions: Vec<_> = self
      .all
      .iter()
      .map(|v| {
        let text = v.written.as_ref().map_or("", |w| w.text.as_str());
        (v.of, parts(text))
      })
      .collect();

    let mut found: Vec<Option<usize>> = vec![None; versions.len()];
    loop {
      // The versions called, other than those that are their function's own body.
      let called = |calls: &[(usize, usize)]| -> Vec<(usize, usize)> {
        calls
          .iter()
          .filter_map(|(at, n)| Some((*at, found[*n]?)))
          .collect()
      };
      let mut same = HashMap::new();
      for (of, (plain, calls)) in &shared {
        same.insert((*of, None, plain.as_str(), called(calls)), None);
      }
      let next: Vec<Option<usize>> = versions
        .iter()
        .enumerate()
        .map(|(n, (of, (plain, calls)))| {
          *same
            .entry((*of, found[n], plain.as_str(), called(calls)))
            .or_insert(Some(n))
        })
        .collect();
      if next == found {
        return found;
      }
      found = next;
    }
  }

  /// Names the versions, now that all are written: none a name in `taken`, those of the
  /// program's definitions.
  pub(super) fn name(self, taken: &HashSet<String>) -> NamedVersions {
    let emitted_as = self.emitted_as();
    let mut counts: HashMap<Of, usize> = HashMap::new();
    let mut names: Vec<String> = Vec::with_capacity(self.all.len());
    for (n, version) in self.all.iter().enumerate() {
      let base = &self.shared[&version.of].name;
      let name = match emitted_as[n] {
        None => base.clone(),
        Some(first) if first < n => names[first].clone(),
        Some(_) => {
          let count = counts.entry(version.of).or_default();
          loop {
            *count += 1;
            let name = format!("{}__n{}", base, count);
            if !taken.contains(&name) {
              break name;
            }
          }
        }
      };
      names.push(name);
    }
    NamedVersions {
      names,
      emitted_as,
      written: self
        .all
        .into_iter()
        .map(|v| Some((v.of, v.written?)))
        .collect(),
    }
  }
}

/// The versions once they have names.
pub(super) struct NamedVersions {
  names: Vec<String>,
  emitted_as: Vec<Option<usize>>,
  /// Each one's body, until it's emitted.
  written: Vec<Option<(Of, Written)>>,
}

/// A version to emit.
pub(super) struct NamedVersion {
  pub(super) of: Of,
  pub(super) name: String,
  pub(super) params: String,
  pub(super) body: String,
  pub(super) runtimes: HashSet<&'static str>,
}

impl NamedVersions {
  /// `js` with the names of the versions it calls. Those not emitted yet, and those they
  /// call in turn, are added to `emit`.
  pub(super) fn resolve(&mut self, js: &str, emit: &mut Vec<NamedVersion>) -> String {
    let mut called = Vec::new();
    let resolved = self.names_in(js, &mut called);
    let mut i = 0;
    while let Some(n) = called.get(i).copied() {
      i += 1;
      let Some((of, written)) = self.emitted_as[n].and_then(|first| self.written[first].take())
      else {
        continue;
      };
      let body = self.names_in(&written.text, &mut called);
      emit.push(NamedVersion {
        of,
        name: self.names[n].clone(),
        params: written.params,
        body,
        runtimes: written.runtimes,
      });
    }
    resolved
  }

  /// `js` with the names of the versions it calls.
  pub(super) fn with_names(&self, js: &str) -> String {
    self.names_in(js, &mut Vec::new())
  }

  fn names_in(&self, js: &str, called: &mut Vec<usize>) -> String {
    replace_marks(js, |n, by, _| {
      called.push(n);
      match by {
        Some(by) if self.emitted_as[n].is_none() => by.to_string(),
        _ => self.names[n].clone(),
      }
    })
  }
}

fn mark(n: usize, by: Option<&str>) -> String {
  match by {
    Some(by) => format!("{MARK}{n}{OR}{by}{MARK}"),
    None => format!("{MARK}{n}{MARK}"),
  }
}

/// `js` with each mark replaced by what `name` gives for its version, what the call has the
/// function by, and where that goes.
fn replace_marks(js: &str, mut name: impl FnMut(usize, Option<&str>, usize) -> String) -> String {
  let mut out = String::with_capacity(js.len());
  for (i, part) in js.split(MARK).enumerate() {
    if i % 2 == 0 {
      out.push_str(part);
    } else {
      let (n, by) = match part.split_once(OR) {
        Some((n, by)) => (n, Some(by)),
        None => (part, None),
      };
      let n = n.parse().expect("a mark holds a version's number");
      out.push_str(&name(n, by, out.len()));
    }
  }
  out
}

#[cfg(test)]
mod tests {
  use super::*;
  use data_structures::arena::RawIdx;

  #[test]
  fn functions_are_rewritten_in_the_order_they_were_met() {
    let mut versions = Versions::default();
    let numbers = [7, 3, 9, 1, 8, 2, 6, 4, 5, 0];
    for n in numbers {
      let of = Of {
        def: TypedDatabaseIdx::from_raw(RawIdx::from(n)),
        blocking: false,
      };
      let body = TypedDatabaseIdx::from_raw(RawIdx::from(n + 10));
      versions.add(of, format!("f{n}"), body, None);
      versions.write_shared(of, n.to_string());
    }
    let mut seen = Vec::new();
    versions.rewrite(|text| {
      seen.push(text.to_string());
      text.to_string()
    });
    assert_eq!(seen, numbers.map(|n| n.to_string()));
  }
}
