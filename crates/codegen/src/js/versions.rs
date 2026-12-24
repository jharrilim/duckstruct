//! The versions of a function made for the number types of its calls' arguments
//! (`half__n1`; see `JsGenerator::version_of`): which of them do the same, and what each is
//! called.
//!
//! What a version does isn't known until its body is written, and the body may call other
//! versions, or itself. So a call is written with a mark for the version it runs, the bodies
//! are written one after another, and only once there are no more of them is each given a
//! name, and the marks replaced.

use std::collections::{HashMap, HashSet};

use tycheck::typed_db::TypedDatabaseIdx;

/// What's around a version's number in its mark. Never in the output otherwise: strings are
/// written with their control characters escaped.
const MARK: char = '\u{1}';

/// A version of a function.
struct Version {
  /// The function it's of.
  def: TypedDatabaseIdx,
  /// Its body, as checked for the arguments' types.
  body: TypedDatabaseIdx,
  written: Option<Written>,
}

/// A version as written, with marks for the versions it calls.
struct Written {
  /// What the body returns: what's compared with the others'.
  text: String,
  /// The parameters, as in the function's own definition.
  params: String,
  /// The runtimes it needs.
  runtimes: HashSet<&'static str>,
}

/// A function that has versions.
struct Shared {
  /// What it goes by in the output.
  name: String,
  /// Its own body, as written, for calls that have no version.
  text: Option<String>,
}

#[derive(Default)]
pub(super) struct Versions {
  all: Vec<Version>,
  by_body: HashMap<TypedDatabaseIdx, usize>,
  shared: HashMap<TypedDatabaseIdx, Shared>,
}

/// A body to be written.
pub(super) enum Unwritten {
  /// The function's own.
  Shared { def: TypedDatabaseIdx },
  Version {
    n: usize,
    def: TypedDatabaseIdx,
    body: TypedDatabaseIdx,
  },
}

impl Versions {
  /// The mark of the version checked as `body`, if a call of it has been met.
  pub(super) fn mark_of(&self, body: &TypedDatabaseIdx) -> Option<String> {
    self.by_body.get(body).map(|n| mark(*n))
  }

  /// Adds the version of `def` (`name` in the output) checked as `body`: its mark.
  pub(super) fn add(
    &mut self,
    def: TypedDatabaseIdx,
    name: String,
    body: TypedDatabaseIdx,
  ) -> String {
    let n = self.all.len();
    self.all.push(Version {
      def,
      body,
      written: None,
    });
    self.by_body.insert(body, n);
    self
      .shared
      .entry(def)
      .or_insert(Shared { name, text: None });
    mark(n)
  }

  /// The next body to write, from the `from`th version on.
  pub(super) fn unwritten(&self, from: usize) -> Option<Unwritten> {
    let (n, v) = (from..).zip(self.all.get(from..)?).next()?;
    Some(if self.shared[&v.def].text.is_none() {
      Unwritten::Shared { def: v.def }
    } else {
      Unwritten::Version {
        n,
        def: v.def,
        body: v.body,
      }
    })
  }

  pub(super) fn write_shared(&mut self, def: TypedDatabaseIdx, text: String) {
    if let Some(shared) = self.shared.get_mut(&def) {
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
      .map(|v| self.shared[&v.def].name.as_str())
      .collect();
    let parts = |text: &str| {
      let mut calls = Vec::new();
      let plain = replace_marks(text, |n, at| {
        calls.push((at, n));
        shared_names[n]
      });
      (plain, calls)
    };
    let shared: Vec<_> = self
      .shared
      .iter()
      .map(|(def, s)| (*def, parts(s.text.as_deref().unwrap_or_default())))
      .collect();
    let versions: Vec<_> = self
      .all
      .iter()
      .map(|v| {
        let text = v.written.as_ref().map_or("", |w| w.text.as_str());
        (v.def, parts(text))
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
      for (def, (plain, calls)) in &shared {
        same.insert((*def, None, plain.as_str(), called(calls)), None);
      }
      let next: Vec<Option<usize>> = versions
        .iter()
        .enumerate()
        .map(|(n, (def, (plain, calls)))| {
          *same
            .entry((*def, found[n], plain.as_str(), called(calls)))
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
    let mut counts: HashMap<TypedDatabaseIdx, usize> = HashMap::new();
    let mut names: Vec<String> = Vec::with_capacity(self.all.len());
    for (n, version) in self.all.iter().enumerate() {
      let base = &self.shared[&version.def].name;
      let name = match emitted_as[n] {
        None => base.clone(),
        Some(first) if first < n => names[first].clone(),
        Some(_) => {
          let count = counts.entry(version.def).or_default();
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
      written: self.all.into_iter().map(|v| v.written).collect(),
    }
  }
}

/// The versions once they have names.
pub(super) struct NamedVersions {
  names: Vec<String>,
  emitted_as: Vec<Option<usize>>,
  /// Each one's body, until it's emitted.
  written: Vec<Option<Written>>,
}

/// A version to emit.
pub(super) struct NamedVersion {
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
    let resolved = self.with_names(js, &mut called);
    let mut i = 0;
    while let Some(n) = called.get(i).copied() {
      i += 1;
      let Some(written) = self.emitted_as[n].and_then(|first| self.written[first].take()) else {
        continue;
      };
      let body = self.with_names(&written.text, &mut called);
      emit.push(NamedVersion {
        name: self.names[n].clone(),
        params: written.params,
        body,
        runtimes: written.runtimes,
      });
    }
    resolved
  }

  fn with_names(&self, js: &str, called: &mut Vec<usize>) -> String {
    replace_marks(js, |n, _| {
      called.push(n);
      &self.names[n]
    })
  }
}

fn mark(n: usize) -> String {
  format!("{MARK}{n}{MARK}")
}

/// `js` with each mark replaced by what `name` gives for its version, and where that goes.
fn replace_marks<'a>(js: &str, mut name: impl FnMut(usize, usize) -> &'a str) -> String {
  let mut out = String::with_capacity(js.len());
  for (i, part) in js.split(MARK).enumerate() {
    if i % 2 == 0 {
      out.push_str(part);
    } else {
      let n = part.parse().expect("a mark holds a version's number");
      out.push_str(name(n, out.len()));
    }
  }
  out
}
