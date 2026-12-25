//! The tables a [`super::Frame`] keeps of what its names stand for.

use std::fmt;
use std::ops::Index;
use std::rc::Rc;

use data_structures::FxBuildHasher;
use imbl::shared_ptr::RcK;
use imbl::GenericHashMap;

/// What names stand for, in the order they were first given.
///
/// Copies share what they have, and a change to one copies only the part of it that
/// changes: a closure has a copy of every name it can see (see [`super::Scope::flatten`]),
/// and a frame is copied whenever a scope that shares it changes it, so a copy of the
/// outermost frame, which has every name a program defines at the top, mustn't take as
/// long as it has names.
pub(crate) struct Names<T> {
  map: GenericHashMap<Rc<str>, (u64, T), FxBuildHasher, RcK>,
  /// What the next name given is numbered, for going over them in order.
  next: u64,
}

impl<T> Default for Names<T> {
  fn default() -> Self {
    Self {
      map: GenericHashMap::default(),
      next: 0,
    }
  }
}

impl<T: Clone> Clone for Names<T> {
  fn clone(&self) -> Self {
    Self {
      map: self.map.clone(),
      next: self.next,
    }
  }
}

impl<T: Clone + fmt::Debug> fmt::Debug for Names<T> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_map().entries(self.iter()).finish()
  }
}

impl<T: Clone> Names<T> {
  // Most tables a frame has are empty, and are asked about every name looked up through
  // it: an empty one answers without working out where the name would be.
  pub fn get(&self, name: &str) -> Option<&T> {
    if self.map.is_empty() {
      return None;
    }
    self.map.get(name).map(|(_, value)| value)
  }

  pub fn contains_key(&self, name: &str) -> bool {
    !self.map.is_empty() && self.map.contains_key(name)
  }

  /// Has `name` stand for `value`. A name it has already keeps its place in the order.
  pub fn insert(&mut self, name: Rc<str>, value: T) {
    if let Some((_, old)) = self.map.get_mut(&*name) {
      *old = value;
      return;
    }
    self.map.insert(name, (self.next, value));
    self.next += 1;
  }

  pub fn remove(&mut self, name: &str) -> Option<T> {
    // Looked for first: removing copies the part of a shared table the name would be in,
    // whether or not it's there.
    if !self.contains_key(name) {
      return None;
    }
    self.map.remove(name).map(|(_, value)| value)
  }

  /// Every name and what it stands for, in the order they were given.
  pub fn iter(&self) -> impl Iterator<Item = (&Rc<str>, &T)> {
    self.iter_if(|_, _| true)
  }

  /// Those `wanted`, in the order they were given: only they're sorted.
  pub fn iter_if(
    &self,
    mut wanted: impl FnMut(&Rc<str>, &T) -> bool,
  ) -> impl Iterator<Item = (&Rc<str>, &T)> {
    let entries = self.map.iter().map(|(n, (at, v))| (*at, n, v));
    let mut entries: Vec<_> = entries.filter(|(_, n, v)| wanted(n, v)).collect();
    entries.sort_unstable_by_key(|(at, ..)| *at);
    entries.into_iter().map(|(_, name, value)| (name, value))
  }

  #[cfg(any(test, debug_assertions))]
  pub fn keys(&self) -> impl Iterator<Item = &Rc<str>> {
    self.iter().map(|(name, _)| name)
  }

  pub fn is_empty(&self) -> bool {
    self.map.is_empty()
  }
}

impl<T: Clone> Extend<(Rc<str>, T)> for Names<T> {
  fn extend<I: IntoIterator<Item = (Rc<str>, T)>>(&mut self, entries: I) {
    for (name, value) in entries {
      self.insert(name, value);
    }
  }
}

impl<T: Clone> Index<&str> for Names<T> {
  type Output = T;

  fn index(&self, name: &str) -> &T {
    self.get(name).expect("no such name")
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn names_keep_the_order_they_were_first_given() {
    let mut names = Names::default();
    for (name, value) in [("c", 1), ("a", 2), ("b", 3), ("a", 4)] {
      names.insert(name.into(), value);
    }
    names.remove("c");
    names.insert("c".into(), 5);
    let all: Vec<_> = names.iter().map(|(n, v)| (n.to_string(), *v)).collect();
    assert_eq!(all, [("a".into(), 4), ("b".into(), 3), ("c".into(), 5)]);
  }

  #[test]
  fn some_names_keep_their_order_too() {
    let mut names = Names::default();
    for (at, name) in ["d", "a", "c", "b"].into_iter().enumerate() {
      names.insert(name.into(), at);
    }
    let some: Vec<_> = names
      .iter_if(|name, at| &**name != "a" && *at < 3)
      .collect();
    assert_eq!(some, [(&"d".into(), &0), (&"c".into(), &2)]);
  }

  #[test]
  fn copies_change_on_their_own() {
    let mut names = Names::default();
    names.insert("a".into(), 1);
    let mut copy = names.clone();
    copy.insert("a".into(), 2);
    copy.insert("b".into(), 3);
    assert_eq!(names.get("a"), Some(&1));
    assert_eq!(names.get("b"), None);
    assert_eq!(copy["a"], 2);
    assert_eq!(copy.keys().count(), 2);
  }
}
