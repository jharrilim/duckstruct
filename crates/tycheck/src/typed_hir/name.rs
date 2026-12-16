//! Names types are made of: a struct's, a trait's and a type parameter's.

use data_structures::FxHashSet;
use std::borrow::Borrow;
use std::fmt;
use std::hash::{Hash, Hasher};
use std::ops::Deref;
use std::sync::{LazyLock, Mutex};

/// A name a type has in it (`Ty::Instance`'s, `Ty::Trait`'s, `Ty::Param`'s), kept once
/// for every type that has it.
///
/// Types are copied all the time, and a name in one was copied with it, letter by letter.
/// The names a program's types have are those its source and the standard library write,
/// so there are only so many, and each is kept for as long as the process runs: a name is
/// only where its letters are, and copying it is copying that. Two names are the same name
/// when they're in the same place, so they're compared without reading them; they're
/// hashed and put in order by what they say, so neither depends on where they are.
#[derive(Clone, Copy)]
pub struct Name(&'static str);

/// Every name there is, each once.
static NAMES: LazyLock<Mutex<FxHashSet<&'static str>>> = LazyLock::new(Default::default);

impl Name {
  pub fn new(name: &str) -> Name {
    let mut names = NAMES
      .lock()
      .unwrap_or_else(|poisoned| poisoned.into_inner());
    if let Some(kept) = names.get(name) {
      return Name(kept);
    }
    let kept: &'static str = Box::leak(name.into());
    names.insert(kept);
    Name(kept)
  }

  pub fn as_str(&self) -> &'static str {
    self.0
  }
}

impl PartialEq for Name {
  fn eq(&self, other: &Name) -> bool {
    std::ptr::eq(self.0, other.0)
  }
}

impl Eq for Name {}

impl Hash for Name {
  fn hash<H: Hasher>(&self, state: &mut H) {
    self.0.hash(state)
  }
}

impl PartialOrd for Name {
  fn partial_cmp(&self, other: &Name) -> Option<std::cmp::Ordering> {
    Some(self.cmp(other))
  }
}

impl Ord for Name {
  fn cmp(&self, other: &Name) -> std::cmp::Ordering {
    self.0.cmp(other.0)
  }
}

impl Deref for Name {
  type Target = str;

  fn deref(&self) -> &str {
    self.0
  }
}

impl AsRef<str> for Name {
  fn as_ref(&self) -> &str {
    self.0
  }
}

impl Borrow<str> for Name {
  fn borrow(&self) -> &str {
    self.0
  }
}

impl fmt::Display for Name {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(self.0, f)
  }
}

impl fmt::Debug for Name {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Debug::fmt(self.0, f)
  }
}

impl From<&str> for Name {
  fn from(name: &str) -> Name {
    Name::new(name)
  }
}

impl From<&String> for Name {
  fn from(name: &String) -> Name {
    Name::new(name)
  }
}

impl From<String> for Name {
  fn from(name: String) -> Name {
    Name::new(&name)
  }
}

impl From<Name> for String {
  fn from(name: Name) -> String {
    name.0.to_string()
  }
}

impl PartialEq<str> for Name {
  fn eq(&self, other: &str) -> bool {
    self.0 == other
  }
}

impl PartialEq<&str> for Name {
  fn eq(&self, other: &&str) -> bool {
    self.0 == *other
  }
}

impl PartialEq<String> for Name {
  fn eq(&self, other: &String) -> bool {
    self.0 == other
  }
}

impl PartialEq<Name> for str {
  fn eq(&self, other: &Name) -> bool {
    self == other.0
  }
}

impl PartialEq<Name> for &str {
  fn eq(&self, other: &Name) -> bool {
    *self == other.0
  }
}

impl PartialEq<Name> for String {
  fn eq(&self, other: &Name) -> bool {
    self == other.0
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn a_name_is_kept_once() {
    let (a, b) = (Name::new("Duck"), Name::from(String::from("Duck")));
    assert_eq!(a, b);
    assert!(std::ptr::eq(a.as_str(), b.as_str()));
    assert_ne!(a, Name::new("Goose"));
    assert_eq!(a, "Duck");
    assert_eq!(format!("{a} {a:?}"), "Duck \"Duck\"");
  }

  #[test]
  fn names_are_in_the_order_of_what_they_say() {
    let mut names = vec![Name::new("b"), Name::new("c"), Name::new("a")];
    names.sort();
    assert_eq!(names, ["a", "b", "c"]);
  }
}
