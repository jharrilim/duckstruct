//! Ids for the names of written functions and types (`__ds_json_to…`) that come from what
//! they're for, not from how many were written before: so a type added to a program leaves
//! the names of the others' functions, and what calls them, as they were.

use data_structures::{FxHashMap, FxHashSet};

/// A hash of `text` that's the same on every run and every machine (FNV-1a).
pub(crate) fn stable_hash(text: &str) -> u64 {
  let mut h: u64 = 0xcbf2_9ce4_8422_2325;
  for b in text.bytes() {
    h ^= u64::from(b);
    h = h.wrapping_mul(0x0000_0100_0000_01b3);
  }
  h
}

/// The id given to each key so far.
#[derive(Default)]
pub(crate) struct StableIds {
  by_key: FxHashMap<String, String>,
  taken: FxHashSet<String>,
}

impl StableIds {
  /// The id of `key`, and whether it's new: 40 bits of its hash, as 10 hex digits, with a
  /// number after them if another key's hash came to the same.
  pub(crate) fn id(&mut self, key: &str) -> (String, bool) {
    if let Some(id) = self.by_key.get(key) {
      return (id.clone(), false);
    }
    let base = format!("{:010x}", stable_hash(key) >> 24);
    let mut id = base.clone();
    let mut n = 2;
    while !self.taken.insert(id.clone()) {
      id = format!("{}_{}", base, n);
      n += 1;
    }
    self.by_key.insert(key.to_string(), id.clone());
    (id, true)
  }

  /// Each key and its id.
  pub(crate) fn iter(&self) -> impl Iterator<Item = (&String, &String)> {
    self.by_key.iter()
  }
}
