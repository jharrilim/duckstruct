use indexmap::{IndexMap, IndexSet};

use rustc_hash::FxHasher;
use std::hash::BuildHasherDefault;

pub mod arena {
  pub use la_arena::*;
}

pub type FxBuildHasher = BuildHasherDefault<FxHasher>;
pub type FxIndexMap<K, V> = IndexMap<K, V, FxBuildHasher>;
/// A set whose items are numbered in the order they were first put in.
pub type FxIndexSet<T> = IndexSet<T, FxBuildHasher>;
/// A `HashMap` hashed with Fx: much faster than the default for the short keys a compiler
/// has (names, indices), and the same from run to run.
pub type FxHashMap<K, V> = std::collections::HashMap<K, V, FxBuildHasher>;
/// A `HashSet` hashed with Fx (see [`FxHashMap`]).
pub type FxHashSet<T> = std::collections::HashSet<T, FxBuildHasher>;

#[macro_export]
macro_rules! index_map {
  ($($key:expr => $value:expr),* $(,)?) => {{
    let mut map = FxIndexMap::default();
    $(
      map.insert($key, $value);
    )*
    map
  }};
}
