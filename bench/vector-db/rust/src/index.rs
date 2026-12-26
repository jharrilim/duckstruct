//! What the database holds: ids, tags and vectors.

use std::collections::{BTreeMap, HashMap};

use serde::Serialize;

use crate::graph::Graph;
use crate::rows::Rows;
use crate::vectors::scaled;
use crate::{exact, graph::Match};

pub type Tags = BTreeMap<String, String>;

#[derive(Default)]
pub struct Index {
  pub dimensions: usize,
  pub ids: Vec<String>,
  /// All of their numbers, one vector after another: see `rows`.
  pub vectors: Vec<f32>,
  pub tags: Vec<Tags>,
  pub removed: Vec<bool>,
  pub removed_count: usize,
  pub places: HashMap<String, usize>,
  pub graph: Graph,
}

pub struct Wanted {
  pub query: Vec<f32>,
  pub k: usize,
  pub tags: Tags,
  pub candidates: usize,
  pub exact: bool,
}

#[derive(Serialize)]
pub struct Found<'a> {
  pub id: &'a str,
  pub score: f32,
  pub tags: &'a Tags,
}

#[derive(Serialize)]
pub struct Kept<'a> {
  pub id: &'a str,
  pub vector: &'a [f32],
  pub tags: &'a Tags,
}

impl Index {
  pub fn new(dimensions: usize) -> Index {
    Index {
      dimensions,
      ..Index::default()
    }
  }

  pub fn rows(&self) -> Rows<'_> {
    Rows::new(&self.vectors, self.dimensions)
  }

  /// Adds a vector in place of the one that had its id: `true` if there was one.
  pub fn put(&mut self, id: String, vector: Vec<f32>, tags: Tags) -> bool {
    let replaced = self.remove(&id);
    self.places.insert(id.clone(), self.ids.len());
    self.ids.push(id);
    self.vectors.extend(vector);
    self.tags.push(tags);
    self.removed.push(false);
    self.graph.add(Rows::new(&self.vectors, self.dimensions));
    replaced
  }

  pub fn remove(&mut self, id: &str) -> bool {
    let Some(place) = self.places.remove(id) else {
      return false;
    };
    self.removed[place] = true;
    self.removed_count += 1;
    true
  }

  /// Takes the removed vectors' places back, once they're over a quarter of them.
  pub fn pack(&mut self) {
    if self.removed_count * 4 <= self.ids.len() {
      return;
    }
    let removed = std::mem::take(&mut self.removed);
    fn kept<T>(xs: &mut Vec<T>, removed: &[bool]) {
      let mut gone = removed.iter();
      xs.retain(|_| !gone.next().unwrap());
    }
    kept(&mut self.ids, &removed);
    let rows = self.rows().iter().zip(&removed);
    self.vectors = rows
      .filter(|(_, &gone)| !gone)
      .flat_map(|(row, _)| row)
      .copied()
      .collect();
    kept(&mut self.tags, &removed);
    self.removed = vec![false; self.ids.len()];
    self.removed_count = 0;
    self.places = self
      .ids
      .iter()
      .enumerate()
      .map(|(i, id)| (id.clone(), i))
      .collect();
    self.graph = Graph::of(self.rows());
  }

  pub fn get(&self, id: &str) -> Option<Kept<'_>> {
    let place = *self.places.get(id)?;
    Some(Kept {
      id: &self.ids[place],
      vector: self.rows().row(place as u32),
      tags: &self.tags[place],
    })
  }

  pub fn search(&self, wanted: &Wanted) -> Vec<Found<'_>> {
    self
      .matches(wanted)
      .into_iter()
      .map(|Match { score, place }| {
        let place = place as usize;
        Found {
          id: &self.ids[place],
          score,
          tags: &self.tags[place],
        }
      })
      .collect()
  }

  fn matches(&self, wanted: &Wanted) -> Vec<Match> {
    let Wanted {
      query,
      k,
      tags,
      candidates,
      exact,
    } = wanted;
    let fits = |place: usize| {
      !self.removed[place]
        && tags
          .iter()
          .all(|(name, value)| self.tags[place].get(name) == Some(value))
    };
    if !exact {
      // A walk takes some 8 times as long for each vector it meets as comparing with every
      // one does.
      let (width, most) = (*candidates.max(k), self.rows().len() / 8);
      let walked = self.graph.search(self.rows(), query, width, most, fits);
      if let Some(mut found) = walked {
        found.truncate(*k);
        return found;
      }
    }
    exact::search(self.rows(), query, *k, fits)
  }

  /// `vector` made ready to add, or to search with. The error says what's wrong with it.
  pub fn fitting(&self, vector: &[f32]) -> Result<Vec<f32>, String> {
    if vector.len() != self.dimensions {
      let (has, wants) = (vector.len(), self.dimensions);
      return Err(format!("`vector` has {has} numbers, not {wants}"));
    }
    scaled(vector)
      .ok_or_else(|| "`vector` is all zeros, or has a number that's too large".to_string())
  }
}
