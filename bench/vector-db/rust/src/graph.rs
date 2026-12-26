//! HNSW, as `examples/vector-db/src/graph.ds` has it.

use std::cmp::{Ordering, Reverse};
use std::collections::BinaryHeap;

use crate::rows::Rows;
use crate::sample::bits;
use crate::vectors::dot;

/// How many links a new vector gets on each layer. One may have twice as many on the lowest.
const LINKS: usize = 16;
/// How many of the nearest are found to choose a new vector's links from.
const CANDIDATES: usize = 100;

const NONE: i32 = -1;

/// Where a vector is, and how well it matches. The greater is the better, and of two as good, the
/// one that was added first.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Match {
  pub score: f32,
  pub place: u32,
}

impl Eq for Match {}

impl Ord for Match {
  fn cmp(&self, other: &Self) -> Ordering {
    self
      .score
      .total_cmp(&other.score)
      .then(other.place.cmp(&self.place))
  }
}

impl PartialOrd for Match {
  fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
    Some(self.cmp(other))
  }
}

#[derive(Default)]
pub struct Graph {
  /// `layers[l][place]` is what a vector has links to on layer `l`, where 0 is the lowest.
  pub layers: Vec<Vec<Vec<u32>>>,
  /// One that's on the highest layer.
  pub entry: u32,
  /// Only the first of several that are the same is on the layers. The next of them, or `NONE`.
  pub same: Vec<i32>,
}

fn top_layer(place: usize) -> usize {
  let digits = bits(1, place as i32);
  (0..7)
    .take_while(|top| digits >> (top * 4) & 15 == 0)
    .count()
}

/// Whether a walk met what it was asked to.
enum Walk {
  Done(BinaryHeap<Reverse<Match>>),
  TooMany,
}

impl Graph {
  /// Adds the last of `vectors`, having the others.
  pub fn add(&mut self, vectors: Rows<'_>) {
    let place = vectors.len() - 1;
    let vector = vectors.row(place as u32);
    let top = top_layer(place);
    let had = self.layers.len();
    let near: Vec<Vec<Match>> = (0..(top + 1).min(had))
      .map(|layer| {
        let start = self.descend(vectors, vector, layer);
        nearest(&self.layers[layer], vectors, vector, &start, CANDIDATES)
      })
      .collect();
    for links in &mut self.layers {
      links.push(Vec::new());
    }
    if let Some(first) = near.first().map(|found| found[0].place) {
      if vectors.row(first) == vector {
        self.same.push(self.same[first as usize]);
        self.same[first as usize] = place as i32;
        return;
      }
    }
    for (layer, found) in near.iter().enumerate() {
      let chosen = spread_out(vectors, found, LINKS);
      let most = if layer == 0 { LINKS * 2 } else { LINKS };
      for &from in &chosen {
        link_back(
          &mut self.layers[layer][from as usize],
          vectors,
          from,
          place as u32,
          most,
        );
      }
      self.layers[layer][place] = chosen;
    }
    for _ in had..top + 1 {
      self.layers.push(vec![Vec::new(); vectors.len()]);
    }
    if top >= had {
      self.entry = place as u32;
    }
    self.same.push(NONE);
  }

  pub fn of(vectors: Rows<'_>) -> Graph {
    let mut graph = Graph::default();
    for count in 1..=vectors.len() {
      graph.add(vectors.first(count));
    }
    graph
  }

  /// The `width` nearest to `query` of those that `is_wanted`, the best first. `None` if it has
  /// met `most` vectors and isn't done.
  pub fn search(
    &self,
    vectors: Rows<'_>,
    query: &[f32],
    width: usize,
    most: usize,
    is_wanted: impl Fn(usize) -> bool,
  ) -> Option<Vec<Match>> {
    if self.layers.is_empty() {
      return Some(Vec::new());
    }
    let start = self.descend(vectors, query, 0);
    match walk(
      &self.layers[0],
      &self.same,
      vectors,
      query,
      &start,
      width,
      most,
      is_wanted,
    ) {
      Walk::Done(best) => Some(best_first(best)),
      Walk::TooMany => None,
    }
  }

  /// The nearest to `query` found on the layers above `layer`, going down from the highest.
  fn descend(&self, vectors: Rows<'_>, query: &[f32], layer: usize) -> Vec<Match> {
    let score = dot(vectors.row(self.entry), query);
    let mut start = vec![Match {
      score,
      place: self.entry,
    }];
    for links in self.layers[layer + 1..].iter().rev() {
      start = nearest(links, vectors, query, &start, 1);
    }
    start
  }
}

fn nearest(
  links: &[Vec<u32>],
  vectors: Rows<'_>,
  query: &[f32],
  start: &[Match],
  width: usize,
) -> Vec<Match> {
  match walk(links, &[], vectors, query, start, width, usize::MAX, |_| {
    true
  }) {
    Walk::Done(best) => best_first(best),
    Walk::TooMany => unreachable!("it may meet any number"),
  }
}

fn best_first(best: BinaryHeap<Reverse<Match>>) -> Vec<Match> {
  // (In order of `Reverse`, so the best comes first.)
  best
    .into_sorted_vec()
    .into_iter()
    .map(|Reverse(found)| found)
    .collect()
}

/// Goes along `links` from `start`, until it has the `width` nearest to `query`, or has met `most`.
#[allow(clippy::too_many_arguments)]
fn walk(
  links: &[Vec<u32>],
  same: &[i32],
  vectors: Rows<'_>,
  query: &[f32],
  start: &[Match],
  width: usize,
  most: usize,
  is_wanted: impl Fn(usize) -> bool,
) -> Walk {
  let mut seen = vec![false; vectors.len()];
  let mut met = 0;
  let mut next: BinaryHeap<Match> = BinaryHeap::new();
  let mut best: BinaryHeap<Reverse<Match>> = BinaryHeap::new();
  // Of those a vector has links to, the ones not met yet: compared with together.
  let mut unseen: Vec<u32> = Vec::new();
  let meet = |found: Match, next: &mut BinaryHeap<Match>, best: &mut BinaryHeap<_>| {
    let is_full = best.len() == width;
    if is_full && best.peek().is_some_and(|Reverse(worst)| found < *worst) {
      return;
    }
    next.push(found);
    if is_wanted(found.place as usize) {
      if is_full {
        *best.peek_mut().unwrap() = Reverse(found);
      } else {
        best.push(Reverse(found));
      }
    }
  };
  for &found in start {
    seen[found.place as usize] = true;
    met += 1;
    meet(found, &mut next, &mut best);
  }
  while let Some(&from) = next.peek() {
    if best.len() >= width && best.peek().is_some_and(|Reverse(w)| from.score <= w.score) {
      break;
    }
    if met >= most {
      return Walk::TooMany;
    }
    next.pop();
    let other = same
      .get(from.place as usize)
      .filter(|&&other| other != NONE)
      .map(|&other| other as u32);
    unseen.clear();
    for &place in links[from.place as usize].iter().chain(&other) {
      if !std::mem::replace(&mut seen[place as usize], true) {
        unseen.push(place);
      }
    }
    met += unseen.len();
    for (place, score) in vectors.dots(&unseen, query) {
      meet(Match { score, place }, &mut next, &mut best);
    }
  }
  Walk::Done(best)
}

/// Up to `most` of `near`, which has the nearest first, to link to: not one that's nearer to
/// another that's chosen than to what's linked.
fn spread_out(vectors: Rows<'_>, near: &[Match], most: usize) -> Vec<u32> {
  let mut chosen: Vec<u32> = Vec::with_capacity(most + 1);
  for found in near {
    if chosen.len() == most {
      break;
    }
    let vector = vectors.row(found.place);
    if chosen
      .iter()
      .all(|&place| dot(vectors.row(place), vector) <= found.score)
    {
      chosen.push(found.place);
    }
  }
  chosen
}

/// Links `from`, which has `links`, back to `place`. If it then has more than `most`, it keeps
/// some of them.
fn link_back(links: &mut Vec<u32>, vectors: Rows<'_>, from: u32, place: u32, most: usize) {
  links.push(place);
  if links.len() > most {
    let mut all: Vec<Match> = vectors
      .dots(links, vectors.row(from))
      .map(|(place, score)| Match { score, place })
      .collect();
    all.sort_unstable_by(|a, b| b.cmp(a));
    *links = spread_out(vectors, &all, most);
  }
}
