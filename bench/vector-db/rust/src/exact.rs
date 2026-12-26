//! Finding the nearest vectors by comparing with every one.

use crate::graph::Match;
use crate::rows::Rows;
use crate::vectors::dot;

/// The `k` of `vectors` most like `query`, the best first, of those whose place `is_wanted`.
pub fn search(
  vectors: Rows<'_>,
  query: &[f32],
  k: usize,
  is_wanted: impl Fn(usize) -> bool,
) -> Vec<Match> {
  let mut best: Vec<Match> = Vec::with_capacity(k + 1);
  for (place, vector) in vectors.iter().enumerate() {
    let score = dot(vector, query);
    // (Asked last, as it takes the longest, and few vectors get that far.)
    if (best.len() < k || score > best[k - 1].score) && is_wanted(place) {
      // Of two as good, the one that was there already stays ahead.
      let at = best.partition_point(|m| m.score >= score);
      best.insert(
        at,
        Match {
          score,
          place: place as u32,
        },
      );
      best.truncate(k);
    }
  }
  best
}
