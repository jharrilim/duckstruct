//! `map_update` as Rust would have it: a key found once, and its count changed in place.
use std::collections::HashMap;

fn main() {
  let mut seed = 42;
  let mut counts: HashMap<i64, i64> = HashMap::new();
  for _ in 0..bench::size() {
    seed = bench::random(seed);
    *counts.entry(seed / 65536 % 1000).or_insert(0) += 1;
  }
  println!("{}", counts.len());
  println!(
    "{}",
    counts
      .iter()
      .fold(0, |acc, (k, v)| (acc + k * v * v) % 1000000007)
  );
}
