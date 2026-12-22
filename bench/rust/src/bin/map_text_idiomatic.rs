//! `map_text` as Rust would have it: a key found once, borrowed, and its count changed in place.
use std::collections::HashMap;

fn main() {
  let names: Vec<String> = (0..5000).map(|i| format!("customer-{i}")).collect();
  let mut seed = 42;
  let mut counts: HashMap<&str, i64> = HashMap::new();
  for _ in 0..bench::size() {
    seed = bench::random(seed);
    let key = &names[(seed / 65536 % 5000) as usize];
    *counts.entry(key).or_insert(0) += 1;
  }
  println!("{}", counts.len());
  println!(
    "{}",
    counts
      .iter()
      .fold(0, |acc, (k, v)| (acc + k.len() as i64 * v * v) % 1000000007)
  );
}
