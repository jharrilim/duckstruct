//! `words` as Rust would have it: words that are slices of the text, each found once.
use std::collections::HashMap;
use std::fmt::Write;

fn main() {
  let mut seed = 42;
  let mut text = String::new();
  for _ in 0..bench::size() {
    seed = bench::random(seed);
    write!(text, "word{} ", seed / 65536 % 5000).unwrap();
  }
  let mut counts: HashMap<&str, i32> = HashMap::new();
  for word in text.trim().split(' ') {
    *counts.entry(word).or_insert(0) += 1;
  }
  println!("{}", text.len());
  println!("{}", counts.len());
  println!("{}", counts["word42"]);
  println!(
    "{}",
    counts
      .iter()
      .fold(0, |acc, (k, v)| acc + k.len() as i32 * (v % 10))
  );
}
