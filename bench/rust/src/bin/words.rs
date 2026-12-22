use std::collections::HashMap;
use std::fmt::Write;

fn main() {
  let mut seed = 42;
  let mut text = String::new();
  for _ in 0..bench::size() {
    seed = bench::random(seed);
    write!(text, "word{} ", seed / 65536 % 5000).unwrap();
  }
  // Each word is its own string, as in Duckstruct.
  let words: Vec<String> = text.trim().split(' ').map(str::to_string).collect();
  let mut counts: HashMap<String, i32> = HashMap::new();
  for word in words {
    let count = counts.get(&word).copied().unwrap_or(0) + 1;
    counts.insert(word, count);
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
