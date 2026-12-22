use std::collections::HashMap;

fn main() {
  let mut seed = 42;
  let mut counts: HashMap<i64, i64> = HashMap::new();
  for _ in 0..bench::size() {
    seed = bench::random(seed);
    let key = seed / 16 % 100000;
    counts.insert(key, counts.get(&key).copied().unwrap_or(0) + 1);
  }
  println!("{}", counts.len());
  println!(
    "{}",
    counts
      .iter()
      .fold(0, |acc, (k, v)| (acc + k * v * v) % 1000000007)
  );
}
