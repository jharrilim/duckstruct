use std::collections::HashMap;

fn main() {
  let mut seed = 42;
  let mut counts: HashMap<i64, i64> = HashMap::new();
  for _ in 0..bench::size() {
    seed = bench::random(seed);
    let key = seed / 65536 % 1000;
    let count = match counts.get(&key) {
      Some(n) => n + 1,
      None => 1,
    };
    counts.insert(key, count);
  }
  println!("{}", counts.len());
  println!(
    "{}",
    counts
      .iter()
      .fold(0, |acc, (k, v)| (acc + k * v * v) % 1000000007)
  );
}
