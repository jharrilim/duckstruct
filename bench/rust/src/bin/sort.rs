fn main() {
  let mut seed = 42;
  let mut numbers = Vec::new();
  for _ in 0..bench::size() {
    seed = bench::random(seed);
    numbers.push(seed);
  }
  numbers.sort();
  println!(
    "{}",
    numbers.iter().fold(0, |acc, x| (acc * 31 + x) % 1000000007)
  );
}
