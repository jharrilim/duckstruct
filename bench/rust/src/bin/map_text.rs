use std::collections::HashMap;
use std::rc::Rc;

fn main() {
  let names: Vec<Rc<str>> = (0..5000).map(|i| format!("customer-{i}").into()).collect();
  let mut seed = 42;
  let mut counts: HashMap<Rc<str>, i64> = HashMap::new();
  for _ in 0..bench::size() {
    seed = bench::random(seed);
    let key = &names[(seed / 65536 % 5000) as usize];
    let count = counts.get(key).copied().unwrap_or(0) + 1;
    counts.insert(key.clone(), count);
  }
  println!("{}", counts.len());
  println!(
    "{}",
    counts
      .iter()
      .fold(0, |acc, (k, v)| (acc + k.len() as i64 * v * v) % 1000000007)
  );
}
