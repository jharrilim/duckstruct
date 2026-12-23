fn total(prices: &[i32], start: i32) -> i32 {
  let mut sum = start;
  for p in prices {
    sum += p;
  }
  sum
}

fn over(prices: &[i32], limit: i32) -> i32 {
  let mut sum = 0;
  for p in prices {
    if *p > limit {
      sum += p;
    }
  }
  sum
}

fn sold(prices: &[i32], counts: &[i32]) -> i32 {
  let mut sum = 0;
  for i in 0..prices.len() {
    sum += prices[i] * counts[i];
  }
  sum
}

fn main() {
  let mut seed = 42;
  let (mut prices, mut counts) = (Vec::new(), Vec::new());
  for _ in 0..bench::size() {
    seed = bench::random(seed);
    let some = (seed / 65536) as i32;
    prices.push(some % 1000);
    counts.push(some / 1000 % 10);
  }
  let mut all = 0i64;
  for limit in 0..500 {
    all += total(&prices, limit) as i64 + over(&prices, limit) as i64;
    all += sold(&prices, &counts) as i64;
  }
  println!("{}", all);
}
