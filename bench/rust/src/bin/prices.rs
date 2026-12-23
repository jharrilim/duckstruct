fn taxed(prices: &[i32], by: i32) -> Vec<i32> {
  prices.iter().map(|p| p * 5 + by).collect()
}

fn cheaper(prices: &[i32], limit: i32) -> Vec<i32> {
  let one = |p: &i32| if *p > limit { p - limit } else { p + 1 };
  prices.iter().map(one).collect()
}

fn sold(prices: &[i32], counts: &[i32]) -> Vec<i32> {
  (0..prices.len()).map(|i| prices[i] * counts[i]).collect()
}

fn main() {
  let mut seed = 42;
  let mut sales = Vec::new();
  for _ in 0..bench::size() {
    seed = bench::random(seed);
    sales.push((seed / 65536) as i32);
  }
  let prices: Vec<i32> = sales.iter().map(|s| s % 1000).collect();
  let counts: Vec<i32> = sales.iter().map(|s| s / 1000 % 10).collect();
  let mut all = 0i64;
  for round in 0..20_000 {
    let at = round as usize % prices.len();
    all += taxed(&prices, round)[at] as i64 + cheaper(&prices, round % 1000)[at] as i64;
    all += sold(&prices, &counts)[at] as i64;
  }
  println!("{}", all);
}
