fn steps(mut n: i64) -> i32 {
  let mut steps = 0;
  while n != 1 {
    n = if n % 2 == 0 { n / 2 } else { 3 * n + 1 };
    steps += 1;
  }
  steps
}

fn main() {
  let mut best = (0, -1);
  for i in 1..bench::size() {
    let n = steps(i as i64);
    if n > best.1 {
      best = (i, n);
    }
  }
  println!("{}\n{}", best.0, best.1);
}
