fn escape(cr: f64, ci: f64) -> i32 {
  let (mut x, mut y, mut i) = (0.0, 0.0, 0);
  while i < 200 && x * x + y * y <= 4.0 {
    (x, y) = (x * x - y * y + cr, 2.0 * x * y + ci);
    i += 1;
  }
  i
}

fn main() {
  let n = bench::size();
  let mut total = 0i64;
  for row in 0..n {
    let ci = 2.0 * row as f64 / n as f64 - 1.0;
    for col in 0..n {
      total += escape(3.0 * col as f64 / n as f64 - 2.0, ci) as i64;
    }
  }
  println!("{total}");
}
