//! `pipeline` as Rust would have it: one pass through the readings, and no arrays.
fn add_up(readings: &[i32], correction: i32) -> (f64, i32) {
  readings
    .iter()
    .map(|r| r + correction)
    .filter(|r| *r > -400 && *r < 600)
    .map(|r| r as f64 * 0.18 + 32.0)
    .fold((0.0, 0), |(sum, days), d| (sum + d, days + 1))
}

fn main() {
  let mut seed = 42;
  let mut readings = Vec::new();
  for _ in 0..bench::size() {
    seed = bench::random(seed);
    readings.push((seed / 65536 % 1200) as i32 - 500);
  }
  let (mut degrees, mut days) = (0.0, 0);
  for correction in 0..100 {
    let (d, n) = add_up(&readings, correction);
    degrees += d;
    days += n;
  }
  println!("{}", days);
  println!("{}", degrees);
}
