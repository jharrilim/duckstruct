fn add_up(readings: &[i32], correction: i32) -> (f64, i32) {
  // Each step is an array, as in Duckstruct.
  let corrected: Vec<i32> = readings.iter().map(|r| r + correction).collect();
  let possible: Vec<i32> = corrected
    .into_iter()
    .filter(|r| *r > -400 && *r < 600)
    .collect();
  let days = possible.len() as i32;
  let fahrenheit: Vec<f64> = possible
    .iter()
    .map(|r| *r as f64 * 0.18 + 32.0)
    .collect();
  (fahrenheit.iter().sum(), days)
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
