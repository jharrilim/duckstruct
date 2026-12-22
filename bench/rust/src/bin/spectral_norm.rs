fn a(i: i32, j: i32) -> f64 {
  1.0 / ((i + j) * (i + j + 1) / 2 + i + 1) as f64
}

fn times(v: &[f64]) -> Vec<f64> {
  (0..v.len() as i32)
    .map(|i| {
      v.iter()
        .enumerate()
        .fold(0.0, |acc, (j, x)| acc + a(i, j as i32) * x)
    })
    .collect()
}

fn times_transposed(v: &[f64]) -> Vec<f64> {
  (0..v.len() as i32)
    .map(|i| {
      v.iter()
        .enumerate()
        .fold(0.0, |acc, (j, x)| acc + a(j as i32, i) * x)
    })
    .collect()
}

fn dot(a: &[f64], b: &[f64]) -> f64 {
  a.iter().zip(b).fold(0.0, |acc, (x, y)| acc + x * y)
}

fn main() {
  let mut u = vec![1.0; bench::size() as usize];
  let mut v = u.clone();
  for _ in 0..10 {
    v = times_transposed(&times(&u));
    u = times_transposed(&times(&v));
  }
  println!("{}", (dot(&u, &v) / dot(&v, &v)).sqrt());
}
