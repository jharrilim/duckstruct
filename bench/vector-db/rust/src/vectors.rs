//! Arithmetic on vectors, each an array of numbers.

/// `v` made 1 long. `None` for one that's all zeros, or has a number too large for an `f32`.
pub fn scaled(v: &[f32]) -> Option<Vec<f32>> {
  let squares: f64 = v.iter().map(|&x| f64::from(x) * f64::from(x)).sum();
  let length = squares.sqrt();
  (length > 0.0 && length.is_finite())
    .then(|| v.iter().map(|&x| (f64::from(x) / length) as f32).collect())
}

/// The dot product, with 16 running sums so that several are worked out at once. They're added up
/// in the order Duckstruct's `dot` promises, so that both give the same answers.
pub fn dot(a: &[f32], b: &[f32]) -> f32 {
  assert_eq!(a.len(), b.len());
  let mut sums = [0f32; 16];
  let (rows_a, rows_b) = (a.chunks_exact(16), b.chunks_exact(16));
  let (rest_a, rest_b) = (rows_a.remainder(), rows_b.remainder());
  for (x, y) in rows_a.zip(rows_b) {
    for i in 0..16 {
      sums[i] += x[i] * y[i];
    }
  }
  rest_a
    .iter()
    .zip(rest_b)
    .fold(total(sums), |sum, (x, y)| sum + x * y)
}

/// (Inlined, this leads LLVM to work on two numbers at a time in the loop above, not four.)
#[inline(never)]
fn total(mut sums: [f32; 16]) -> f32 {
  for half in [8, 4, 2, 1] {
    for i in 0..half {
      sums[i] += sums[i + half];
    }
  }
  sums[0]
}
