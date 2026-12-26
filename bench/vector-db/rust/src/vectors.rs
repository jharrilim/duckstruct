//! Arithmetic on vectors, each an array of numbers.

/// `v` made 1 long. `None` for one that's all zeros, or has a number too large for an `f32`.
pub fn scaled(v: &[f32]) -> Option<Vec<f32>> {
  let squares: f64 = v.iter().map(|&x| f64::from(x) * f64::from(x)).sum();
  let length = squares.sqrt();
  (length > 0.0 && length.is_finite())
    .then(|| v.iter().map(|&x| (f64::from(x) / length) as f32).collect())
}

/// The dot product, as anyone who timed it would end up with: many running sums, and the instructions
/// that this processor has. It adds in the order that Duckstruct's `dot` does on the same one, so that
/// both give the same answers.
pub fn dot(a: &[f32], b: &[f32]) -> f32 {
  assert_eq!(a.len(), b.len());
  #[cfg(target_arch = "x86_64")]
  if a.len() >= 32 {
    // (Whether it has them is only asked of the processor the first time.)
    if a.len() >= 256 && is_x86_feature_detected!("avx512vbmi2") {
      return unsafe { dot_512(a, b) };
    }
    if is_x86_feature_detected!("avx2") && is_x86_feature_detected!("fma") {
      return unsafe { dot_256(a, b) };
    }
  }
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

/// Four registers of sums, then one, then a number at a time.
#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2,fma")]
fn dot_256(a: &[f32], b: &[f32]) -> f32 {
  use std::arch::x86_64::*;
  let (n, a, b) = (a.len(), a.as_ptr(), b.as_ptr());
  let mut sums = [_mm256_setzero_ps(); 4];
  let mut at = 0;
  // Safety: `at` and what's read from there are below `n`, which both have.
  unsafe {
    while at + 32 <= n {
      for (i, sum) in sums.iter_mut().enumerate() {
        let (x, y) = (a.add(at + i * 8), b.add(at + i * 8));
        *sum = _mm256_fmadd_ps(_mm256_loadu_ps(x), _mm256_loadu_ps(y), *sum);
      }
      at += 32;
    }
    let [s0, s1, s2, s3] = sums;
    let mut sum = _mm256_add_ps(_mm256_add_ps(s0, s2), _mm256_add_ps(s1, s3));
    while at + 8 <= n {
      sum = _mm256_fmadd_ps(_mm256_loadu_ps(a.add(at)), _mm256_loadu_ps(b.add(at)), sum);
      at += 8;
    }
    rest(sum, a, b, at, n)
  }
}

/// The same with AVX-512.
#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2,fma,avx512f,avx512dq")]
fn dot_512(a: &[f32], b: &[f32]) -> f32 {
  use std::arch::x86_64::*;
  let (n, a, b) = (a.len(), a.as_ptr(), b.as_ptr());
  let mut sums = [_mm512_setzero_ps(); 4];
  let mut at = 0;
  // Safety: as above.
  unsafe {
    while at + 64 <= n {
      for (i, sum) in sums.iter_mut().enumerate() {
        let (x, y) = (a.add(at + i * 16), b.add(at + i * 16));
        *sum = _mm512_fmadd_ps(_mm512_loadu_ps(x), _mm512_loadu_ps(y), *sum);
      }
      at += 64;
    }
    let [s0, s1, s2, s3] = sums;
    let mut sum = _mm512_add_ps(_mm512_add_ps(s0, s2), _mm512_add_ps(s1, s3));
    while at + 16 <= n {
      sum = _mm512_fmadd_ps(_mm512_loadu_ps(a.add(at)), _mm512_loadu_ps(b.add(at)), sum);
      at += 16;
    }
    let (lower, upper) = (
      _mm512_castps512_ps256(sum),
      _mm512_extractf32x8_ps::<1>(sum),
    );
    rest(_mm256_add_ps(lower, upper), a, b, at, n)
  }
}

/// `sums` added up, and the products of what's from `at` to `n`.
#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2,fma")]
unsafe fn rest(
  sums: std::arch::x86_64::__m256,
  a: *const f32,
  b: *const f32,
  at: usize,
  n: usize,
) -> f32 {
  use std::arch::x86_64::*;
  let four = _mm_add_ps(
    _mm256_castps256_ps128(sums),
    _mm256_extractf128_ps::<1>(sums),
  );
  let two = _mm_add_ps(four, _mm_movehl_ps(four, four));
  let one = _mm_cvtss_f32(_mm_add_ss(two, _mm_movehdup_ps(two)));
  (at..n).fold(one, |sum, i| unsafe { (*a.add(i)).mul_add(*b.add(i), sum) })
}
