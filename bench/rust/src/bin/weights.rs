//! With the processor's instructions by name, for those with AVX-512 and VNNI and for those with AVX2, as such loops
//! are written. Neither checks the sums for overflow, in either build.

#[cfg(target_arch = "x86_64")]
use std::arch::x86_64::*;

const COLUMNS: usize = 1024;
const ROWS: usize = 512;

fn random(count: usize, mut seed: i64) -> Vec<u8> {
  let mut bytes = Vec::with_capacity(count);
  for _ in 0..count {
    seed = bench::random(seed);
    bytes.push((seed / 65536 % 256) as u8);
  }
  bytes
}

fn weigh_plain(codes: &[u8], meaning: &[i8; 16], xs: &[u8]) -> i32 {
  let mut sum = 0;
  for (pair, two) in codes.iter().zip(xs.chunks_exact(2)) {
    sum += two[0] as i32 * meaning[(pair & 15) as usize] as i32;
    sum += two[1] as i32 * meaning[(pair >> 4) as usize] as i32;
  }
  sum
}

/// The 32 codes of 16 bytes, one to a byte.
#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn unpacked(codes: *const u8) -> __m256i {
  let pairs = _mm256_cvtepu8_epi16(_mm_loadu_si128(codes as *const __m128i));
  let both = _mm256_or_si256(pairs, _mm256_slli_epi16::<4>(pairs));
  _mm256_and_si256(both, _mm256_set1_epi8(15))
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn weigh_avx2(codes: &[u8], meaning: &[i8; 16], xs: &[u8]) -> i32 {
  assert!(codes.len() * 2 >= xs.len());
  let table = _mm256_broadcastsi128_si256(_mm_loadu_si128(meaning.as_ptr() as *const __m128i));
  let low = _mm256_set1_epi16(255);
  let mut sums = _mm256_setzero_si256();
  for i in 0..xs.len() / 32 {
    let w = _mm256_shuffle_epi8(table, unpacked(codes.as_ptr().add(i * 16)));
    let x = _mm256_loadu_si256(xs.as_ptr().add(i * 32) as *const __m256i);
    // (`_mm256_maddubs_epi16` would cut some of these off.)
    let even = _mm256_madd_epi16(
      _mm256_and_si256(x, low),
      _mm256_srai_epi16::<8>(_mm256_slli_epi16::<8>(w)),
    );
    let odd = _mm256_madd_epi16(_mm256_srli_epi16::<8>(x), _mm256_srai_epi16::<8>(w));
    sums = _mm256_add_epi32(sums, _mm256_add_epi32(even, odd));
  }
  let mut each = [0; 8];
  _mm256_storeu_si256(each.as_mut_ptr() as *mut __m256i, sums);
  each.iter().sum()
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx512f,avx512bw,avx512vnni")]
unsafe fn weigh_avx512(codes: &[u8], meaning: &[i8; 16], xs: &[u8]) -> i32 {
  assert!(codes.len() * 2 >= xs.len());
  let table = _mm512_broadcast_i32x4(_mm_loadu_si128(meaning.as_ptr() as *const __m128i));
  let low = _mm512_set1_epi8(15);
  let part = |i: usize| {
    let pairs = _mm256_loadu_si256(codes.as_ptr().add(i * 32) as *const __m256i);
    let pairs = _mm512_cvtepu8_epi16(pairs);
    let both = _mm512_or_si512(pairs, _mm512_slli_epi16::<4>(pairs));
    let w = _mm512_shuffle_epi8(table, _mm512_and_si512(both, low));
    (_mm512_loadu_si512(xs.as_ptr().add(i * 64) as *const __m512i), w)
  };
  // Four sums, as each waits for its last.
  let mut sums = [_mm512_setzero_si512(); 4];
  let whole = xs.len() / 64;
  for i in 0..whole / 4 {
    for (j, sum) in sums.iter_mut().enumerate() {
      let (x, w) = part(i * 4 + j);
      *sum = _mm512_dpbusd_epi32(*sum, x, w);
    }
  }
  for i in whole / 4 * 4..whole {
    let (x, w) = part(i);
    sums[0] = _mm512_dpbusd_epi32(sums[0], x, w);
  }
  let two = _mm512_add_epi32(sums[0], sums[1]);
  let two = _mm512_add_epi32(two, _mm512_add_epi32(sums[2], sums[3]));
  _mm512_reduce_add_epi32(two)
}

fn weigh(codes: &[u8], meaning: &[i8; 16], xs: &[u8]) -> i32 {
  #[cfg(target_arch = "x86_64")]
  {
    if is_x86_feature_detected!("avx512bw") && is_x86_feature_detected!("avx512vnni") {
      return unsafe { weigh_avx512(codes, meaning, xs) };
    }
    if is_x86_feature_detected!("avx2") {
      return unsafe { weigh_avx2(codes, meaning, xs) };
    }
  }
  weigh_plain(codes, meaning, xs)
}

fn main() {
  let codes = random(ROWS * COLUMNS / 2, 42);
  let mut xs = random(COLUMNS, 7);
  let meaning = [
    -127, -80, -50, -30, -18, -9, -3, 0, 2, 5, 11, 20, 33, 52, 82, 127,
  ];
  let mut all = 0i64;
  for round in 0..bench::size() {
    let at = round as usize % COLUMNS;
    let was = std::mem::replace(&mut xs[at], (round % 251) as u8);
    for row in codes.chunks_exact(COLUMNS / 2) {
      all += weigh(row, &meaning, &xs) as i64;
    }
    xs[at] = was;
  }
  println!("{}", all);
}
