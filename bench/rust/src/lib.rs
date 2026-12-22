pub mod bodies;

/// The size comes from the command line, so nothing is worked out while compiling.
pub fn size() -> i32 {
  let n: f64 = std::env::args().nth(1).unwrap().parse().unwrap();
  n as i32
}

/// The next number of the generator the Duckstruct programs use.
pub fn random(seed: i64) -> i64 {
  (seed * 1103515245 + 12345) % 2147483648
}

/// `n` random numbers from 0 to 3, for `levenshtein`.
pub fn sequence(n: i32, mut seed: i64) -> Vec<i32> {
  let mut made = Vec::new();
  for _ in 0..n {
    seed = random(seed);
    made.push((seed / 65536 % 4) as i32);
  }
  made
}
