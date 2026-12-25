//! Made-up vectors in clusters, the same each time.

use crate::vectors::scaled;

pub struct Sample {
  pub seed: i32,
  pub dimensions: i32,
  pub clusters: i32,
  pub spread: f32,
}

/// 32 bits that look random, for the `at`th number of `seed`.
pub fn bits(seed: i32, at: i32) -> u64 {
  stirred(stirred(u64::from(seed as u32)) ^ u64::from(at as u32))
}

fn stirred(x: u64) -> u64 {
  const MASK: u64 = 0xffff_ffff;
  let x = ((x ^ (x >> 16)) * 0x85eb_ca6b) & MASK;
  let x = ((x ^ (x >> 13)) * 0xc2b2_ae35) & MASK;
  x ^ (x >> 16)
}

impl Sample {
  pub fn vector(&self, at: i32) -> Vec<f32> {
    let cluster = (bits(self.seed, at) % self.clusters as u64) as i32;
    let numbers: Vec<f32> = (0..self.dimensions)
      .map(|i| {
        bell(self.seed + 1, cluster * self.dimensions + i)
          + self.spread * bell(self.seed + 2, at * self.dimensions + i)
      })
      .collect();
    scaled(&numbers).unwrap_or(numbers)
  }
}

fn bell(seed: i32, at: i32) -> f32 {
  let all = bits(seed, at);
  let sum = (all & 255) + (all >> 8 & 255) + (all >> 16 & 255) + (all >> 24);
  (sum as f32 - 510.0) / 148.0
}
