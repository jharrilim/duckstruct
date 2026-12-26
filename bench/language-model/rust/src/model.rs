//! `examples/language-model/src/model.ds`.

use crate::layers::{attention, feed, norm};
use ndarray::{Array2, Axis};

const WIDTH: usize = 64;
const BLOCKS: usize = 2;
const HEADS: usize = 4;

/// The weights, in the order that the example has them: `letters`, `places`, six for each block, and
/// `scores`.
pub type Model = Vec<Array2<f32>>;

/// Numbers that look random: the example's `seeded.ds`.
pub fn bits(seed: i32, at: i32) -> u32 {
  fn stirred(x: u32) -> u32 {
    let x = (x ^ (x >> 16)).wrapping_mul(0x85ebca6b);
    let x = (x ^ (x >> 13)).wrapping_mul(0xc2b2ae35);
    x ^ (x >> 16)
  }
  stirred(stirred(seed as u32) ^ at as u32)
}

pub fn new(choices: usize, places: usize) -> Model {
  let most = (3.0 / WIDTH as f64).sqrt();
  let random = |seed: i32, rows: usize, cols: usize| {
    Array2::from_shape_fn((rows, cols), |(i, j)| {
      ((bits(seed, (i * cols + j) as i32) as f64 / 2147483647.5 - 1.0) * most) as f32
    })
  };
  let mut all = vec![random(10, choices, WIDTH), random(11, places, WIDTH)];
  for b in 0..BLOCKS as i32 {
    let seed = 100 * (b + 1);
    all.push(random(seed, WIDTH, WIDTH));
    all.push(random(seed + 1, WIDTH, WIDTH));
    all.push(random(seed + 2, WIDTH, WIDTH));
    all.push(Array2::zeros((WIDTH, WIDTH)));
    all.push(random(seed + 3, WIDTH, 4 * WIDTH));
    all.push(Array2::zeros((4 * WIDTH, WIDTH)));
  }
  all.push(Array2::zeros((WIDTH, choices)));
  all
}

/// Scores for what comes after each place, and what `back` needs.
pub struct Scored<'a> {
  model: &'a Model,
  given: &'a Array2<f32>,
  places: usize,
  blocks: Vec<Block>,
  normed: crate::layers::Norm,
  pub out: Array2<f32>,
}

struct Block {
  normed: crate::layers::Norm,
  told: crate::layers::Attention,
  normed_again: crate::layers::Norm,
  made: crate::layers::Feed,
}

pub fn scored<'a>(model: &'a Model, given: &'a Array2<f32>, places: usize) -> Scored<'a> {
  let mut x = given.dot(&model[0]);
  for mut text in x.axis_chunks_iter_mut(Axis(0), places) {
    text += &model[1];
  }
  let mut blocks = Vec::new();
  for w in model[2..model.len() - 1].chunks(6) {
    let normed = norm(&x);
    let told = attention(&normed.out, [&w[0], &w[1], &w[2], &w[3]], places, HEADS);
    x += &told.out;
    let normed_again = norm(&x);
    let made = feed(&normed_again.out, &w[4], &w[5]);
    x += &made.out;
    blocks.push(Block { normed, told, normed_again, made });
  }
  let normed = norm(&x);
  let out = normed.out.dot(&model[model.len() - 1]);
  Scored { model, given, places, blocks, normed, out }
}

impl Scored<'_> {
  /// The gradients of the weights, from that of the scores.
  pub fn back(&self, g: &Array2<f32>) -> Model {
    let last = self.model.len() - 1;
    let mut x_g = self.normed.back(g.dot(&self.model[last].t()));
    let mut gradients = vec![self.normed.out.t().dot(g)];
    for (b, block) in self.blocks.iter().enumerate().rev() {
      let w = &self.model[2 + b * 6..8 + b * 6];
      let [of_made, up, down] = block.made.back(&block.normed_again.out, &w[4], &w[5], &x_g);
      x_g += &block.normed_again.back(of_made);
      let (of_told, [query, key, value, mix]) =
        block.told.back(&block.normed.out, [&w[0], &w[1], &w[2], &w[3]], &x_g);
      x_g += &block.normed.back(of_told);
      // (From the last to the first.)
      gradients.extend([down, up, mix, value, key, query]);
    }
    let mut places = Array2::zeros((self.places, x_g.ncols()));
    for text in x_g.axis_chunks_iter(Axis(0), self.places) {
      places += &text;
    }
    gradients.push(places);
    gradients.push(self.given.t().dot(&x_g));
    gradients.reverse();
    gradients
  }
}
