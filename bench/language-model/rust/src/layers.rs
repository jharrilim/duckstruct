//! `examples/language-model/src/layers.ds`. Each layer keeps what its way back needs in a struct.
//!
//! `x` is all places of all texts as the rows of one matrix: `texts * places` by `width`.

use ndarray::linalg::general_mat_mul;
use ndarray::{s, Array2, Array3, ArrayView2, Axis, Zip};

pub struct Norm {
  pub out: Array2<f32>,
  scale: Array2<f32>,
}

pub fn norm(x: &Array2<f32>) -> Norm {
  let width = x.ncols() as f32;
  let scale = x
    .map_axis(Axis(1), |row| 1.0 / (row.dot(&row) / width + 0.00001).sqrt())
    .insert_axis(Axis(1));
  Norm { out: x * &scale, scale }
}

impl Norm {
  pub fn back(&self, mut g: Array2<f32>) -> Array2<f32> {
    let width = self.out.ncols() as f32;
    Zip::from(g.rows_mut())
      .and(self.out.rows())
      .and(self.scale.rows())
      .for_each(|mut g, out, scale| {
        let along = out.dot(&g) / width;
        g.scaled_add(-along, &out);
        g *= scale[0];
      });
    g
  }
}

pub struct Feed {
  pub out: Array2<f32>,
  hidden: Array2<f32>,
}

pub fn feed(x: &Array2<f32>, up: &Array2<f32>, down: &Array2<f32>) -> Feed {
  let mut hidden = x.dot(up);
  hidden.mapv_inplace(|n| if n > 0.0 { n } else { 0.0 });
  Feed { out: hidden.dot(down), hidden }
}

impl Feed {
  /// The gradients of `x`, `up` and `down`.
  pub fn back(
    &self,
    x: &Array2<f32>,
    up: &Array2<f32>,
    down: &Array2<f32>,
    g: &Array2<f32>,
  ) -> [Array2<f32>; 3] {
    let mut inner = g.dot(&down.t());
    inner.zip_mut_with(&self.hidden, |g, n| {
      if *n <= 0.0 {
        *g = 0.0
      }
    });
    [inner.dot(&up.t()), x.t().dot(&inner), self.hidden.t().dot(g)]
  }
}

pub struct Attention {
  pub out: Array2<f32>,
  q: Array2<f32>,
  k: Array2<f32>,
  v: Array2<f32>,
  told: Array2<f32>,
  /// For each text and head, a matrix of `places` by `places`.
  shares: Array3<f32>,
  places: usize,
  heads: usize,
}

/// `query`, `key`, `value` and `mix`.
pub type Weights<'a> = [&'a Array2<f32>; 4];

pub fn attention(x: &Array2<f32>, w: Weights, places: usize, heads: usize) -> Attention {
  let (q, k, v) = (x.dot(w[0]), x.dot(w[1]), x.dot(w[2]));
  let (rows, width) = x.dim();
  let texts = rows / places;
  let part = width / heads;
  let scale = 1.0 / (part as f32).sqrt();
  let mut shares = Array3::zeros((texts * heads, places, places));
  let mut told = Array2::zeros((rows, width));
  for text in 0..texts {
    for head in 0..heads {
      let of = s![text * places..(text + 1) * places, head * part..(head + 1) * part];
      let mut shares = shares.index_axis_mut(Axis(0), text * heads + head);
      general_mat_mul(scale, &q.slice(of), &k.slice(of).t(), 0.0, &mut shares);
      for (place, mut row) in shares.rows_mut().into_iter().enumerate() {
        row.slice_mut(s![place + 1..]).fill(-1e9);
        softmax(row.as_slice_mut().unwrap());
      }
      general_mat_mul(1.0, &shares, &v.slice(of), 0.0, &mut told.slice_mut(of));
    }
  }
  Attention { out: told.dot(w[3]), q, k, v, told, shares, places, heads }
}

impl Attention {
  /// The gradients of `x` and of the weights.
  pub fn back(&self, x: &Array2<f32>, w: Weights, g: &Array2<f32>) -> (Array2<f32>, [Array2<f32>; 4]) {
    let (places, heads) = (self.places, self.heads);
    let (rows, width) = x.dim();
    let texts = rows / places;
    let part = width / heads;
    let scale = 1.0 / (part as f32).sqrt();
    let told_g = g.dot(&w[3].t());
    let mut q_g = Array2::zeros((rows, width));
    let mut k_g = Array2::zeros((rows, width));
    let mut v_g = Array2::zeros((rows, width));
    let mut scores_g = Array2::zeros((places, places));
    for text in 0..texts {
      for head in 0..heads {
        let of = s![text * places..(text + 1) * places, head * part..(head + 1) * part];
        let shares = self.shares.index_axis(Axis(0), text * heads + head);
        let told_g = told_g.slice(of);
        general_mat_mul(1.0, &told_g, &self.v.slice(of).t(), 0.0, &mut scores_g);
        Zip::from(scores_g.rows_mut()).and(shares.rows()).for_each(|mut g, shares| {
          let along = g.dot(&shares);
          g.zip_mut_with(&shares, |g, share| *g = share * (*g - along) * scale);
        });
        general_mat_mul(1.0, &scores_g, &self.k.slice(of), 0.0, &mut q_g.slice_mut(of));
        general_mat_mul(1.0, &scores_g.t(), &self.q.slice(of), 0.0, &mut k_g.slice_mut(of));
        general_mat_mul(1.0, &shares.t(), &told_g, 0.0, &mut v_g.slice_mut(of));
      }
    }
    let mut x_g = q_g.dot(&w[0].t());
    general_mat_mul(1.0, &k_g, &w[1].t(), 1.0, &mut x_g);
    general_mat_mul(1.0, &v_g, &w[2].t(), 1.0, &mut x_g);
    let x = x.t();
    (x_g, [x.dot(&q_g), x.dot(&k_g), x.dot(&v_g), self.told.t().dot(g)])
  }
}

/// The loss, and the gradient of the scores.
pub fn loss(scores: &Array2<f32>, right: ArrayView2<f32>) -> (f32, Array2<f32>) {
  let mut shares = scores.clone();
  for mut row in shares.rows_mut() {
    softmax(row.as_slice_mut().unwrap());
  }
  let count = right.sum();
  let mut sum = 0.0;
  Zip::from(shares.rows_mut()).and(right.rows()).for_each(|mut shares, right| {
    let counts = right.sum();
    Zip::from(&mut shares).and(&right).for_each(|share, right| {
      if *right > 0.0 {
        sum += right * (*share + 1e-30).ln();
      }
      *share = (*share * counts - right) / count;
    });
  });
  (-sum / count, shares)
}

pub fn softmax(row: &mut [f32]) {
  let most = row.iter().copied().fold(f32::MIN, f32::max);
  let mut sum = 0.0;
  for n in row.iter_mut() {
    *n = (*n - most).exp();
    sum += *n;
  }
  for n in row {
    *n /= sum;
  }
}
