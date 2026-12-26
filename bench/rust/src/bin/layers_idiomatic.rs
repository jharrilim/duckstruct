use ndarray::{Array2, Axis};

/// Numbers from -1 to 1.
fn numbers(shape: (usize, usize), seed: usize) -> Array2<f32> {
  Array2::from_shape_fn(shape, |(i, j)| {
    ((i * seed + j * 7 + 3) % 101) as f32 / 50.0 - 1.0
  })
}

/// What's above 0 of `x` times the weights, and the bias: changed in place.
fn layer(x: &Array2<f32>, weights: &Array2<f32>, bias: &Array2<f32>) -> Array2<f32> {
  let mut sums = x.dot(weights);
  sums += bias;
  sums.mapv_inplace(|n| if n > 0.0 { n } else { 0.0 });
  sums
}

fn main() {
  let rounds = bench::size();
  let (first, second) = (numbers((256, 512), 13), numbers((512, 256), 29));
  let (more, less) = (numbers((1, 512), 5), numbers((1, 256), 17));

  let mut x = numbers((128, 256), 11);
  for _ in 0..rounds {
    let mut y = layer(&layer(&x, &first, &more), &second, &less);
    let sums = y.sum_axis(Axis(1)).insert_axis(Axis(1)) + 1.0;
    y /= &sums;
    x = y;
  }

  for row in [0, 50, 100] {
    let most = x.row(row).iter().fold(f32::MIN, |a, b| a.max(*b));
    println!("{}", (most * 100000.0) as i32);
  }
  println!("{}", (x.sum() * 10.0) as i32);
}
