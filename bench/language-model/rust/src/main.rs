//! `examples/language-model` in Rust, with `ndarray`: `language-model NAMES STEPS` learns from the names,
//! printing the same as the example's `train` does.

mod layers;
mod model;

use layers::loss;
use model::{bits, Model};
use ndarray::{Array2, Zip};

const CHOICES: usize = 27;

struct Names {
  all: Vec<Vec<usize>>,
  longest: usize,
}

/// What's given and what's right, for some names.
fn batch(names: &Names, which: impl ExactSizeIterator<Item = usize>) -> (Array2<f32>, Array2<f32>) {
  let places = names.longest + 1;
  let shape = (which.len() * places, CHOICES);
  let (mut given, mut right) = (Array2::zeros(shape), Array2::zeros(shape));
  for (n, i) in which.enumerate() {
    let name = &names.all[i];
    for place in 0..places {
      let before = if place == 0 { 0 } else { name.get(place - 1).copied().unwrap_or(0) };
      given[[n * places + place, before]] = 1.0;
      if place <= name.len() {
        right[[n * places + place, name.get(place).copied().unwrap_or(0)]] = 1.0;
      }
    }
  }
  (given, right)
}

struct Adam {
  means: Model,
  squares: Model,
  steps: i32,
}

impl Adam {
  fn step(&mut self, weights: &mut Model, gradients: &Model, size: f32) {
    self.steps += 1;
    let whole = 1.0 - 0.9f32.powi(self.steps);
    let squares_whole = 1.0 - 0.99f32.powi(self.steps);
    for (i, w) in weights.iter_mut().enumerate() {
      Zip::from(w)
        .and(&mut self.means[i])
        .and(&mut self.squares[i])
        .and(&gradients[i])
        .for_each(|w, mean, square, g| {
          *mean = *mean * 0.9 + g * (1.0 - 0.9);
          *square = *square * 0.99 + g * g * (1.0 - 0.99);
          *w -= *mean * (size / whole) / ((*square / squares_whole).sqrt() + 1e-8);
        });
    }
  }
}

fn main() {
  let args: Vec<String> = std::env::args().collect();
  let steps: i32 = args[2].parse().unwrap();
  let text = std::fs::read_to_string(&args[1]).unwrap();
  let all: Vec<Vec<usize>> = text
    .lines()
    .map(|name| name.bytes().map(|b| (b - 96) as usize).collect())
    .collect();
  let longest = all.iter().map(Vec::len).max().unwrap();
  let (mut learned, mut kept) = (Vec::new(), Vec::new());
  for (i, name) in all.into_iter().enumerate() {
    if i % 10 == 0 { &mut kept } else { &mut learned }.push(name);
  }
  println!("learning from {} names, with {} kept apart", learned.len(), kept.len());
  let (learned, kept) = (Names { all: learned, longest }, Names { all: kept, longest });

  let places = longest + 1;
  let mut weights = model::new(CHOICES, places);
  let zeros = || weights.iter().map(|w| Array2::zeros(w.dim())).collect();
  let mut adam = Adam { means: zeros(), squares: zeros(), steps: 0 };
  for step in 0..steps {
    let which = (0..32).map(|i| bits(2, step * 32 + i) as usize % learned.all.len());
    let (given, right) = batch(&learned, which);
    let guess = model::scored(&weights, &given, places);
    let (off, g) = loss(&guess.out, right.view());
    if step % 250 == 0 {
      println!("step {step}: loss {off:.3}");
    }
    let gradients = guess.back(&g);
    adam.step(&mut weights, &gradients, 0.004 * (1.0 - step as f32 / steps as f32));
  }
  let (given, right) = batch(&kept, 0..kept.all.len());
  let (off, _) = loss(&model::scored(&weights, &given, places).out, right.view());
  println!("done: loss {off:.3}, of the names kept apart");
}
