//! `levenshtein` as Rust would have it: one row, changed in place.
use bench::sequence;

fn main() {
  let n = bench::size();
  let (xs, ys) = (sequence(n, 1), sequence(n, 2));
  let mut row: Vec<i32> = (0..=ys.len() as i32).collect();
  for &x in &xs {
    let mut diagonal = row[0];
    row[0] += 1;
    let mut left = row[0];
    for (cell, &y) in row[1..].iter_mut().zip(&ys) {
      let replaced = diagonal + if y == x { 0 } else { 1 };
      diagonal = *cell;
      left = replaced.min(diagonal.min(left) + 1);
      *cell = left;
    }
  }
  println!("{}", row[ys.len()]);
}
