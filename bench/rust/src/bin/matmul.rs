type Matrix = Vec<Vec<f64>>;

fn matrix(n: i32, seed: i32) -> Matrix {
  (0..n)
    .map(|i| {
      (0..n)
        .map(|j| ((i * seed + j * 7) % 100) as f64 / 10.0)
        .collect()
    })
    .collect()
}

fn transposed(m: &Matrix) -> Matrix {
  (0..m.len())
    .map(|j| m.iter().map(|row| row[j]).collect())
    .collect()
}

fn multiply(a: &Matrix, b: &Matrix) -> Matrix {
  let columns = transposed(b);
  a.iter()
    .map(|row| {
      columns
        .iter()
        .map(|column| row.iter().zip(column).fold(0.0, |acc, (x, y)| acc + x * y))
        .collect()
    })
    .collect()
}

fn main() {
  let n = bench::size();
  let product = multiply(&matrix(n, 3), &matrix(n, 11));
  println!("{}", product.iter().flatten().fold(0.0, |acc, x| acc + x));
}
