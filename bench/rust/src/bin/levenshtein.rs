use bench::sequence;

fn next_row(above: &[i32], x: i32, ys: &[i32]) -> Vec<i32> {
  let mut row = vec![above[0] + 1];
  for (j, &y) in ys.iter().enumerate() {
    let replaced = above[j] + if y == x { 0 } else { 1 };
    row.push(replaced.min(above[j + 1].min(row[j]) + 1));
  }
  row
}

fn main() {
  let n = bench::size();
  let (xs, ys) = (sequence(n, 1), sequence(n, 2));
  let mut row: Vec<i32> = (0..=ys.len() as i32).collect();
  for &x in &xs {
    row = next_row(&row, x, &ys);
  }
  println!("{}", row[ys.len()]);
}
