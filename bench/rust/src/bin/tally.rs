struct Tally {
  over: i32,
  under: i32,
}

fn tally(readings: &[i32], limit: i32) -> Tally {
  let mut t = Tally { over: 0, under: 0 };
  for r in readings {
    if *r > limit {
      t.over += 1;
    } else if *r < limit {
      t.under += 1;
    }
  }
  t
}

fn main() {
  let mut seed = 42;
  let mut readings = Vec::new();
  for _ in 0..bench::size() {
    seed = bench::random(seed);
    readings.push((seed / 65536 % 1000) as i32);
  }
  let (mut widest, mut over) = (0, 0i64);
  for limit in 0..1000 {
    let t = tally(&readings, limit);
    widest = widest.max((t.over - t.under).abs());
    over += t.over as i64;
  }
  println!("{}", widest);
  println!("{}", over);
}
