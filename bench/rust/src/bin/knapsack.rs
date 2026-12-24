const ROOM: i32 = 10000;

fn with_thing(best: &mut [i32], weight: i32, worth: i32) {
  for r in (weight..=ROOM).rev() {
    let with = best[(r - weight) as usize] + worth;
    if with > best[r as usize] {
      best[r as usize] = with;
    }
  }
}

fn main() {
  let mut best = vec![0; ROOM as usize + 1];
  for i in 1..=bench::size() {
    with_thing(&mut best, i * 7 % 23 + 1, i * 13 % 37 + 1);
  }
  println!("{}", best[ROOM as usize]);
}
