//! `nbody` as Rust would have it: bodies changed in place, and each pair worked out once.
use bench::bodies::{bodies, energy, Body};

fn step(bodies: &mut [Body], dt: f64) {
  for i in 0..bodies.len() {
    let (before, after) = bodies.split_at_mut(i + 1);
    let b = &mut before[i];
    for o in after {
      let (dx, dy, dz) = (b.x - o.x, b.y - o.y, b.z - o.z);
      let d2 = dx * dx + dy * dy + dz * dz;
      let mag = dt / (d2 * d2.sqrt());
      b.vx -= dx * o.mass * mag;
      b.vy -= dy * o.mass * mag;
      b.vz -= dz * o.mass * mag;
      o.vx += dx * b.mass * mag;
      o.vy += dy * b.mass * mag;
      o.vz += dz * b.mass * mag;
    }
  }
  for b in bodies {
    b.x += dt * b.vx;
    b.y += dt * b.vy;
    b.z += dt * b.vz;
  }
}

fn main() {
  let mut state = bodies();
  println!("{}", energy(&state));
  for _ in 0..bench::size() {
    step(&mut state, 0.01);
  }
  println!("{}", energy(&state));
}
