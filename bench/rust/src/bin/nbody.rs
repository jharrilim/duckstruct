use bench::bodies::{bodies, energy, Body};

fn moved(b: &Body, i: usize, bodies: &[Body], dt: f64) -> Body {
  let (mut vx, mut vy, mut vz) = (b.vx, b.vy, b.vz);
  for (j, o) in bodies.iter().enumerate() {
    if j != i {
      let (dx, dy, dz) = (b.x - o.x, b.y - o.y, b.z - o.z);
      let d2 = dx * dx + dy * dy + dz * dz;
      let mag = dt / (d2 * d2.sqrt());
      vx -= dx * o.mass * mag;
      vy -= dy * o.mass * mag;
      vz -= dz * o.mass * mag;
    }
  }
  Body {
    x: b.x + dt * vx,
    y: b.y + dt * vy,
    z: b.z + dt * vz,
    vx,
    vy,
    vz,
    mass: b.mass,
  }
}

fn step(bodies: &[Body], dt: f64) -> Vec<Body> {
  bodies
    .iter()
    .enumerate()
    .map(|(i, b)| moved(b, i, bodies, dt))
    .collect()
}

fn main() {
  let mut state = bodies();
  println!("{}", energy(&state));
  for _ in 0..bench::size() {
    state = step(&state, 0.01);
  }
  println!("{}", energy(&state));
}
