//! What `nbody` and `nbody_idiomatic` share: the bodies, and their energy.

#[derive(Clone, Copy)]
pub struct Body {
  pub x: f64,
  pub y: f64,
  pub z: f64,
  pub vx: f64,
  pub vy: f64,
  pub vz: f64,
  pub mass: f64,
}

const SOLAR_MASS: f64 = 4.0 * std::f64::consts::PI * std::f64::consts::PI;
const YEAR: f64 = 365.24;

fn planet(x: f64, y: f64, z: f64, vx: f64, vy: f64, vz: f64, mass: f64) -> Body {
  Body {
    x,
    y,
    z,
    vx: vx * YEAR,
    vy: vy * YEAR,
    vz: vz * YEAR,
    mass: mass * SOLAR_MASS,
  }
}

#[rustfmt::skip]
pub fn bodies() -> Vec<Body> {
  let mut bodies = vec![
    planet(0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 1.0),
    planet(4.841431442464721, -1.1603200440274284, -0.10362204447112311, 0.001660076642744037, 0.007699011184197404, -0.0000690460016972063, 0.0009547919384243266),
    planet(8.34336671824458, 4.124798564124305, -0.4035234171143214, -0.002767425107268624, 0.004998528012349172, 0.00002304172975737639, 0.0002858859806661308),
    planet(12.894369562139131, -15.111151401698631, -0.22330757889265573, 0.002964601375647616, 0.0023784717395948095, -0.000029658956854023756, 0.00004366244043351563),
    planet(15.379697114850917, -25.919314609987964, 0.17925877295037118, 0.0026806777249038932, 0.001628241700382423, -0.00009515922545197159, 0.00005151389020466115),
  ];
  let mut p = (0.0, 0.0, 0.0);
  for b in &bodies {
    p = (p.0 + b.vx * b.mass, p.1 + b.vy * b.mass, p.2 + b.vz * b.mass);
  }
  bodies[0].vx = -p.0 / SOLAR_MASS;
  bodies[0].vy = -p.1 / SOLAR_MASS;
  bodies[0].vz = -p.2 / SOLAR_MASS;
  bodies
}

pub fn energy(bodies: &[Body]) -> f64 {
  let mut e = 0.0;
  for (i, b) in bodies.iter().enumerate() {
    e += 0.5 * b.mass * (b.vx * b.vx + b.vy * b.vy + b.vz * b.vz);
    for o in &bodies[i + 1..] {
      let (dx, dy, dz) = (b.x - o.x, b.y - o.y, b.z - o.z);
      e -= b.mass * o.mass / (dx * dx + dy * dy + dz * dz).sqrt();
    }
  }
  e
}
