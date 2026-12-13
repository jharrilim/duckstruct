//! Standard library `math` module (use math::{ pi }): mathematical constants, written in
//! duckstruct.

use crate::registry::ModuleDescriptor;

/// π, written with the digits that give back `std::f64::consts::PI` exactly.
const SOURCE: &str = r#"
pub let pi = 3.141592653589793
"#;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "math",
  source: SOURCE,
  globals: &[],
  externals: &[],
};

#[cfg(test)]
mod tests {
  #[test]
  fn pi_is_rusts_pi_exactly() {
    let written: f64 = "3.141592653589793".parse().unwrap();
    assert_eq!(written.to_bits(), std::f64::consts::PI.to_bits());
    assert!(super::SOURCE.contains("3.141592653589793"));
  }
}
