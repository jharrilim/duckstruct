//! What `examples/vector-db` does, as a Rust program would have it: the same graph, with the same
//! settings and order of adding, changed in place. Both write the same file for the same vectors.

pub mod disk;
pub mod exact;
pub mod graph;
pub mod index;
pub mod rows;
pub mod sample;
pub mod vectors;
