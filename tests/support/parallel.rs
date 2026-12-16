//! Runs a test's cases on several threads at once: for a test that loops over many cases
//! (every program, every docs example, every source file), each taking a while.
//!
//! Uses as many threads as `cargo test` would run tests on: `RUST_TEST_THREADS` when it's
//! set (the Docker test image sets it, to stay within its CPU cap), or else one per
//! processor.
//!
//! Shared by tests in more than one crate, with `#[path = ".../tests/support/parallel.rs"]`.

use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;

/// How many threads to run cases on.
pub fn threads() -> usize {
  std::env::var("RUST_TEST_THREADS")
    .ok()
    .and_then(|n| n.parse().ok())
    .or_else(|| std::thread::available_parallelism().ok().map(|n| n.get()))
    .unwrap_or(1)
    .max(1)
}

/// `f` of each item, worked out on several threads, in the items' own order.
pub fn map<T: Sync, R: Send>(items: &[T], f: impl Fn(&T) -> R + Sync) -> Vec<R> {
  let next = AtomicUsize::new(0);
  let results: Mutex<Vec<Option<R>>> = Mutex::new(items.iter().map(|_| None).collect());
  std::thread::scope(|scope| {
    for _ in 0..threads().min(items.len()) {
      scope.spawn(|| loop {
        let i = next.fetch_add(1, Ordering::Relaxed);
        let Some(item) = items.get(i) else { break };
        let result = f(item);
        results.lock().unwrap()[i] = Some(result);
      });
    }
  });
  results
    .into_inner()
    .unwrap()
    .into_iter()
    .map(|r| r.expect("every item was worked on"))
    .collect()
}
