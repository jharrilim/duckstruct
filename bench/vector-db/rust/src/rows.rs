//! Many vectors of one length in one long array, one after another.

use crate::vectors::dot;

/// How many vectors ahead of the one it's at `dots` asks for, as Duckstruct's `Rows` does.
const AHEAD: usize = 16;

#[derive(Clone, Copy)]
pub struct Rows<'a> {
  numbers: &'a [f32],
  width: usize,
}

impl<'a> Rows<'a> {
  pub fn new(numbers: &'a [f32], width: usize) -> Rows<'a> {
    Rows { numbers, width }
  }

  pub fn len(self) -> usize {
    self.numbers.len() / self.width
  }

  pub fn is_empty(self) -> bool {
    self.numbers.is_empty()
  }

  /// The first `count` of them.
  pub fn first(self, count: usize) -> Rows<'a> {
    Rows::new(&self.numbers[..count * self.width], self.width)
  }

  pub fn iter(self) -> impl Iterator<Item = &'a [f32]> {
    self.numbers.chunks_exact(self.width)
  }

  pub fn row(self, place: u32) -> &'a [f32] {
    let at = place as usize * self.width;
    &self.numbers[at..at + self.width]
  }

  /// Each of `places` and the dot product of the one there with `with`. The processor is asked
  /// for each some time before it's needed, as they're anywhere in memory.
  pub fn dots<'b>(
    self,
    places: &'b [u32],
    with: &'b [f32],
  ) -> impl Iterator<Item = (u32, f32)> + use<'a, 'b> {
    for &place in places.iter().take(AHEAD) {
      fetch(self.row(place));
    }
    places.iter().enumerate().map(move |(i, &place)| {
      if let Some(&later) = places.get(i + AHEAD) {
        fetch(self.row(later));
      }
      (place, dot(self.row(place), with))
    })
  }
}

/// Asks the processor for the first 512 bytes of `row`. By then it has seen where it's going.
#[inline]
fn fetch(row: &[f32]) {
  #[cfg(target_arch = "x86_64")]
  for line in row.chunks(16).take(8) {
    use std::arch::x86_64::{_mm_prefetch, _MM_HINT_T0};
    // SAFETY: it reads nothing, and every x86-64 processor has it.
    unsafe { _mm_prefetch::<_MM_HINT_T0>(line.as_ptr().cast()) };
  }
  #[cfg(not(target_arch = "x86_64"))]
  let _ = row;
}
