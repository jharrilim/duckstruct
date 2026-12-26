# Learning, against Rust

[`examples/language-model`](../../examples/language-model/README.md), a small transformer that learns from names, and the same
in Rust with [`ndarray`](https://docs.rs/ndarray). [`layers`](../README.md) times mostly large products. Here they're small, and
what's around them counts as much: sums, `exp`, turning tensors around, and the memory for all of it.

```bash
runt bench-language-model                   # about two minutes, once built
runt bench-language-model -- --rounds 2     # a quicker look
```

It needs LLVM 22 to build `ds` with, and the first time crates.io for `ndarray`. With a `ds` built already,
`python3 bench/language-model/run.py --ds path/to/ds` does the rest.

## What keeps it fair

- **Both learn the same.** The weights at the start, the names in each step and the arithmetic are the same, so the losses are too: to six
  digits for the first 20 steps. After that they drift apart in the last ones, as each adds in its own order. `run.py` stops if they differ
  at the start, by more than 0.1 on the way, where a loss is of 32 names, or by more than 0.05 at the end, where it's of all those kept apart.
- **The Rust is what a Rust programmer would write** with `ndarray`: views where nothing needs to move, changes in place, and
  `cargo build --release` as it comes. `ndarray` multiplies with AVX2 where there is any.
- **One thread each.** Neither has more unless asked.
- Duckstruct also saves what it learned, 400 kB. The Rust doesn't.
- They take turns, and the best of each is kept.

## Results

RESULTS

## What it showed

- **`exp`** was 8% of the time, one at a time in C's library. An `f32`'s is now worked out 4 to 16 at a time.
- **Turning tensors around** was 17%: `swap` for the heads of `attention` copied one number after another. It copies whole rows now, and
  a transpose goes 4 × 4 numbers at a time.
- **Giving memory back** to the system, to ask for it again in the next step, was some 9%. A program now keeps up to 8 MB.
- **What's left** is 40% products. Views would save the Rust version copies that ours makes, though it's not where the time goes.
