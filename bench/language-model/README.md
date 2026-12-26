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

Measured on 2026-12-26, best of 4 rounds, with rustc 1.97.0, on one core of a cloud machine (Intel Xeon, 2.10 GHz, with AVX-512) shared with
others. Its times move by 10% or so between runs.

| 2,000 steps | Duckstruct | Rust |
|---|--:|--:|
| In all, s | 9.22 | 11.87 |
| A step, ms | 4.61 | 5.94 |
| The most memory held, MB | 64 | 49 |
| Loss at the end, of names kept apart | 1.964 | 1.949 |

Some of that is the processor: Duckstruct multiplies with AVX-512 where there is any, and `ndarray` with AVX2.

## What it showed

At first both took as long: 11.6 s and 11.3 s. This is what moved, and each is for any program:

- **`exp`** was 8% of the time, one at a time in C's library. An `f32`'s is now worked out up to 16 at a time.
- **Turning tensors around** was 17%: `swap` for the heads of `attention` copied one number after another. It copies whole rows now, and
  a transpose goes 4 × 4 numbers at a time.
- **Giving memory back** to the system, to ask for it again in the next step, was some 9%. A program now keeps up to 8 MB.
- **Loops that call a function that calls another,** as `t.map(f(x) = x.exp())` does, are now done many at a time too.

[The design](../../docs/design/tensors.md#step-4-as-built) has each by itself.
