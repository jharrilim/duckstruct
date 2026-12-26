# Tensors on a GPU

Status: a design. Nothing is built, and nothing here was timed on a GPU yet: [step 0](#steps) does that, and is written. Asked for in
[issue 68](https://github.com/jharrilim/duckstruct/issues/68), which also has compute shaders written in other languages: see [left out](#left-out).

A graphics card multiplies large matrices some tens of times faster than a processor core. [`Tensor`](tensors.md) was made to be given to one as it is.

```duckstruct nocheck
use gpu::{ Gpu }

let gpu = Gpu::first()?                                  // or why there's none
let weights = gpu.tensor(weights)                        // a GpuTensor<f32>, from a Tensor<f32>
let hidden = gpu.tensor(input).matmul(weights).map(f(x) = if x > 0 { x } else { 0f32 })
print(hidden.to_tensor().await.shape())                  // and back
```

`f(x) = ...` is an ordinary closure. `ds` compiles it for the GPU too, as part of the program: no other language, no compiler to install, and
nothing worked out when the program runs. That's what we can do that a library can't. In Python the same function is Python's, and slow, unless another compiler takes it over.

## What it's worth, and when it isn't

Starting anything on a GPU costs about [5 µs](https://forums.developer.nvidia.com/t/any-way-to-measure-the-latency-of-a-kernel-launch/221413), however little it does, and
[more on Windows](https://forums.developer.nvidia.com/t/cost-of-launching-a-kernel-function/18347/17). So what counts is how much each operation has to do. A step of
[the language model](../../examples/language-model/README.md), counted by a changed `tensor.ds`:

| | Each step | Of fewer than 10,000 numbers | Numbers in all |
|---|--:|--:|--:|
| `matmul` | 53 | 10 | 120 million products |
| With another tensor | 137 | 55 | 2.0 million |
| With a number | 85 | 60 | 0.6 million |
| `map` | 28 | 16 | 0.6 million |
| `swap`, `transpose` | 51 | 9 | 1.1 million |
| `repeat` | 27 | | 0.6 million |
| `sum_along`, `max_along` | 20 | | 0.4 million |
| **In all** | **401** | | |

401 starts are 2 ms, and one processor core does the whole step in 4.6 ms. **So for the example as it is, a GPU could be about twice as quick at the very best, and may well be slower.**
With a model 4 times as wide and 8 times as many names in a step there are as many starts, and 128 times the products: about 0.2 s on the core, and by its makers' figures a few milliseconds
on a card. That's what a GPU is for, and what the benchmark has to be.

It also says what to work on after `matmul`: fewer starts. See [one start for several operations](#one-start-for-several-operations).

## Decisions

1. **A type of its own, `GpuTensor<T>`, in a module `gpu`,** with the methods of `Tensor`. Where a tensor is shouldn't be a surprise, and a `Tensor` that could be in either
   place would have to ask in every operation, also in programs with no GPU. With two types the checker refuses to add one here to one there, where PyTorch stops when it runs.
   - A model's code should work for both. A parameter with no type takes either, and each call is compiled for its own, so it costs nothing.
   - That needs [a gap in the checker](tensors.md#step-4-as-built) closed first: `f(g) = g.sub(x.mul(g))` has to say `g`'s type now.
2. **Moving is always written.** `gpu.tensor(t)` and `t.to_tensor()`. Nothing falls back to the processor by itself: one operation that quietly does can make a program ten times slower.
3. **The NVIDIA driver is all it needs, when it runs.** `gpu.c` loads `libcuda.so.1` with `dlopen` as `Gpu::first()` is called. So a program with this module builds
   anywhere, and starts anywhere. Without a card, `Gpu::first()` is an `Err` that says what wasn't found.
4. **Kernels are PTX, made by the LLVM that `ds` has.** PTX is NVIDIA's portable assembly, which the driver compiles for the card it finds, and
   [keeps](https://developer.nvidia.com/blog/cuda-pro-tip-understand-fat-binaries-jit-caching/) for the next time. It
   [runs on any newer card](https://docs.nvidia.com/cuda/archive/13.3.1/ampere-compatibility-guide/index.html) than it's made for, so there's one version: PTX 6.3 for `sm_70` (2017) and later.
5. **`matmul` is NVIDIA's cuBLAS where it's installed, and ours where it isn't.** cuBLAS comes with the CUDA toolkit, not with the driver, and takes more tuning than we'd do. Ours has to be
   there anyway. Written with care, one [came to 97% of it](https://github.com/yzhaiustc/Optimizing-SGEMM-on-NVIDIA-Turing-GPUs) on one card, and
   [a plain one in tiles](https://vishalkumarr2.github.io/Learning_from_building_systems/ml-compilers/weeks/week-01/day-06-matrix-multiply-naive-to-tiled.html) to about a fifth of what the card can do.
   What the last digits are depends on which it is, as it does on the processor [now](tensors.md#decisions).
6. **Operations are queued, and return at once.** One queue for each `Gpu`, in order. Only getting numbers back waits, and is a task: `t.to_tensor().await`, or `sync`.
   Shapes that don't fit still stop the program at the line that's wrong, as they're checked before anything is queued.
7. **Memory comes from the driver's [pool](https://docs.nvidia.com/cuda/archive/13.4.1/cuda-programming-guide/04-special-topics/stream-ordered-memory-allocation.html),** in the queue's order, so letting go of a tensor that's still
   being used is safe, and a loop uses the same memory again without asking the system. Having none left stops the program, saying how much was asked for, as it does off the GPU.
8. **Metal is another `gpu.c`, not another module.** See [Metal](#metal).
9. **`f32` first.** `f16` and `bf16` come after, as cards are quicker with those. `f64` works, and is slow on cards made for games.

## What a closure may do

It becomes a kernel: a function run once for each number, thousands at a time. It can have

- arithmetic and comparisons of floats, `if`, `let`, and `Math`'s methods;
- calls of functions that only do that, as deep as they go;
- numbers and booleans from outside, which are passed with each start: `t.map(f(x) = x * rate)`.

It can't have what there's nobody to do for it. A mistake here is a compile error, at the operation, that says what a GPU can't do:

- **strings, arrays, maps, printing, and tasks;**
- **anything that may stop the program,** as one number of thousands can't: an index, or integers that may overflow. Counting that the checker knows can't overflow is fine. For the rest there's `as f32`.

This is nearly what `is_small` in [`ahead.rs`](cheaper-checks.md#calls) already asks before it puts a function in a loop's place. The checker has to ask it earlier, so that the error is a good one.

**`Math` needs functions of our own.** There's no C library on the card. `exp` of an `f32` is written out in [`exp.rs`](tensors.md#step-4-as-built), and is right for the GPU as it is. `sqrt`,
`abs`, `floor` and the like are instructions. `ln`, `sin`, `cos`, `tanh` and `pow` are to be written the same way, and make loops on the processor quicker as well.

### How it's compiled

`t.map(f(x) = x.exp() * 2f32 + 1f32)` lowers its closure to MIR as now. For the GPU, that function is emitted again into a second LLVM module for `nvptx64`, inside a small one that finds its place,
reads, calls and writes. The PTX goes in the program as a string, with a number of its own. Tried by way of C, with `exp` as `exp.rs` has it, that comes to 1.9 kB and has no branch
but the one for its place being past the end:

```text
ld.global.nc.b32  %r6, [%rd4];
setp.gt.f32       %p2, %r6, 0f42B20000;          // past 89?
...
fma.rn.f32        %r13, %r12, 0f39500D01, 0f3AB60B61;
...
fma.rn.f32        %r30, %r29, 0f40000000, 0f3F800000;    // * 2 + 1
st.global.b32     [%rd5], %r30;
```

`add`, `mul` and the like are the same with two tensors, and so are written in Duckstruct in the module, as `Tensor`'s are. `sum_along`, `max_along`, `swap`, `repeat` and `matmul` are kernels of
the module's own.

`repeat` isn't needed for `add` and the like, though: a kernel can read the same number again for each place, by the steps `ds_laid` takes. That's 27 starts and as many tensors fewer.

## One start for several operations

`x.mul(scale).add(mask).map(f)` is three starts, and three times through memory. As one kernel it's one of each. Others do this while the program runs:
[MLX](https://ml-explore.github.io/mlx/build/html/usage/lazy_evaluation.html) writes down what's asked for and looks at it when a result is needed. For us that would mean making kernels as the program
runs, so having a compiler in it.

`ds` sees the whole program, and [makes one loop of two](effects.md) for arrays already. The same rule holds here: where a tensor is used once, by an operation that goes number by
number, the two are one kernel. Of the 401 above, 250 go number by number. How many are left has to be counted, once there are kernels to merge.

It's a step after the first, as everything is right without it.

## Metal

Apple's cards differ in two ways that matter:

- **No LLVM target that's open to others.** A program is given to the system as source, in Metal's kind of C++, and is
  [compiled as it runs](https://developer.apple.com/tutorials/data/documentation/metal/mtldevice/makelibrary(source:options:).md). So kernels need a second way out: from MIR to that language.
  What a kernel may have is only arithmetic, `if` and small calls, so that's a few hundred lines, and not a second backend.
- **The processor and the GPU share their memory** on Apple's own chips. `gpu.tensor(t)` could cost nothing, and `to_tensor()` only the wait.

`matmul` has a function of the system's, [`MPSMatrixMultiplication`](https://developer.apple.com/documentation/metalperformanceshaders), which is always there. There's no `f64`: a `GpuTensor<f64>` is an
error on a Mac, while compiling.

So `gpu.c` has to be small, with nothing of CUDA in what's above it: find a card, take and let go of memory, copy each way, start kernel n with these buffers and numbers, multiply, wait. That's
what `gpu_metal.m` then does too. AMD's cards have the same functions as CUDA under other names, and an LLVM target.

## Memory that's let go of

A `Tensor`'s numbers are an array, freed when nothing holds it. Memory on the card has to be freed that way too, and nothing in the language does that yet: a `sqlite` `Db` or a `net` `Connection`
is closed by hand, or as the program ends. A training step makes 401 tensors, so by hand won't do.

So this needs **a box with a C function that's called when the last reference goes.** Only the standard library can make one at first. `ffi`'s handles would gain from it later.

## Tests without a card

The machines that run our tests have none. So `gpu.c` has a third way beside CUDA and Metal: a **stand-in**, where kernels are compiled for the processor, by the same emitter, and
started in a loop over their places. It's asked for in the environment, and only built into tests. With it all that's above the driver is tested everywhere: what closures become, shapes, memory
(`live=0`), errors, and the same numbers as `Tensor`, within rounding.

What's left is the driver's part, which needs a card: one script, `bench/gpu/run.py`, that checks every operation at many sizes against `Tensor` and then times them.

## Left out

- **Kernels in other languages** (GLSL, WGSL, CUDA C), with buffers and bindings by hand: most of the issue. They're for programs that have such kernels already, and can use `ffi`. The two
  could share `gpu.c`.
- **Vulkan and WebGPU.** They'd reach every card, by way of SPIR-V, and give up cuBLAS and the driver's memory pool. A page could use WebGPU, though JavaScript here is for a page's small examples.
- **More than one card,** and working on the processor at the same time.
- **Writing loops over a GPU's numbers by hand.** `map`, two tensors, sums and products go a long way. What the example can't say with them will show.

## Steps

Each is a pull request but the first.

0. **Measure.** A small C program, with the kernels in it as text, that needs only the driver and `cc`: what a start costs, a copy each way, `map` and `add` for a thousand to a hundred million numbers,
   `matmul` by cuBLAS and by tiles, and taking memory from the pool. It fills in this document's gaps, and can change it, before anything's built on it.
   Written: [`bench/gpu`](../../bench/gpu/README.md). It hasn't been run on a card yet.
1. **`Gpu::first()`, `gpu.tensor`, `to_tensor`, and `matmul`,** with memory that's let go of, and the stand-in. The checker's gap, too.
2. **`map`, `add` and the like,** from closures, with the compile errors, and `Math`'s functions. Then `sum_along`, `max_along`, `argmax`, `swap` and `repeat`.
3. **The example on the GPU:** `language-model train --gpu`, with a width and a batch that can be set, against PyTorch on the same card.
4. **One start for several operations,** and whatever else step 3 shows.
5. **Metal.**

## What could go wrong

- **It isn't quicker for what people try first.** Small models aren't, as above. The page has to say so, with sizes.
- **5 µs for a start may be 20 or more** on Windows and under WSL. Then merging operations matters more than `matmul` does.
- **Mistakes that only show on a card:** the driver compiles the PTX, and may refuse or slow down what our stand-in runs well. So step 2 is timed on one before it's called done.
- **A kernel for each closure and each type** makes programs larger. 2 kB each is little next to a program's 100 kB, but `map` in a function called with ten closures is ten.
