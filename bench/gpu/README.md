# What a GPU would do for tensors

Step 0 of [the design](../../docs/design/gpu.md): it measures what that has to be decided by, before anything is built. No part of Duckstruct uses it.

It needs Linux or WSL, an NVIDIA card from 2017 or later (RTX, or GTX 16) with its driver, and a C compiler. No CUDA toolkit. From this folder:

```bash
cc -O3 -march=native -o /tmp/measure measure.c -ldl -lm
```

```bash
/tmp/measure | tee ~/gpu.txt
```

That should take a minute or two, 2 GB of memory and up to 1.2 GB of the card's. Close what else is using either first.

**cuBLAS**, NVIDIA's library for multiplying matrices, is compared with ours where there is one. It comes with the CUDA toolkit, or by itself (a download of 600 MB), where `measure` looks for it:

```bash
pip install --target ~/cublas nvidia-cublas-cu12
```

If it's somewhere else, such as in PyTorch's environment, say so with `CUBLAS=/path/to/libcublas.so.12`.

## What it shows

| Part | What it decides |
|---|---|
| Starting a kernel | How much an operation has to do to be worth a start. "Many in a row" is what counts, as only getting numbers back waits. |
| Taking memory | Whether the driver's pool is enough, or we'd need one of our own |
| Copying | How often numbers can go back and forth. "Pinned" is memory the system can't move, which is quicker to copy and slower to take. |
| Number by number | From how many numbers `map` and `add` gain, and what's gained by making one kernel of three |
| `matmul` | From what size it gains, and how far ours is from cuBLAS |
| A step | As many operations of the same sizes as a step of [the example](../../examples/language-model/README.md), and of larger ones |

"One core" is what the `tensor` module does now: the same `tensor.c`. The step is less than a real one there, as it only has the arithmetic.

## The files

- `measure.c` is the program. It checks every kind of answer against the processor's, and says `WRONG` if one is off.
- `kernels.c` is what runs on the card, and `kernels.h` is that as PTX, made by LLVM as its first lines say.
- `exp.h` is `exp` for both.
