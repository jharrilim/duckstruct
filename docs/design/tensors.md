# Tensors

Status: a design, not built. The measurements are of prototypes in C. Asked for in
[issue 60](https://github.com/jharrilim/duckstruct/issues/60).

A tensor is numbers of one type with a shape: 128 × 256 of them, or 4 × 128 × 64. Neural networks, images and statistics are worked out with them,
mostly by multiplying matrices.

```duckstruct nocheck
use tensor::{ Tensor }

let weights: Tensor<f32> = Tensor::new(numbers, [256, 64])
let hidden = input.matmul(weights).add(bias).map(f(x) = x.max(0))
print(hidden.shape())                            // [128, 64]
```

## What was measured

### Multiplying

Two n × n matrices of `f32`s on one thread, in ns for each number multiplied and added (2.30 GHz Xeon with AVX-512):

| n | 8 | 32 | 128 | 512 | 1,024 |
|---|--:|--:|--:|--:|--:|
| A loop in a loop in a loop | 0.35 | 0.35 | 0.66 | 0.9 to 1.7 | |
| Every row with every column, by `dot` | 0.43 | 0.15 | 0.09 | 0.08 | 0.14 |
| The same in Duckstruct now, with `slice` and `dot` | | | | 0.26 | |
| Tiles, any processor | 0.21 | 0.09 | 0.060 | 0.059 | 0.059 |
| Tiles, AVX2, fused | 0.21 | 0.04 | 0.022 | 0.020 | 0.021 |
| Tiles, AVX-512, fused | 0.31 | 0.02 | 0.013 | 0.012 | 0.012 |
| Rust's `ndarray` | 0.12 | 0.03 | 0.023 | 0.020 | 0.021 |
| NumPy (OpenBLAS) | 1.20 | 0.03 | 0.014 | 0.011 | 0.011 |

**Tiles** work out a few rows by 2 vectors of the answer at a time, which stay in registers while going down 256 of what's added up. The right-hand matrix
is copied to strips of that width first, so it's read in order. Any good library does so, and it's why the time doesn't grow with n. Of 4, 6, 8 and 12 rows,
6 were best with AVX2 and 8 with AVX-512, which has twice the registers.

**Fused instructions** multiply and add with one rounding. Every processor with AVX2 that matters has them. Without them it's 0.028 with AVX2 and 0.020
with AVX-512.

### Turning, and adding

| For each number, in ns | n = 128 | 512 | 1,024 |
|---|--:|--:|--:|
| Transposing | 0.34 to 0.43 | 0.41 to 0.50 | 3.1 |
| Adding two tensors | 0.09 to 0.23 | 0.32 to 0.37 | 0.39 to 0.42 |

That matters for whether a transpose has to be a view. In one layer of a small transformer (128 long, 256 wide, 4 heads) it comes to 70 µs of
transposing to 3,300 µs of multiplying: 2%. (3 ns at 1,024 is from rows a power of 2 apart falling in the same places of the cache. Smaller blocks would help.)

Adding is mostly waiting for new memory. That's what taking the place of a tensor nothing else holds would save, as arrays already do.

## Decisions

1. **A small module, `tensor`, with one type, `Tensor<T>`.** Shapes, elementwise arithmetic, sums along a dimension, and `matmul`. No layers, no gradients,
   no random numbers: those are programs, and the example is where they'd be.
2. **What it holds is its type,** `Tensor<f32>`, as for `[f32]` and `Rows<f32>`. The issue has a `DType` that's looked at while the program runs. That's for
   reading a file that says what it has, and there the reader can say what it wants: see [files](#files).
3. **In one piece, a row after another, always.** `reshape`, and taking a part along the first dimension (`t.at(3)`, `t.slice(0, 64)`), share the
   numbers. `transpose` and other parts copy. So a tensor is an array, where in it this one starts, and a shape.
   - Strides would make a transpose free, and every other operation two: one for numbers that lie together, and a slow one. NumPy programs
     are full of `contiguous()` for that. It would save 2% above, or less: `matmul` copies its right-hand side to strips anyway, and could take it turned for nothing.
   - It can be given to C, a file or a GPU as it is.
4. **As quick as the processor can.** `matmul` uses fused instructions where there are any, and adds in whatever order is quickest. So the last bits of an
   answer may differ between two processors, and from JavaScript's, as they do with NumPy, `ndarray` and every BLAS. On one machine a
   program gives the same each time. JavaScript is for a page's small examples and has no say in this: it gets the plain loop.
5. **`matmul` is C, linked where it's used** (`tensor.c`), as sorting and maps are, with a copy each for any processor, AVX2 and AVX-512, chosen by what
   [`wide.rs`](wide-loops.md) already asks. Everything else is written in Duckstruct, in the module, and read as assembly before it's called done.
6. **`f32` and `f64` to multiply.** Others are held, reshaped, added and converted (`t.to_f32()`). `bf16` and `f16` are how weights are stored, more than how they're worked with, and
   integers would have to stop at an overflow.
7. **Shapes that don't fit stop the program, and say both:** "Tensor.matmul can't multiply [128, 256] by [64, 256]: 256 isn't 64". Where the shapes are
   known, that should be [an error while compiling](#shapes-while-compiling).

### Shapes that differ

`add`, `sub`, `mul` and `div` take a number, or a tensor of the same shape, or one that's repeated to fit, as in
[NumPy's rule](https://numpy.org/doc/stable/user/basics.broadcasting.html): dimensions are matched from the last, and one that's 1 or missing is repeated.

**With one change: one of the two must already have the answer's shape.** In NumPy `[3]` with `[3, 1]` gives `[3, 3]`, as both are repeated. It's almost
always a mistake, a famous one, and gives no error, only wrong numbers. Here it's refused, and a `reshape` or `repeat` says it if it's meant.

Sums along a dimension keep it, as 1, so that they fit what they're of: `t.div(t.sum_along(1))` makes each row add up to 1.

`matmul` takes two dimensions, or more: the last two are the matrices, and those before are
[a stack of them](https://numpy.org/doc/2.0/reference/generated/numpy.matmul.html), either the same in both, or missing in the second. The heads of a transformer are that. Of one dimension
there's `dot`.

## What it has

```duckstruct nocheck
Tensor::new(numbers, shape)          // a [T] and its shape, which has to hold as many
Tensor::filled(shape, 0f32)
Tensor::from(shape, f(at) = ...)     // each worked out from where it is

t.shape()   t.numbers()              // an [i32], and a [T]
t.get([i, j])   t.at(i)   t.slice(from, to)
t.reshape(shape)   t.transpose()   t.swap(a, b)   t.repeat(shape)

t.add(u)  t.sub(u)  t.mul(u)  t.div(u)      // u: a tensor, or a number
t.map(f(x) = ...)
t.matmul(u)

t.sum()  t.max()                     // of all
t.sum_along(d)  t.max_along(d)  t.argmax(d)
```

There are no operators: `a + b` on a type of one's own isn't in the language, and it's a question for more than tensors. `a.matmul(w).add(b)`
reads well enough in the order it happens.

`softmax` is four of these, and stays out: `let e = t.sub(t.max_along(1)).map(f(x) = x.exp())`, then `e.div(e.sum_along(1))`.

## Shapes while compiling

Languages either have shapes in types, which everyone has to write (`Tensor<f32, 128, 256>`), or find mistakes when the program runs, perhaps after an hour.
Our checker may be able to do better than both. It already follows known values through calls:

```duckstruct nocheck
f need(a: [i32], b: [i32]) = if a[1] != b[0] { [0][a[1]] } else { 1 }
print(need([2, 3], [4, 5]))          // error: index 3 is past the end of an array of 1 element
```

So `matmul` of shapes that a program writes out could be checked with nothing for it to declare. Two things are missing, both of use to
any program:

- **A struct's field forgets what's known.** With `T { shape: [2, 3] }`, `t.shape[2]` is found when the program runs. `[2, 3][2]` is found while compiling.
- **A stop that's sure to happen isn't an error while compiling,** except for the ones the checker knows itself. A module should be able to say which are.

And a danger: a function is checked, and may be compiled, again for each set of known values, so a program with 50 shapes shouldn't get 50 copies of
`matmul`. Shapes should be known to the checker alone. That needs looking into by itself, so it's a step of its own, and the module has to be good without it.

## Files

Weights mostly come as [safetensors](https://github.com/huggingface/safetensors): 8 bytes with the length of a JSON header, the header, with each tensor's type, shape and where it
is, and then the numbers. With `file`, `json` and `bytes` that's about 60 lines, so it starts in an example. Reading one says what it should be, and
converts or fails: `weights.read_f32("layer.0.weight")?`.

## An example

A module like this is only shown to be right by a program that needs it, as the vector database did for `Rows`. **A small language model, trained from
nothing on a list of names, that then makes up new ones:** a transformer of a layer or two, the way back through it, an optimizer, and saving. It needs no download,
it's a few hundred lines, and it uses every part above. The same in Rust with `ndarray` would be its benchmark, with the losses compared to a few digits.

## Left out

- **Compressed weights** (4 and 8 bits, in blocks with a scale). Each format is its own type, and they can be a module of their own later.
- **GPUs** ([issue 68](https://github.com/jharrilim/duckstruct/issues/68)). Being in one piece is what they'd need of this.
- **[SIMD types](https://github.com/jharrilim/duckstruct/issues/59).** With them `matmul` could be written in Duckstruct. It isn't a reason to wait.

[`Rows`](rows.md#next-to-tensors) stays: it's for a collection that grows and is searched.

## Steps

Each is a pull request.

1. **The module, and `tensor.c` with it,** so that it's quick from the first day. The reference page, tests of each operation, of shapes that don't fit, and of
   0 and 1 as dimensions, and `matmul` for each kind of processor against the plain loop, to within its rounding, for every size up to 70 or so. A benchmark in
   `bench/` with Rust's `ndarray` beside it.
2. **Threads for large products.** Rows of an answer can be worked out apart. NumPy does it by itself, so a comparison that anyone makes has it.
3. **Shapes while compiling:** what's known kept in fields, and stops that are sure to happen.
4. **The example, and the same in Rust.**
5. **What the example shows:** reusing memory, or whatever it is.

### And `dot`

[`dot`](array-methods.md) is held back in the way this isn't: 16 running sums in a fixed order, so that it gives the same everywhere, JavaScript included. In C, ns for
each, all in the cache:

| Numbers | 32 | 128 | 768 | 4,096 |
|---|--:|--:|--:|--:|
| As it is | 5.4 | 11.3 | 56.7 | 258 |
| AVX2, fused, 32 sums | 6.7 | 9.9 | 29.1 | 129 |
| AVX-512, fused, 64 sums | 33.3 | 24.0 | 44.0 | 114 |

768 is a usual size for the vectors of a search, and would take half as long. It's its own pull request: `Rows` and the [vector database](vector-db.md) use it, and
`bench/vector-db` stops unless both languages save the same bytes, which would have to become the same to within rounding.

## What could go wrong

- **A new tensor for each step.** `a.matmul(w).add(b).map(f)` makes three. Arrays take the place of one nothing else holds, and loops that feed each other
  become one, but whether that still works through a struct and a shape has to be looked at in step 1.
- **Small matrices.** At 8 × 8 the tiles are slower than `ndarray` (0.21 to 0.34 ns, to 0.12), and a program with many small ones would notice. Below some size it
  should skip the strips.
- **Turning at 1,024** takes 8 times as long for each number as at 512. Smaller blocks should fix it, and step 1 should measure.
- **Another processor.** Nothing here is measured on ARM, where C's vectors of 128 bits are all there is to use.
