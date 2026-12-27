# Tensors

Status: steps [1](#step-1-as-built) and [4](#step-4-as-built) are built: the module, [what this says of `dot`](#and-dot), and the example. The first measurements here are of prototypes in C.
Asked for in [issue 60](https://github.com/jharrilim/duckstruct/issues/60). How to use it is in
[the reference](../../site/src/content/docs/docs/reference/tensor.md).

A tensor is numbers of one type with a shape: 128 × 256 of them, or 4 × 128 × 64. Neural networks, images and statistics are worked out with them,
mostly by multiplying matrices.

```duckstruct nocheck
use tensor::{ Tensor }

let weights = Tensor::new(numbers, [256, 64])    // numbers: a [f32]
let hidden = input.matmul(weights).add(bias).map(f(x) = x.max(0f32))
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
   [`wide.rs`](wide-loops.md) already asks. [In Duckstruct it's slower](simd.md#step-7-matmul-stays-in-c). Everything else is written in Duckstruct, in the module, and read as assembly before it's called done.
6. **`f32` and `f64` to multiply.** Others are held, reshaped, added and converted (`t.map(f(x) = x as f32)`). `bf16` and `f16` are how weights are stored, more than how they're worked with, and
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

There are no operators yet: `a + b` on a type of one's own wasn't in the language when this was built. It [is now](operators.md), and `Add` for a `Tensor` is still to do. `a.matmul(w).add(b)`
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
- **[SIMD types](https://github.com/jharrilim/duckstruct/issues/59).** They're built, and `matmul` written with them is [16 to 26% slower](simd.md#step-7-matmul-stays-in-c) with AVX-512, so it stays in C.

[`Rows`](rows.md#next-to-tensors) stays: it's for a collection that grows and is searched.

## Steps

Each is a pull request.

1. **Built. The module, and `tensor.c` with it,** so that it's quick from the first day. The reference page, tests of each operation, of shapes that don't fit, and of
   0 and 1 as dimensions, and `matmul` for each kind of processor against the plain loop, to within its rounding, for every size up to 70 or so. A benchmark in
   `bench/` with Rust's `ndarray` beside it.
2. **Threads for large products.** Rows of an answer can be worked out apart. NumPy does it by itself, so a comparison that anyone makes has it.
3. **Shapes while compiling:** what's known kept in fields, and stops that are sure to happen.
4. **Built. The example, and the same in Rust,** with [what it showed](#step-4-as-built) of `exp`, turning, the largest and memory.
5. **What else the example shows:** adding a row to each row without a copy of it for each, and `mul` that writes over what nothing else holds.

### Step 1, as built

`tensor.c` has two functions: `ds_matmul_f32` (and `f64`), and `ds_laid`, which copies numbers that are given steps apart to one row after another. That's
`transpose`, `swap` and `repeat`. The module calls them by hidden methods of arrays, `__matmul` and `__laid`, and has the rest in Duckstruct
(`crates/std/ds/tensor.ds`).

In ns for each number multiplied and added, `f32`, on one thread:

| n | 8 | 32 | 128 | 512 | 1,024 |
|---|--:|--:|--:|--:|--:|
| `matmul`, AVX-512 | 0.078 | 0.011 | 0.011 | 0.011 | 0.011 |
| `ndarray` 0.16 | 0.115 | 0.026 | 0.023 | 0.020 | 0.020 |

What's small isn't copied to strips, so 8 × 8 is quicker than `ndarray` now. AVX-512 is the rest of the difference: `ndarray` has AVX2. With that alone the two are as quick as each
other. A product with one column is `dot`s of the rows, 0.08 ns.

The other operations, of 128 × 256 `f32`s, in ns for each number, called from Duckstruct:

| | `map` | `add` the same | a row | a column | a number | transpose | `sum_along(1)` | `sum_along(0)` | `max_along(1)` | `argmax(1)` | `map` of `exp` |
|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|
| Duckstruct | 0.10 | 0.11 | 0.21 | 0.44 | 0.11 | 0.32 | 0.18 | 0.085 | 0.68 | 1.24 | 3.75 |
| NumPy | | 0.10 | 0.20 | 0.26 | | 0.79 | 0.24 | 0.15 | 0.42 | 0.12 | 0.37 |

- **Sums are products with 1s:** `dot` along the last dimension and `matmul` along the others, as both already add up many at a time.
- **`exp` was ten times slower than NumPy's,** which works out 16 at a time where C's does one, and so was `argmax`. Both are in [step 4](#step-4-as-built).
- **Transposing 1,024 × 1,024** takes 1.0 ns, not 3.1, by blocks of 8 × 8. At 128 to 512 it's 0.4.
- **A new tensor for each step:** in `x.matmul(w).add(b).map(f)` the three make 0.33 ns a number of `add` and `map`. They stay loops of their own.

[`layers`](../../bench/README.md) is the benchmark: a network's layers, where most of the time is multiplying.

It needed these of the checker and the compiler, for any program:

- A method can call another of its own `impl` on any value of the type, not only on `self`. A tensor's do with `other`.
- `let zero: T = 0` in a generic function is each call's own type. Before, a fold from it was added up as `i32`s: 1 + 2 + 3.5 was 6.
- A number written in a program that's given to a `T` parameter by a name is what the others of that call are. `t.add(2)` was worked out in `f64`s, ten times slower.
- In JavaScript, a method that divides an integer field of its own struct cuts off the fraction. The type was only looked at in arguments whose type names one.

What JavaScript still does wrong: a function given to a generic one doesn't know its numbers' type there. So `div` of integers has fractions, and overflow isn't found. The reference says so.

### And `dot`

**Built.** [`dot`](array-methods.md) was held back in the way this isn't: 16 running sums in a fixed order, so that it gave the same everywhere, JavaScript
included. Now it has 32 with AVX2, and 64 with AVX-512 from 256 numbers up, both fused (`dot.rs`). Then what's left goes a register at a time, and then one by one.
In ns for each, called from Duckstruct, all in the cache:

| Numbers | 8 | 31 | 32 | 48 | 100 | 128 | 256 | 768 | 1,536 |
|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|
| `f32`, before | 2.5 | 6.8 | 2.7 | 3.6 | 7.0 | 8.8 | 16.6 | 44.8 | 88.5 |
| After | 2.3 | 5.1 | 2.7 | 3.3 | 6.1 | 6.1 | 9.8 | 28.7 | 57.4 |
| `f64`, before | 2.8 | 6.6 | 4.5 | 6.1 | 12.9 | 16.4 | 30.3 | 86.1 | 167 |
| After | 2.6 | 6.0 | 3.6 | 4.8 | 9.3 | 11.5 | 19.1 | 57.4 | 115 |

768 is a usual size for the vectors of a search. Below 32 it goes as before, and never asks which processor it's on. In C, 2 registers of sums
were slower than 4 from 256 numbers up, and 8 gained nothing. AVX-512 gains 8% over AVX2 there, and loses with fewer.

Rust's version of the [vector database](vector-db.md) does the same, so both still find the same scores and save the same bytes.

### Step 4, as built

[`examples/language-model`](../../examples/language-model/README.md) is a transformer of 103,000 weights that learns from 4,646 names, and
[`bench/language-model`](../../bench/language-model/README.md) times it against the same with `ndarray`. Each layer gives its result and a closure that goes
back through it. That needed nothing new of the module.

At first the two took as long as each other: 11.6 s and 11.3 s. Of ours 44% was `matmul`, and most of the rest was these. Now ours takes 9.2 s to
11.9 s, on a machine whose times move by a few percent:

| In ns for each number | Before | After |
|---|--:|--:|
| `map` of `exp` | 5.5 | 0.58 |
| `argmax(1)` | 1.77 | 0.45 |
| `max_along(1)` | 1.16 | 0.41 |
| `swap`, of 16 numbers at a time | 0.56 | 0.25 |
| `transpose` | 0.50 | 0.32 |

- **`exp` of an `f32`** (`exp.rs`) is arithmetic without a branch, written out in LLVM, so a loop does 4 to 16 at a time. In C, the same arithmetic was tried for all 2³² `f32`s: it's within 1.03
  units in the last place. An `f64`'s stays the C library's. One made the same way was no closer, and slower one by one.
- **`Math`'s methods give the type of float they're called on.** `f32.sqrt()` was an `f64`, so every use of one was followed by `as f32`. `__own(x, y)` has the
  checker make `y` the type that `x` is, which no `if x is f32` can do where a parameter is only a `number`.
- **Calls within calls:** `t.map(f(x) = x.exp())` calls a closure, which calls a method, which works it out. A loop's checks were only asked about ahead if what it called
  called nothing itself (`ahead.rs`). Now those are looked into, up to 4 deep, and any loop that calls small functions gains. It's most of what `exp` does above.
- **Turning:** what lies together is copied as whole rows, and `f32`s are transposed 4 × 4 at a time, in registers.
- **`max_along` and `argmax`** keep 8 numbers at a time instead of one, so that no step waits for the one before. `argmax` then looks for that number.
- **Memory:** glibc gives back all but 128 kB of what's freed, and asks for it again. It stops doing so once a program frees a large block of its own, so `main` starts with
  freeing one of 4 MB. That's 7% here. The programs in `bench/` are as quick as before. A program may hold up to 8 MB more than it needs.

It also needed these of the checker:

- What a method gives isn't "an object with only the methods used so far" when the value it's called on isn't known: `let out = x.twice()`, and then two methods of `out`.
- After something that surely ends a function early, in a call whose arguments are known, mistakes in what follows don't count: `if all.length() < 2 { wrong("short")? }`, and then
  `all[1]`, for `[]`.
- A function declared to give a `number` gives the type of its arguments' in LLVM too. It was an `f64`, though the right one.

And one limit is left: a closure's parameter with no type, used as an argument of one method and with a method of its own (`f(g) = g.sub(x.mul(g))`), has to say its type.

## What could go wrong

- **Very small matrices.** At 4 × 4 a number multiplied and added takes 1 ns: what's around the product is most of it.
- **Another processor.** Nothing here is measured on ARM, where C's vectors of 128 bits are all there is to use.
