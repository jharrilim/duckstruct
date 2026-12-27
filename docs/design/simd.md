# Vectors of numbers (SIMD)

Status: a design. Nothing is built. The measurements are of prototypes in C and LLVM IR, but where they say Duckstruct.
Asked for in [issue 59](https://github.com/jharrilim/duckstruct/issues/59). [What's to be decided](#to-be-decided) is at the end.

A vector here is a few numbers that a processor works with at once: 16 `f32`s, or 64 `u8`s. LLVM makes most simple loops do that by themselves.
This is for the loops where it can't, as those over a language model's compressed weights.

```duckstruct nocheck
use simd::{ i8x16, u8x32, u8x64, i32x16 }

// Weights of 4 bits, two in a byte, each standing for one of 16 numbers, times the bytes of `xs`.
f weigh(codes: bytes, meaning: i8x16, xs: [u8]): i32 {
  let sums = for i in 0..xs.length() / 64 |i32x16::splat(0)| |sums| {
    let pairs = u8x32::load(codes, i * 32)
    let weights = meaning.lookup((pairs & u8x32::splat(15)).interleave(pairs >> 4))
    sums + u8x64::load(xs, i * 64).dot4(weights)
  }
  sums.sum()
}
```

There's nothing in it about processors. The program has it for each kind, and picks as it runs.

## What there is since the issue was written

- Integer types, `f16` and `bf16`, `Ptr`, `Buffer`, and threads.
- [Loops for wider processors](wide-loops.md): long loops are also built for AVX2 and AVX-512, and the program asks once which it has (`cpu.c`).
- [`dot`](tensors.md#and-dot) of floats, `matmul` and `exp`, each written for that by hand, in LLVM or C.

So the issue's second half, choosing as the program runs, is there inside the compiler. What's missing is a way for a program to say what's done at once.

## What was measured

On a 2.10 GHz Xeon with AVX-512, shared with others, best of 25 to 60 in turns, and twice.

**`u8`s times `i8`s, added up as `i32`s,** which is what the issue's kernels are made of. 16,384 of each, in ns:

| | Any processor | AVX2 | AVX2 and VNNI | AVX-512 | AVX-512 and VNNI |
|---|--:|--:|--:|--:|--:|
| A loop in Duckstruct now | | | | 580 to 730 | |
| The same loop in C | 2,450 | 695 | 1,110 | 565 | 515 |
| Vectors, in LLVM's own operations | 2,490 | 1,130 | 1,030 | 630 | 560 |
| Vectors, with the best instruction of each | 745 | 380 | 150 | | 80 |

**The same with weights of 4 bits,** looked up in a table of 16, for 8,192 numbers: 2,220 ns at best as a loop. As vectors it's 467 with AVX2, and
258 with VNNI.

Four things follow:

1. **The types alone would gain nothing.** The issue expects LLVM's `<N x T>` to be enough. It is for sums and products, but LLVM 22 doesn't make
   `vpdpbusd` of a loop, nor of vectors that are widened, multiplied and added up, even by its `llvm.vector.partial.reduce.add`. The 7 times is in having an
   operation for it, that the backend knows an instruction for on each processor.
2. **One width does for all.** 64 `u8`s at a time on a processor that does 32 or 16 took the same as 32 or 16 at a time did (61 ns and 154 for 1,024).
   So a program needn't be written for each, until it runs out of registers.
3. **A struct of 8 `f32`s with `add` and `mul`,** which needs nothing new, is 4 times *slower* than the plain loop, and some 26 times slower than `dot`.
4. **Every processor gains,** the oldest 3 times.

**What it costs to stop at an overflow,** in ns:

| | Wraps | Stops |
|---|--:|--:|
| `a + b`, arrays of 8,192 `i32`s, AVX2 | 907 | 980 |
| `a * b` | 880 | 1,434 |
| A sum | 300 | 660 |
| The first table's last, with `+` for each 64 | 80 to 115 | 220 to 230 |

## Decisions

1. **A module, `simd`, with a type for each kind of number and width:** `f32x4`, `f32x8`, `f32x16`, and so on up to 512 bits, of every number type but the 16-bit floats. They're
   values like any other: `==`, `print`, in structs and arrays. They come by `use`, so no program's names are taken.
2. **The compiler makes a function with vectors for each kind of processor,** and what calls it picks. No `@target`, and no `cpu::has`. The issue has
   both, as Rust does, and they'd bring what this language doesn't have:
   - Calling such a function where the processor lacks the instructions kills the program, or worse. The issue says so, and would have `unsafe` for it.
   - **The issue's own example would give wrong numbers.** `dot` is built for any processor and gives `dot_avx2` an `i8x32`. The one puts it in two
     registers of 128 bits, and the other reads one of 256. LLVM says nothing. (Tried with an `f32x8`.)
   - By 1 and 2 above, there's little to write differently for each. What there is, is in the operations.

   For the rest there's C: [`[libraries]`](../../site/src/content/docs/docs/calling-c.md) already builds a program's own `.c` files, whose functions can have any target.
3. **`+`, `-` and `*` of integers stop the program at an overflow,** as everywhere else, with the same message. `wrapping_add` and `saturating_add` say it if something else is meant.
   Usually the check can go: see [step 5](#steps).
4. **An operation gives the same on every processor,** and each has the best instruction for it. `a.dot4(b)` is the exact sum of each 4 products, though AVX2's own
   instruction for it (`vpmaddubsw`) cuts them off at 32,767. The exact way takes 380 ns there and not 180, and wrong sums aren't on offer.
   - But for `mul_add`, which rounds once where the processor can, and twice where it can't, as [`matmul` and `dot`](tensors.md#decisions) do. Asking LLVM for one rounding everywhere calls C's `fma` for
     each number. `a * b + c` rounds twice everywhere.
5. **`load` and `store` are of arrays and `bytes`, and checked.** One that goes past the end stops the program. The check goes ahead of the loop, as it does for `xs[i * 8 + 7]`
   ([cheaper-checks.md](cheaper-checks.md#an-index-worked-out-from-the-loops)). They needn't be aligned: an array's numbers start 24 bytes into a block, so they aren't.
   Reading through a `Ptr` can come later, in `unsafe`.
6. **A vector doesn't mix with a number:** `v * f32x8::splat(2)`, not `v * 2`. The checker takes `x * 2` to say that `x` is a number, where `x` is a parameter with no type.
7. **`<` is for one answer, so comparing each is a method:** `a.less(b)` gives a mask. `a == b` is whether all are equal.
8. **Native only,** like `thread`. In a browser it could only be slower than a loop. A module on both backends that wants it has a source for each, as `base64` does.

## What it has

| | |
|---|---|
| Making one | `f32x8::splat(x)`, `f32x8::load(xs, at)`, `f32x8::of([...])` |
| Taking it apart | `v.at(i)`, `v.to_array()`, `v.store(xs, at)`: the array with these from `at`, in place where nothing else holds it, as `set` |
| Arithmetic | `+ - *`, `/` of floats, `& \| ^ ~`, `<<` and `>>` by one amount for all, `min`, `max`, `abs`, `sqrt`, `mul_add` |
| Of integers | `wrapping_add`, `wrapping_sub`, `wrapping_mul`, and `saturating_add`, `saturating_sub` of 8 and 16 bits |
| Comparing | `less`, `at_most`, `same`: a mask, with `any()`, `all()`, `count()`, `& \| ^ ~`, and `mask.choose(a, b)` |
| Of all its numbers | `sum()`, `min_lane()`, `max_lane()` |
| To another type | `v as i32x16`, as many numbers, each as `as` does it. `low()`, `high()`, `a.join(b)` |
| Products added up | `a.dot4(b)`: `u8`s with `i8`s, 4 to an `i32`. `a.dot2(b)`: `i16`s, 2 to an `i32` |
| Moving about | `swizzle([...])`, `interleave`, and `table.lookup(places)`, by bytes |

`min` and `max` do as `Math`'s do with NaN. `/` of integers is an error that says why: no processor has it.

## How

- **The checker.** Each is an `opaque struct` of `simd.ds` that the compiler knows by name, as it knows [`Ptr`](ffi.md). So `use`, `is`, annotations, hovers and "native only" are there already.
  `operands_fit` and `binary_ty` (`inference/ops.rs`) learn that operators take two of the same. The operations are leaves (`externals`) with one table for
  their types and names, that `simd.ds` is made from: 30 types by hand is 30 places to be wrong.
- **MIR.** `Kind::Vector(NumTy, lanes)`, one for masks, and one `Op::Vector(VectorOp, Vec<Var>)`. Adding both to a copy, the compiler named 14 places that have to say what they do with
  them: counting (nothing), printing, comparing, debug info, and which passes may move them. Passes that reason about `Op::Arith` never see these.
- **For each processor.** `Function::wide` and `Op::HasWide` are there. A new pass finds the functions that have vectors, or are given or give them, and makes each three times,
  each calling its own kind. A call from outside picks, if no vector goes in or comes out. If one does, it calls the plain one, for what's said in decision 2.
  - A loop with vectors at the top level isn't in a function, so `wide.rs` takes it out into one, as it does others. It has to learn that a sum of float vectors has its order already.
  - What an `async` function has of its own is for any processor.
- **AVX-512's copies may use VNNI.** They're for processors with VBMI2, all of which have it. `cpu.c` should ask all the same.
- **In memory** a vector would be loaded as if it were aligned to its size, and it's in a block that's aligned to 8 or 16: that kills the program, and only sometimes. So
  every load and store of one that isn't on the stack is told 8, in one place, after the module is made.

## Steps

Each is a pull request, and measured before the next.

1. **Floats, for any processor:** the types, `splat`, `load`, `store`, `at`, arithmetic, `sum`, `==`, `print`, and in structs and arrays. It goes through every part of the compiler, with the least in each.
   With the reference page.
   - *Done when* a dot product written with `f32x16` is at least as quick as the plain loop's best, and AddressSanitizer finds nothing in arrays, structs, boxes, maps' values and tasks of them.
2. **For each processor.** *Done when* that dot product is within 10% of the built-in `dot` from 256 numbers up, it does the same on this processor and both emulated ones, and programs without vectors are the same to the byte.
3. **Integers and masks,** with overflow, `as`, comparing, wrapping and saturating.
4. **`dot4`, `dot2`, `lookup`, `interleave`, `swizzle`,** with VNNI. *Done when* the first table's loop is under 250 ns here, and a new benchmark, the 4-bit weights above, is within 10% of Rust with intrinsics and
   `is_x86_feature_detected!`.
5. **Checks ahead of the loop:** `load`'s and `store`'s, and the overflow of a running sum. `dot4` adds at most 130,560, so 16,000 rounds from 0 can't overflow an `i32`. That's the rule for
   [counters](cheaper-checks.md#1-one-check-ahead-of-a-loop), and is worth the 220 to 85 ns.
6. **ARM's `dotprod`, and VNNI without AVX-512** (Intel's laptops since 2021), each a further copy of only the functions with `dot4`. The second is 380 to 150 ns.
7. **`matmul` in Duckstruct,** to see whether it can do without `tensor.c`. If it's 5% slower, `tensor.c` stays, and this says why.

1 and 2 are most of the work. After 4, the issue's example can be written.

## Tests

- A program for each type and operation, against the same worked out one number at a time, with numbers at both ends of each type, NaN, and infinities. Values come from decoding, so that nothing is worked out while compiling.
- The same in all three kinds, by `loops_do_the_same_on_any_processor`: here, and emulated without AVX2 and with it. **The emulator can't do AVX-512,** so that's only tested where the machine has it.
- Overflow in the first number, the last, and one between, for each operator: the message, and its place.
- `load` and `store` at the last place that fits, one past it, and at -1.
- Random programs of vectors, against the same with arrays.

## What could go wrong

- **Longer to compile, and bigger.** Three of each function with vectors. Only programs that `use simd` pay it, but it should be measured in step 2.
- **Vectors given between functions that aren't put into each other** have to agree on how, which is why each kind only calls its own. Function values and callbacks need a test of that.
- **What LLVM does with masks** of single bits is good with AVX-512, and with AVX2 only within one function.
- **Nothing here is measured on ARM.** There, 128 bits are all there is, and so a vector of 512 is four registers of 32.

## Left out

- **Vectors as wide as the processor's,** as ARM's SVE has. A type of no known size would be new to everything.
- **Single instructions by name.** For those there's C.
- **16-bit floats.** Load them as `u16`s and convert.
- **Blocks with a scale** (NVFP4, MXFP8, the ggml kinds). They're a module on top of this, as [tensors.md](tensors.md#left-out) has it.

## To be decided

1. **`@target` and `cpu::has`, or the compiler does it?** This has the compiler do it, which isn't what the issue asks for.
2. **Does `+` stop at an overflow?** This says yes, at some cost until step 5. Rust's and Java's wrap.
3. **Native only?** This says yes. Being on both would mean a JavaScript version of each operation, and that the playground can run them.
