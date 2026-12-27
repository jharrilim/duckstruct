# Vectors of numbers (SIMD)

Status: steps 1 to [6](#step-6-as-built) are built, and [7](#step-7-matmul-stays-in-c) was tried: `matmul` stays in C. The first measurements here are of prototypes in C and LLVM IR, but where they say Duckstruct.
Asked for in [issue 59](https://github.com/jharrilim/duckstruct/issues/59). [What was to be decided](#decided) is at the end.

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

1. **Built. Floats, for any processor:** the types, `splat`, `load`, `store`, `at`, arithmetic, `sum`, `==`, `print`, and in structs and arrays. It goes through every part of the compiler, with the least in each.
   With the reference page.
   - *Done when* a dot product written with `f32x16` is at least as quick as the plain loop's best, and AddressSanitizer finds nothing in arrays, structs, boxes, maps' values and tasks of them.
   - [As built](#step-1-as-built), both are so.
2. **Built. For each processor,** with `mul_add`, which is the first operation that differs between them. *Done when* that dot product is within 10% of the built-in `dot` from 256 numbers up, it does the same on this processor and both emulated ones, and programs without vectors are the same to the byte.
   - [As built](#step-2-as-built), it is from 1,024 up. At 256 it's 1.6 ns behind.
3. **Built. Integers and masks,** with overflow, `as`, comparing, wrapping and saturating. And what's left of the table for floats: `of`, `to_array`, `min`, `max`, `abs`, `sqrt`, `min_lane` and `max_lane`,
   and `load` and `store` of `bytes`, which is for vectors of `u8`s.
   - [As built](#step-3-as-built).
4. **Built. `dot4`, `dot2`, `lookup`, `interleave`, `swizzle`,** with VNNI. *Done when* the first table's loop is under 250 ns here, and a new benchmark, the 4-bit weights above, is within 10% of Rust with intrinsics and
   `is_x86_feature_detected!`.
   - [As built](#step-4-as-built), neither was quite so: the loop took 274 ns, and the benchmark 1.5 times as long as Rust. [Step 5](#step-5-as-built) got the first to 184, and the second to 1.3.
5. **Built. Checks ahead of the loop:** `store`'s. (`load`'s are, since step 2, and the overflow of a running sum of `dot4`s, since step 4.) And what [step 4](#step-4-as-built) found was left: indexes in the loop without checks, and several running sums.
   - [As built](#step-5-as-built).
6. **VNNI without AVX-512** (Intel's laptops since 2021), **and ARM's `dotprod`,** each a further copy of only the functions with `dot4`. The first was 380 to 150 ns in the prototype.
   - Built, [as here](#step-6-as-built), with `i8mm` as well.
7. **Tried. `matmul` in Duckstruct,** to see whether it can do without `tensor.c`. If it's 5% slower, `tensor.c` stays, and this says why.
   - It's 16 to 26% slower with AVX-512, so [it stays](#step-7-matmul-stays-in-c).

1 and 2 are most of the work. After 4, the issue's example can be written.

## Step 1, as built

`crates/std/src/simd.rs` has a macro that makes the module's source and its leaves from a table of the six types, so there's no `simd.ds`. `tycheck/src/vectors.rs` says which names are vectors, `mir/lower/vectors.rs` checks
what `load`, `store` and `at` are given, and `llvm/vectors.rs` makes the instructions.

**How quick it is.** The dot product of 16,384 `f32`s, in ns, two runs on the processor above. Everything here but `dot` is made for any processor:

| | |
|---|--:|
| A plain loop | 10,070 |
| `f32x4` | 3,310 |
| `f32x8` | 2,450 |
| `f32x16` | 2,380 |
| Two sums of `f32x16` | 2,140 |
| The built-in `dot`, which has AVX-512 | 1,600 |

`store` in a loop over an array takes 3,620 to 4,000, and `set` one by one 4,020 to 4,380. Both copy the array first, as something else holds it.

The loop's machine code with `f32x16` is what one would write by hand: four multiplications from memory, and four additions.

**What wasn't in the design:**

- **`store` is `set`,** of several numbers: the same `Op::ArraySet`, given a vector. So what makes `set` change an array in place, and what holds an array and lets go of it, does the same for `store`, and only what writes the numbers is new.
- **A task's frame.** LLVM keeps what a task has while it waits, and reads a vector there as one that's at a multiple of its size, which can be 64. Told nothing else, it was given a block at a multiple of 16. So the frame of a
  task with vectors is put at a multiple of what LLVM asks for, in a block with room for that, and where the block starts is kept in the word before it.
- **Loops for wider processors** ([wide-loops.md](wide-loops.md)) are functions made for AVX2 that one for any processor calls, so decision 2's hazard is there already. A loop isn't made one if it's given an `f32x8`, or
  anything longer, in registers. Structs of more than a few parts are given in memory, so a loop that reads `config.scale` is still made one where `config` has a vector too. A loop that works *on* vectors never is: that's step 2.
- **Unions** share their members' memory word by word, so a vector in one is its words.
- **A parameter with no type** is an object once something is called on it, and no operator takes one. So `f(v) { v.sum(); v * v }` was an error. Where `simd` is used and all that's called on the parameter is what a vector has, it isn't.

**`sum` adds halves,** the second to the first, until there's one number. That's quicker than one by one, and the same on every processor. So `f32x16`'s sums aren't those of a plain loop, to the last digit.

**Tests.** `simd` does all of every type's operations against the same one number at a time, and `simd_held` has vectors in everything that holds a value. Both, and the rest of the programs with vectors, are run under AddressSanitizer
(`vectors_use_their_own_memory`), which needed `Compiler::with_address_sanitizer`, as tasks need C that the tests of `codegen` alone don't link. Each safeguard above was taken out to see a test fail.

## Step 2, as built

`mir/versions.rs` makes the versions, before loops are made for wider processors (`mir/wide.rs`), which leaves them alone.

**How quick it is.** The dot product of `f32`s with `mul_add`, in ns, the best of 12 runs on the same kind of processor (AVX-512), with nothing else running:

| Numbers | One sum of `f32x16` | Two | The built-in `dot` |
|--:|--:|--:|--:|
| 64 | 6.5 | 6.1 | 3.6 |
| 256 | 11.3 | 11.8 | 9.7 |
| 1,024 | 42.9 | 40.7 | 37.5 |
| 16,384 | 1,206 | 1,207 | 1,197 |

So it's within 10% from 1,024 up, with two sums, and not at 256, which was the aim. The 1.6 ns are for asking which processor it is, and whether the arrays are long enough.
(This machine is quicker than step 1's: compare within a table.)

**What it costs.** Programs without vectors are the same to the byte: 466 of them. The tests with vectors take 10 to 20% longer to compile (288 ms and not 259 for one with one such loop), and have 1 to 60% more code: the most is `simd`,
which is nothing but vectors.

**What wasn't in the design:**

- **Only a function with a vector in a loop picks.** Picking is a question and a call, for each call. With `f number(i) = v.at(i)` made three times, LLVM couldn't put it where it's called any more. Others have versions for those of
  what calls them, and are otherwise as they were.
- **The top level has versions as a whole,** where the design had its loops taken out into functions. Those can only be simple ones, that read little and stop nowhere.
- **What the backend writes for itself** (`ds_set_...`, `ds_eq_...`) is given vectors too, so it's written for each kind: `LlvmGenerator::code` says which in its name. Any kind that has a vector somewhere in it counts, as `ds_set_...` is named after its
  array and is given an element.
- **`vectors::mixes_kinds` looks over every call** once the program is made. If it found one between two kinds with a vector in registers, the program would be made for any processor, and slower rather than wrong. In a debug build of the compiler, as tests are,
  it stops there. It found the last point's case.
- **`load`'s checks go ahead of the loop,** which was for step 5. They were 40% of the time at 256 numbers. `check_ahead` did all of it but take `load` for a function to put where it's called.
- **What gives a task or a thread a vector of more than 128 bits** has no versions: there's one kind of task.
- **A dev build has no versions,** as it isn't optimized. So `mul_add` rounds twice there.

**A bug from step 1.** A struct with an `f32x8`, read out of an array, could end the program. LLVM makes a load of a struct whose vector is then taken out a load of the vector alone, and takes that to be at a multiple of 32, though the struct's was
told 8. So structs with vectors are now loaded a field at a time (`vectors::unalign`).

**Tests.** `simd_versions` has functions given and giving vectors in every way there is, and `simd_versions_top` the top level. They do the same on this processor, on one with AVX2 and on an old one. Each safeguard was taken out to see one of them fail.

## Step 3, as built

`std/src/simd.rs` makes 30 types and 6 masks from one table. Only `splat`, `load` and `of` are a leaf for each type. The rest are one for all of them, and the checker works out what each gives (`TyCheck::vector_leaf_ty`).

**How quick it is.** 8,192 numbers, in ns, on a processor with AVX-512. These are the best of a few runs, and vary by 20% or so from one time to another: compare within a row.

| | Vectors | The same, `wrapping_` | A plain loop |
|---|--:|--:|--:|
| `a + b`, `i32x16` | 1,454 | 1,283 | 1,020 |
| `a * b` | 2,227 | 1,694 | |
| A sum | 492 | 233 | 404 |
| The largest of `f32`s | 820 | | 17,988 |
| How often a byte is in `bytes`, `u8x64` | 93 | | 1,067 |

So for adding up integers or arrays of them, the plain loop is as good. `a + b` checks each `store` in the loop, which is for step 5.

**What wasn't in the design:**

- **A mask is an integer,** with a bit for each answer, and not a vector of single bits. Code for each kind of processor would give one of those in its own way. An integer is given alike by all, so a function that's given or gives only masks
  is no danger. Within a function LLVM makes it the comparison's vector again. The bits past the last answer are always 0, as `==` and `count` read them all.
- **One mask for each count,** `mask2` to `mask64`, whatever the numbers are.
- **A sum of integers stops only if the whole doesn't fit.** Checking each step of adding halves would stop at an order that no one wrote.
- **`+` and `-` of signed integers look at signs,** where LLVM's own check compares twice.
- **`count()` is at most as many as there are,** which lets the checks of a loop that adds them up go ahead of it.
- **Counting bits is an instruction** (POPCNT) that a processor is now asked for along with AVX2. All that have the one have the other.
- **`of` with an array that's written out makes no array.** That took 7 ns, and takes 0.6. With the wrong number of them it's an error of the checker's.
- **Types after `as` weren't resolved,** as only names of numbers could be there. Now they're looked up as others are.
- **`xs` in `load` and `store` of `u8`s has no type,** nor do `choose`'s vectors. `[u8] | bytes` would be given as a union, which is slower. The checker says what goes there (`TyCheck::vector_param`).

**What it costs.** 491 programs without vectors are the same as before, but for POPCNT's name where a loop is made for wider processors.

**Tests.** `vectors_stop_where_a_number_does_not_fit` has 612 overflows, or numbers next to one, in the first place, the last and one between, and each on three kinds of processor. `simd_integers`, `simd_small_integers`, `simd_as`, `simd_masks` and
`simd_bytes` do every operation of every type against the same one number at a time. Besides, 480 random programs gave what a model of them in Python said, on all three. What made those isn't in the repository.

## Step 4, as built

**How quick it is.** In ns, the best of some runs, with AVX-512 and VNNI:

| | Vectors | A plain loop |
|---|--:|--:|
| `u8`s times `i8`s, 16,384 of each | 274 | 709 |
| Weights of 4 bits, 8,192 | 197 | 10,600 |
| `i16`s times `i16`s, 16,384 of each | 830 | |

They take the same with `+` as with `wrapping_add`. The first is over the 250 aimed for. It reads arrays, whose numbers start 24 bytes into a block, so each read of 64 is from two cache lines, and that's most of the time.

**Against Rust.** The benchmark [`weights`](../../bench/README.md) is a matrix of 512 rows of 1,024 weights of 4 bits. Rust's is written with the processor's instructions by name, and takes 115 ms where this takes 174: **1.5 times as long, and not
within 10%.** With rows of 4,096, 148 and 211. The machine was shared, and moved by 10% or more. What the difference is, from Rust written in other ways:

- **Four running sums.** Rust's has four, as each has to wait for its last, and adds products straight into them. Ours has one, and adds the products apart. Rust written so takes 131 (and 168).
- **Indices.** `i * 32` is worked out and widened to 64 bits in each round, where Rust's goes up by 32. The loop without checks has the same sums as the one with them, and LLVM isn't told that they fit.
- **What's around a short loop.** Some 25 instructions ask whether its checks hold, and `sum()` adds in 64 bits to see whether the sum fits. That's 5 ns for each row of 16 rounds.

The second would gain plain loops too, and changes programs without vectors, so it's apart from this.

**What wasn't in the design:**

- **`lookup` stops the program at a place over 15,** where processors differ: x86's gives 0 or takes the last 4 bits, and ARM's gives 0. The check goes where lowering sees that it can't fail (`most_of`), as with `& 15` and `>> 4`. What's left of the loop
  then has no stop of its own, so its other checks go ahead.
- **`dot2` can overflow, in one case:** four times -32,768. The instruction gives the least `i32` for that, which no other sum is, so one comparison finds it.
- **What can't stop the program isn't called.** `a.interleave(b)` is the operation itself, not a call to `simd`'s function that does it (`Lowerer::vector_call`). The passes that look at loops see what it is, and there's less for LLVM to put in place.
- **Running sums are bounded** by what's added: `dot4`, and vectors of small integers made larger with `as`. That was for step 5. Up to 8,000 rounds aren't checked, and longer loops are as they were.
- **AVX2 has no better `dot4`** that's exact. Splitting off each `u8`'s top bit keeps `vpmaddubsw`'s sums in 16 bits, and was only 3 to 5% quicker.
- **On processors without AVX2** `lookup` reads the table one number at a time, as what every x86-64 has can't do it.
- **AVX-512's versions use VBMI too,** for `interleave`: 3 instructions, not 11. The program asks for it and VNNI. All processors that were picked before have both.

**What it costs.** The 495 programs without vectors give the same LLVM IR, but for the names of VBMI and VNNI where a loop is made for processors with AVX-512. (LLVM may choose other instructions for those.)

**Tests.** `simd_products` does each operation against the same one number at a time, at both ends of each type, and four programs stop where a sum or a place is too much. Each safeguard was taken out to see one fail. Besides, 400 random programs gave what
a model of them in Python said, on three kinds of processor.

## Step 5, as built

**`store`.** Whether there's room is asked once, for the first place and the last, as for `load`. A loop goes on with the array that `store` gives, so each round's is another as far as the compiler can see. It's as long as the first, if all that's
done to it on every way round is setting elements, and that's what is asked about. In ns, for 4,096 numbers, before and after:

| | Before | After |
|---|--:|--:|
| `xs * by + out`, `f32x16` | 459 | 216 |
| `out * by`, `f32x8` | 666 | 223 |
| `out ^ 1`, `u8x32` | 173 | 58 |

**Indexes.** In the loop without checks, a place in an array is worked out in 64 bits. All its steps were asked about, so they fit, and it's the same number. LLVM then sees that it goes up by as much each round. Telling it instead that `i * 32`
doesn't overflow changed nothing: it doesn't make use of that where the index has been made an `i32`. It goes for loops without vectors too: see [cheaper-checks.md](cheaper-checks.md#places-in-64-bits). The dot product of 16,384 `u8`s and `i8`s went from
237 ns to 184.

**`interleave` of bits of one vector,** as with `x & 15` and `x >> 4`, makes that one's numbers twice as large and shifts them. What step 4 used, `vpermt2b`, is three steps for Intel's processors. This was the most of what the benchmark had left: Rust's
own version takes 169 ms with it, and 141 without.

**Several running sums aren't made of one.** Rust's version of the benchmark is up to 10% quicker for its four, but Duckstruct's isn't, written so by hand: 173 ms, and 166 with one. A program can have them, as it must for floats, whose sums can't be put in
another order. Such a loop had all its checks left. So now, for loops with vectors:

- They may have 240 instructions, and what they call 80, where other loops may have 60 and 30.
- They're asked about from 4 rounds on, not 8.
- A sum's first value may be in a struct that's made before the loop.
- A shift by a number that's written out isn't checked.

**Against Rust,** in ms, on a shared machine that moves by 10% or more:

| | Step 4 | Step 5 | Rust |
|---|--:|--:|--:|
| `weights` | 195 | 168 | 127 |

That's 1.3 times as long. About 3 ns around each row of 16 rounds is most of what's left: the questions, and `sum()`, which looks at whether its result fits. The loop itself takes as long as the same one written in Rust.

**What it changes for programs without vectors.** 26 of the 500 without have other code, for the indexes, and of the benchmarks `layers` and `tally`, which take the same time.

**Tests.** `simd_store_loops` holds each kind of loop against the same one number at a time, and `index_kinds` does for indexes of each type of integer. Three programs stop as they did. Each safeguard was taken out to see one fail. Besides, 3,160 random
loops, one in eight of which stops, do the same as those made by step 4's compiler, down to the backtrace. Half were also run on two emulated processors.

## Step 6, as built

**AVX-VNNI,** which adds up products of bytes 256 bits at a time, on processors with no AVX-512. In ns, on one processor told that it's each kind, but for the benchmark `weights`:

| | AVX2 | And AVX-VNNI | AVX-512 |
|---|--:|--:|--:|
| `u8`s times `i8`s, 16,384 of each | 424 | 214 | 184 |
| Weights of 4 bits, 8,192 | 326 | 174 | 138 |
| `weights`, in ms | 340 | 191 | 166 |

- **Only what comes to a `dot4` has the fourth version,** by itself or in what it calls. For the rest it calls those for AVX2, which have a vector in the same registers. So a function with no `dot4` is as it was, and so are programs without vectors, but for the
  number that AVX-512 is asked for by.
- **It's asked about last.** There are processors with AVX-512 and not this, and the wider is as quick or quicker.
- **Servers from before Ice Lake** have VNNI in AVX-512's way only, and are slower for using that, so they stay with AVX2.

**Tests.** No emulator has AVX-VNNI, and a test's own processor is only of one kind. So a program can be built to take it that it's of a given one (`Compiler::with_processor`), and all programs with vectors are run as AVX2 and as this. `cpu.c` is held against
what Rust's library says of the processor. Besides, 1,240 random loops did the same as all three.

**ARM.** Every processor has the same registers there, so only what comes to a `dot4` has versions, and what it calls without one is there once. `dotprod` has products of two `i8`s or two `u8`s, and not of one of each, as `dot4` is: that's `i8mm`'s. So it's made
three times, for any, for `dotprod` and for `i8mm`. **None of it is measured, as there was no such machine:** these are the cycles for 64 `u8`s times 64 `i8`s in a loop, by LLVM's models of three processors.

| | Neoverse N1 | Neoverse V1 | Apple M1 |
|---|--:|--:|--:|
| Before | 29 | 14 | 19 |
| Any processor | 25 | 10 | 13 |
| `dotprod` | 14 | 6 | 8 |
| `i8mm` | 8 | 2.7 | 3 |

(Each is modeled on all three, though the N1 and M1 have no `i8mm`.)

- **Which have what.** Apple's have `dotprod`, and from the M2 `i8mm`. Of servers, those with a Neoverse N1 (Graviton 2, Ampere's Altra) have `dotprod`, and those with a V1, N2 or later (Graviton 3) both. A Raspberry Pi 5 has `dotprod`, and a 4 neither.
- **With `dotprod`,** 128 is taken from each `u8`, and then 128 times each `i8` is added: 64 times, twice, as a byte can't be 128. Taking away -128 times it instead is an instruction longer.
- **For any,** a product fits in 16 bits, so it's made there, and not in 32.
- **Which a processor has, the system says:** a program can't ask an ARM one by itself. It's `getauxval` on Linux, and `sysctlbyname` on macOS, **which hasn't been run**.

It's tested by an emulator, which has all three kinds: the programs with vectors, 80 random ones of `dot4` with numbers at the ends of their types, and what the system says.

**Compiling a large function** is quicker, on any processor: which blocks come before which was worked out with a set for each block. `simd_products` took 105 s, and takes 9.

## Step 7: `matmul` stays in C

`tensor.c`'s way was written in Duckstruct: tiles of a few rows, whose sums stay in registers, over strips of the right-hand matrix that are copied next to each other. A tile is one loop, and this is it with two rows and one vector across:

```duckstruct nocheck
let sums = for k in 0..deep |{ s0: zero, s1: zero }| |s| {
  let x = f32x16::load(b, at + k * apart)
  let y0 = f32x16::splat(a[from + k])
  let y1 = f32x16::splat(a[from + mid + k])
  { s0: y0.mul_add(x, s.s0), s1: y1.mul_add(x, s.s1) }
}
```

Two n × n matrices of `f32`s, in ns for each number multiplied and added, and how many times as long as `tensor.c` that is. The best of 15, in turns with it, on one processor with AVX-512 that's told it's each kind. A second run was within 0.1 of each ratio, and mostly 0.03:

| n | 32 | 64 | 256 | 512 |
|---|--:|--:|--:|--:|
| **AVX-512,** `tensor.c` | 0.0149 | 0.0126 | 0.0122 | 0.0129 |
| 8 rows by two `f32x16` | 0.0188, 1.26 | 0.0148, 1.18 | 0.0152, 1.24 | 0.0152, 1.17 |
| 6 rows by one | 0.0263, 1.82 | 0.0219, 1.73 | 0.0203, 1.64 | 0.0202, 1.58 |
| **AVX2,** `tensor.c` | 0.0227 | 0.0194 | 0.0198 | 0.0205 |
| 8 by two | 0.0398, 1.76 | 0.0354, 1.82 | 0.0341, 1.72 | 0.0347, 1.69 |
| 6 by one | 0.0273, 1.25 | 0.0226, 1.16 | 0.0206, 1.08 | 0.0208, 1.05 |
| **Any processor,** `tensor.c` | 0.0634 | 0.0583 | 0.0579 | 0.0584 |
| 8 by two | 0.0609, 0.96 | 0.0575, 0.99 | 0.0566, 0.98 | 0.0572, 0.98 |
| 6 by one | 0.0643, 1.03 | 0.0601, 1.03 | 0.0591, 1.03 | 0.0596, 1.03 |

The numbers were the same as `tensor.c`'s. It only did widths that are a multiple of a tile's, and `f32`: the rest would have been written if this had been quick enough.

**The loop itself is as good as C's.** With AVX-512, a round of 8 by two is 16 `vfmadd`, 8 numbers spread over a register, two loads and four instructions to go round: fewer than `tensor.c`'s. All its checks went ahead of it. What's slower is around that:

- **One shape for all processors.** AVX-512 has 32 registers, so a tile of 16 sums keeps it busy. AVX2 has 16, half as wide: there the same tile's sums are 32 registers' worth, and most go to memory and back in each round. A tile that fits AVX2 has 6 sums
  with AVX-512, which waits for them. `tensor.c` has a shape for each, and a program [can't ask](#decisions) which processor it's on. This is the one that no work on the compiler's loops would mend.
- **Where an array's numbers start,** 24 bytes into a block. So each load of 64 bytes from a strip is of two cache lines, and `tensor.c` puts its strips where none is. Its own strips moved by 24 bytes cost it 12 to 14% at 512 and 1,024, and nothing at 64, where it makes none.
- **About 30 ns for each tile,** to ask whether all that it reads and writes is there. That's nearly all of the difference at 32 and 64, and 4% where a tile goes down 256.
- **Setting the answer to 0 first** is 1 to 2% for large matrices, and 6 to 7% at 32 and 128. `tensor.c` is given room that isn't set yet.

**Since then, [large arrays start at a cache line](aligned-arrays.md),** which came of this. With AVX-512, 8 by two now takes 1.27, 1.24, 1.08 and 1.05 times as long as `tensor.c`, and with AVX2, 6 by one takes 1.27, 1.20, 1.06 and 1.05 times. So large matrices are close, and small ones as
far behind: `tensor.c` reads those where they are, and got quicker too. What's left is the checks, and that no one shape does for both. That would take a way to say how many registers there are, such as a number that each version has its own of. Nothing else has asked for one yet.

## Tests

- A program for each type and operation, against the same worked out one number at a time, with numbers at both ends of each type, NaN, and infinities. Values come from decoding, so that nothing is worked out while compiling.
- The same in all three kinds, by `loops_do_the_same_on_any_processor`: here, and emulated without AVX2 and with it. **The emulator can't do AVX-512,** so that's only tested where the machine has it.
- Overflow in the first number, the last, and one between, for each operator: the message, and its place.
- `load` and `store` at the last place that fits, one past it, and at -1.
- Random programs of vectors, against the same with arrays.

## What could go wrong

- **Longer to compile, and bigger.** Three of each function with a vector in a loop, and of what those call. [Measured](#step-2-as-built): some 10 to 20% longer.
- **Vectors given between functions that aren't put into each other** have to agree on how, which is why each kind only calls its own. `mixes_kinds` looks over every call. Function values are no danger: a call says which function it's of.
- **What LLVM does with masks** of single bits is good with AVX-512, and with AVX2 only within one function.
- **Nothing here is measured on ARM,** only [modeled](#step-6-as-built). There, 128 bits are all there is, and so a vector of 512 is four registers of 32.

## Left out

- **Vectors as wide as the processor's,** as ARM's SVE has. A type of no known size would be new to everything.
- **Single instructions by name.** For those there's C.
- **16-bit floats.** Load them as `u16`s and convert.
- **Blocks with a scale** (NVFP4, MXFP8, the ggml kinds). They're a module on top of this, as [tensors.md](tensors.md#left-out) has it.

## Decided

1. **`@target` and `cpu::has`, or the compiler does it?** The compiler does, which isn't what the issue asks for.
2. **Does `+` stop at an overflow?** Yes, at some cost until step 5. Rust's and Java's wrap.
3. **Native only?** Yes. Being on both would mean a JavaScript version of each operation, and that the playground can run them.
