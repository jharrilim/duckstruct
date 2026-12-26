# A small language model

Learns from a list of names, a letter at a time, and makes up new ones. It's a transformer, made the way the large
ones are, with 103,000 weights rather than billions. Learning takes about ten seconds on one core.

## Run it

It needs a `ds` built with `cargo build --release --features llvm`. From this directory:

```bash
ds compile
```

```bash
./output/llvm/language-model train
```

```text
learning from 4646 names, with 517 kept apart
step 0: loss 3.296
step 250: loss 2.183
step 500: loss 1.920
step 750: loss 1.838
step 1000: loss 1.883
step 1250: loss 1.868
step 1500: loss 1.867
step 1750: loss 1.783
done: loss 1.964, of the names kept apart
saved names.safetensors
```

Then it can make up names, and says which it was given to learn from:

```bash
./output/llvm/language-model make --count 12
```

```text
carline (a real one)
antona
hole
juli (a real one)
felisa (a real one)
evelissa
shy
vellia
krystin (a real one)
gerri (a real one)
kirstin (a real one)
deva
```

`--heat` is how often it takes a letter that it thinks less likely: at 0.3 the names are plain, and at 1.5 strange. `--seed`
gives other names. `--help` after `train` or `make` lists the rest.

## How it works

1. **Names are numbers** (`names.ds`). There are 27: the letters, and the end of a name. The model is given the
   letters so far, and gives each of the 27 a score for being the next.
2. **The model** (`model.ds`, `layers.ds`) has 64 numbers stand for each place in a name, and changes them in two blocks. In each,
   `attention` lets a place take from those before it, and `feed` works on each place by itself.
3. **The way back** says how each weight should change for a better guess. Each layer gives what it made, `out`, and a function,
   `back`: given how the result should change, that gives how what went in should, and the layer's weights. The model's is those of its layers,
   the last one first. Their tests change a number a little and see that the result moves as `back` said.
4. **Learning** (`training.ds`, `adam.ds`) does that for 32 names at a time, 2,000 times, and moves every weight a little each time.
   One name in ten is kept apart, and what the model makes of those says whether it learned or only remembers.
5. **The file** (`safetensors.ds`) is the format that others use for weights, so Python's `safetensors` can read it.

The loss is how far off the guesses are: the mean of -ln(p), `p` being the share given to the letter that came next. Guessing all 27 alike
is 3.296, which is where it starts.

It learns the same each time: the weights at the start and the names chosen come from a seed. On another processor the last digits
differ, as [`matmul`](../../site/src/content/docs/docs/reference/tensor.md) adds in the order that's quickest there.

`ds test` runs the tests. [How it compares with Rust](../../bench/language-model/README.md) is timed too.

## The names

`names.txt` has 5,163 first names from the 1990 census of the United States, which is in the public domain.
