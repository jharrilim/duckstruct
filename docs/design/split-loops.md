# Loops over the pieces of a string

Status: built.

```
let counts = for word in text.split(" ") |[:]| |acc| acc.set(word, acc.get_or(word, 0) + 1)
```

`split` made an array of every word, each a string of its own, and the loop then read each once.
For the 1.5 million words of `runt bench`'s `words` that took 125 MB, where the Rust a Rust
programmer would write takes 15, and a third of the time went to the system handing the memory over.
The number of instructions was already the same.

A release build now makes each piece as the loop comes to it (`mir/split.rs`). The loop keeps where
the next piece starts, finds where it ends, and makes that one string, which is usually freed before
the next is made and so uses the same memory again. The program isn't written any differently.

Best of 7 runs, taking turns:

| | Before | Now | Rust, an array of strings |
|---|--:|--:|--:|
| `words` | 138 ms | 89 ms | 162 ms |

Its memory goes from 125 MB to 27. Rust with slices of the text for words took 74 ms in the suite's run,
to this one's 90.

## When it's done

Strings never change, and cutting one neither prints nor fails, so doing it later gives the same
pieces. What has to be so is that no array is needed:

- **One loop reads the array, and reads one piece each time round, in order.** Asking how many there
  are is fine too: they're counted, which `split` did first anyway.
- **The loop isn't run again for the same array,** as one inside another loop is. The string would
  be cut again each time.
- **What it's cut at is written in the program, and isn't empty.** `split("")` gives the
  characters, which are found in another way.

Anything else is left as it was: an array that's returned, kept, indexed, or passed to a function.

At the top level a name is a global, as any function might read it. One that none does is taken for
the array itself, but not in a build with `debug = "full"`, whose debugger shows it.

The string cut is kept until the loop ends, where it might have been freed before it.

## Memory at the end of a page

The first version was slower than what it replaced: 194 ms, not 89. It was only with exactly 5,000
different words, and not with 4,900 or 5,100. The loop uses one block of memory for word after word,
and with 5,000 that block came last in a page of memory whose next page nothing had been written to.
The C library's `memcmp` reads 32 bytes at a time, with a mask for those it wasn't given. Where the
masked ones are in such a page, that took the machine measured 89 ns rather than 1, each time.

Any small string could be in such a place, so it's the pool that sees to it (`runtime.rs`): having
cut a block, it writes to the memory 64 bytes past it.

## Next

- **`chars()` and `split("")`**, which only need another way to find where a piece ends.
- **A loop feeding another.** The first one's body might print or fail, so when each step happens can
  be seen. [effects.md](effects.md) is about telling when it can't.
- **Pieces that aren't copied.** Rust's are slices of the text. The rest of the gap to it is likely
  mostly that, but every string would have to be able to be one.
