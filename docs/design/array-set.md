# Replacing an element of an array

Status: built, all three steps. The measurements are of the prototype, but where it says so.

## Goal

An array can grow (`push`), but a program can't replace one of its elements without making it
again: `for i in 0..xs.length() { if i == at { x } else { xs[i] } }`. So a sieve, a table for
dynamic programming, a grid that's filled in and a hash table each take a whole array's work for
every element they change. [map.md](map.md) notes it as a reason for maps to be built in.

It was also what was behind `nbody`, the furthest from idiomatic Rust of the benchmarks (1.20x). Rust
works each pair of bodies out once and changes both. A new array each step has to work each pair
out twice: 20 square roots and divisions for 5 bodies, not 10.

## Using it

```duckstruct nocheck
let xs = [3, 12, 40]
print(xs.set(1, 7))                 // [3, 7, 40]
print(xs)                           // [3, 12, 40]
print(xs.update(1, f(x) = x + 1))   // [3, 13, 40]
print(xs.swap(0, 2))                // [40, 12, 3]

// Primes below n.
let sieve = for i in 2..n where i <= 46340 && i * i < n |for _ in 0..n true| |s|
  if s[i] { for k in 0..(n - 1 - i * i) / i + 1 |s| |s| s.set(i * i + k * i, false) } else { s }
```

| Expression | Gives |
|---|---|
| `xs.set(i, x)` | The array with `x` at `i` |
| `xs.update(i, change)` | The array with `change(xs[i])` at `i` |
| `xs.swap(i, j)` | The array with the elements at `i` and `j` in each other's place |

## Decisions

1. **Methods, and a new array.** Arrays stay immutable, and `xs` is as it was. An `xs[i] = x`
   would be the first thing in the language that changes a value. `set` and `update` are what a
   map calls them.
2. **An index that's out of range, or isn't whole, stops the program,** with the message `xs[i]`
   gives (`index 5 is out of range: the array's length is 3`), at the method's place. Leaving the
   array alone would hide a mistake. Growing it would need something to put between: that's
   `push`. The index is checked after both arguments are worked out.
3. **The value has to fit the elements' type,** as for `push`. The result's type is the array's
   with the value's, so a `[]` can't be set at all.
4. **In place where nothing else holds the array,** as `push` is, and otherwise a copy. A loop
   that sets its accumulator copies at most once, the first time, when what it started from is
   still used elsewhere.
5. **`update` is there for elements that are arrays, maps, strings or structs of them.**
   `g.set(y, g[y].set(x, v))` copies the row each time, as `g` holds it while it's set.
   `g.update(y, f(row) = row.set(x, v))` takes the row out first. 2,000,000 changes to a grid of
   300 by 300: 97 ms, and 12.5 ms with the row taken out (Rust: 7.2 ms).
6. **`swap` is there because the natural way to write it copies.**
   `xs.set(i, xs[j]).set(j, xs[i])` gives the right answer, but reads `xs` after its first `set`, so
   the first is a copy. Reading both elements first isn't: 15 ms and 1.9 ms for 200,000 swaps in
   an array of 1,000.
7. **They're methods of arrays only.** Not of bytes, where the same would do, until something needs
   it. A slice of an array is a new array, so there's nothing to say of it.

A program with its own trait giving arrays a `set`, `update` or `swap` gets the error it would for any
built-in method, where it's called.

## The checker

`set` is a built-in method: `(i32, T) -> [T]`. An array whose elements are known, set at a known
index, is known too, as for `push`. A known index out of range is an error, as
`xs[5]` is. One of another type than the element there leaves an array of the types there were, so that
setting the only `Option::None` to an `Option::Some` doesn't refuse a `None` later. `update` and `swap` are written in Duckstruct, in the prelude:

```duckstruct nocheck
f update(self, i, change) = {
  let value = self[i]
  self.__emptied(i).set(i, change(value))
}
f swap(self, i, j) = {
  let a = self[i]
  let b = self[j]
  self.set(i, b).set(j, a)
}
```

`__emptied` is a hidden built-in method, as maps have: natively it leaves nothing at `i`, so that `value` is
the only one holding it. For elements that aren't counted, such as numbers, it's the array itself.

## Native

- `Op::ArraySet(array, index, value)` takes over the array and the value, as `ArrayPush` does. Its
  function `ds_set_…` asks whether the count is 1, and if it isn't, has `ds_own_…` make a copy, out
  of the way. Then it writes the element, and lets go of the one that was there.
- Lowering checks the index as `xs[i]` does. The same checks are left out where a range proves them.
- **An element read out of the array may be borrowed from it,** and `set` lets go of the old one. So
  a borrowed element that's still used has to be counted before the `set`, as before a map's. The
  ownership pass counts every element read that's used, so nothing had to be added.
- Passes that move or copy loops (`merge.rs`, `ahead.rs`, `sizes.rs`, `wide.rs`) know the operations
  they take. One they don't know stops them, which `ArraySet` is. (A `set` doesn't change a length, so
  another array's length could still be asked once.)

### Asking once

With a check on every `set`, `nbody` is level with idiomatic Rust. Without, it's ahead:

| `nbody`, 3,000,000 steps | |
|---|--:|
| Now | 234 ms |
| Rust, the same steps | 245 ms |
| Rust, idiomatic | 201 ms |
| `set`, asking each time | 208 ms |
| `set`, asking once | 177 ms |
| C, in place | 174 ms |

What `set` gives is held by nothing else. LLVM can't find that out, as for all it knows writing an
element changes the count. `mir/unique.rs` does, after the ownership pass: an array that `set`, `push` or
a loop has just made is held by its variable alone until there's a `dup` of that, as that's the only way
anything else comes to hold it. So where there's none, each `ArraySet` of it is an `ArrayPut`, which
doesn't ask.

A loop's running array is one of those from its second round on. For the first, `ArrayOwnIf` ahead of the
loop makes it one, with a copy if it's shared. A copy that wasn't needed would be new work, so that's only

- where every round sets an element of it before it ends or the loop is left, and
- if there'll be a round: what the loop's first block asks is asked ahead of it too.

So an inner loop asks once for each round of the outer one, which may have an inner loop with no rounds.
After the loop, its array isn't known to be alone, as there may have been no round. As built, `nbody` takes
0.92x as long as idiomatic Rust.

It made no difference to a sieve (120 ms and 122 ms, Rust 104 ms) or a knapsack table (318 ms and
301 ms, Rust 374 ms), whose loops wait on memory or on what was just written. (A loop like the knapsack's now has nothing left
to ask, and does several rounds at a time: see [tables.md](tables.md).)

## JavaScript

`set` copies (`slice`, then the element). A loop's accumulator is set in place where `push` appends in
place (`owned.rs`): the run of the loop marks the array it made with its token. That needed one more
thing than `push`. A `push`'s body rarely reads the accumulator, and a `set`'s nearly always does
(`acc.set(i, acc[i] + 1)`), which counted as another use and would have had it copy. Reading `acc[j]` in
the arguments of a `set` of `acc`, or before the result is made, doesn't let the array out, so it isn't
counted, as `acc.length()` isn't where it's read first. That's only where an element has no array in it
(`TyCheck::holds_no_array`): one that's taken out of the accumulator may be one the loop made.

200,000 `set`s of an array of 200,000 structs took over a minute as copies, and 0.1 s in place.

`__emptied` does nothing there, so `update` copies the element it changes, as a map's does. `update` and
`swap` are functions, which don't know that what they're given is a loop's, so each copies the array.

## Steps

1. **`set`**, on both backends, in place on both. Tests, reference page, and `nbody` written to work each
   pair out once, with its Rust.
2. **`update` and `swap`**, with `__emptied`.
3. **Asking once**, natively. `nbody` is then ahead of idiomatic Rust.

`nbody.ds` changed with it to work each pair out once, so its row can't be compared with the one before.
What was its idiomatic Rust is now the only one, as both do the same. `knapsack` was added.

## Not yet

- **Making `xs.set(i, xs[j]).set(j, xs[i])` not copy.** The reads could be moved ahead of the first
  `set`, but the errors have to come in the same order.
- **Two at a time.** In C, `nbody` as it's written now, with two square roots and divisions done at once,
  is about 1.5 times as quick for 20 bodies or more with exactly the same result, but 4 to 14% for 5.
  LLVM doesn't do it, as the sums have to be added up in order.
- **Setting a range** of elements at once.
- **`swap` and `update` in place in JavaScript.**
