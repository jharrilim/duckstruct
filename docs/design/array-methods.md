# Array methods: sorting, and taking arrays apart

Status: built.

## Goal

A program can put an array in order, take part of one, turn it round, and ask whether it
holds a value, the same way on both backends:

```duckstruct nocheck
let counts = for word in text.split(" ") |[:]| |acc| acc.set(word, acc.get_or(word, 0) + 1)
let top = counts.entries().sort_by(f(e) = e.value, descending=true).slice(0, 3)

for { key, value } in top { print("${key}: ${value}") }
```

Today none of this is there. Nor can a program write a good sort of its own: a merge sort
of 200,000 numbers in duckstruct takes 45 ms in a native program, but 30 s in JavaScript,
where each step copies the array it adds to. JavaScript's own sort takes 28 ms.

`map` and `filter` aren't needed: `for x in xs { ... }` and `for x in xs where ...` are
those.

## The methods

| Method | Gives |
|---|---|
| `xs.sort()` | The elements, all numbers or all strings, smallest first |
| `xs.sort_by(key)` | The elements in the order of `key(x)`, a number or a string |
| `xs.sort(descending=true)`, `xs.sort_by(key, descending=true)` | The same, largest first |
| `xs.slice(start, end)` | The elements from `start` up to `end`, which can be left out |
| `xs.reverse()` | The elements, last first |
| `xs.contains(x)` | Whether an element is `== x` |

Each gives a new array and leaves `xs` as it was.

## Decisions

1. **`sort_by` takes a key, not a function that compares two elements.** Sorting by a field
   is what's nearly always wanted, and `f(d) = d.quacks` can't be wrong, where a comparison
   can disagree with itself. The key is worked out once for each element.
2. **`descending` is a named argument,** as `.sort().reverse()` would also turn round
   elements with equal keys, and a string has no `-x`.
3. **Equal keys keep their order,** both ways. So sorting by two things is sorting twice,
   by the one that matters least first: `ducks.sort_by(name).sort_by(quacks)`.
4. **Numbers or strings, not both.** `<` compares only two of the same, so an array or a key
   of anything else is an error where it's sorted, naming the type found. Booleans and enums
   could be allowed later without changing what's here. (Tuples and arrays of keys since were:
   see [sequence-helpers.md](sequence-helpers.md).)
5. **NaN goes last,** both ways, as it's neither less nor more than anything. `0` and `-0`
   are equal.
6. **Strings are in the order of their characters** (code points), as `<` has them:
   `"B"` is before `"a"`, and `"z"` before `"é"`. A language's own order isn't something a
   program gets by accident; it would be a method of its own.
7. **`slice` takes positions as a string's does:** rounded down and kept within the array,
   so it never fails, and a negative one is the start.
8. **`contains` is `==`,** so structs, enums and arrays are found by what they hold, and NaN
   never is.
9. **A program's own method of one of these names clashes,** as one called `find` does
   today: calling it is an error that names both traits and says to rename one. So adding
   these can stop a program that has its own `reverse` from compiling, with a message that
   says what to do. Letting the program's own win would be kinder, but then a method could
   change meaning when a trait is added elsewhere in the file.

## How it's built

**One hidden built-in method does the ordering, and duckstruct the rest.** `__order` is for
an array of numbers or of strings, and gives the positions of its elements in order:
`["b", "c", "a"].__order(false)` is `[2, 0, 1]`. Everything else is in the prelude:

```duckstruct nocheck
f sort_by(self, key: f(_), descending: boolean) =
  for i in (for x in self { key(x) }).__order(descending) { self[i] }
```

`key` isn't declared to give a `number | string`, as a native program would then keep each
key as one or the other. `__order` says what it can't sort, as an error at the call:
`` cannot sort by `boolean` ``.

**Added after:** `sort` itself is `__sorted`, which gives the elements rather than their
positions. For numbers a native program then needs no positions at all; for anything else, and in
JavaScript, it's `__order` and then the same as above.

So, but for numbers, neither backend moves elements of kinds it has to know about, and nothing is counted or
freed but by the code that already does it.

- **JavaScript:** an array of positions, with `Array.prototype.sort` and a comparison
  ending in the positions themselves, so equal keys keep their order.
- **LLVM:** `Op::ArrayOrder`, a merge sort of the elements with their positions in a small C
  file, `sort.c`, linked only into programs that sort, as `map.c` is. **Fixed after:** integers
  were compared as `f64`s, here and in the checker, so an `i64` or a `u64` beyond 2^53 could be
  out of order; now they're compared as integers (`ds_sort_integers`, `Num::compare`).
  **Faster after:** numbers go by a radix sort, a byte at a time, but for the fewest, where a
  merge or an insertion sort is as quick. Keys are turned into unsigned integers in the same
  order first, `-0` into the same one as `0`, so equal elements still keep their order.
- **The checker** works out `__order` for keys it knows, up to a limit, as for `repeat`.

`slice`, `reverse` and `contains` are only duckstruct.

In a native program, making 200,000 numbers and 200,000 strings and sorting them three ways
takes 66 ms; in JavaScript, 170 ms with starting Node.

What the radix sort gave, in milliseconds, for the C functions alone on random elements:

| | `sort`, before | after | `sort_by`'s order, before | after |
|---|--:|--:|--:|--:|
| 1,000 `i64`s | 0.043 | 0.006 | 0.043 | 0.007 |
| 100,000 `i64`s | 10.1 | 1.4 | 10.1 | 1.8 |
| 1,500,000 `i64`s | 214 | 30 | 214 | 67 |
| 1,500,000 `f64`s | 241 | 62 | 241 | 93 |

Before, `sort` also read each element from its position, which isn't counted here. Strings
still go by the merge sort. Sorting 2 MB of numbers or more has been made quicker since: see
[large-pages.md](large-pages.md).

## Fixed first

Trying this out, and then building it, found bugs that were there already:

- **JavaScript compares strings by UTF-16 units** where they're only known as the program
  runs: `"😀" < "｡"` is true there, and false in a native program and to the checker.
  `<`, `<=`, `>` and `>=` had to agree before sorting could.
- **A native build refuses a method on arrays whose body is a plain `for`** giving elements
  (`f cut(self, n: number) = for i in 0..n { self[i] }`): "gives number, not its declared
  return type". `reverse` is one of those. Such a loop takes its elements' kind from what its
  body gives, where the checker doesn't know it.
- **Arguments left to a method's defaults were lost** where the receiver's type isn't known:
  `f t(xs) = xs.slice(1)`, called through an array of functions, ran `slice` with nothing for
  `end`. Whatever picks the implementation fills them in now: the wrapper that's registered
  for it in JavaScript, and `trait_method_call` on LLVM.
- **A prelude trait's defaults were dropped** as it was loaded (none had any).
- **A mistake found inside a prelude method was shown at a place in the prelude's own source,**
  wherever that fell in the program: `ducks.any(f(d) = d.age > 1)` pointed past the end of the
  file. It's shown at the call.

## Steps

1. **The two bugs above,** each with a program that runs on both backends.
2. **`slice`, `reverse` and `contains`** in the prelude.
3. **`__order`, `sort` and `sort_by`.** A test that sorts random arrays of numbers (NaN,
   `-0` and repeats among them) and of strings, and compares each with a simple insertion
   sort written in duckstruct; and the time for 200,000 elements on both backends.
4. **Docs:** the arrays page, with counting words to the most common ones as its example,
   and the same on the maps page.

## Later

- A `Set`, which `contains` on a long array is a slow stand-in for. **Fixed after:** the
  prelude's `Set`, made with `xs.to_set()` ([sequence-helpers.md](sequence-helpers.md), step 3).
- `min_by` and `max_by`: `sort_by(key)` then `get(0)` does it, slower. **Fixed after:** both, in
  the prelude, built on `__order` so they share `sort_by`'s rules (sequence-helpers.md, step 2).
- Keys of more than one part, `f(d) = [d.age, d.name]`. **Fixed after:** a tuple or an array of
  numbers or strings, compared part by part (sequence-helpers.md, step 5).
