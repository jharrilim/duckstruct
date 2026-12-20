---
title: Chaining array methods
description: Building a result from an array in steps, with methods and loops, and when one loop does better than a chain.
---

This guide works through an array of sales, step by step: grouping them, keeping some, adding
them up and sorting the totals. It uses the methods every array has (see
[Arrays](../../docs/reference/arrays/)) and [loops](../../docs/syntax/#loops), and ends with
when to write the steps as one loop instead.

## A chain of steps

Each array method returns a new array, so they chain, each step reading what the one before
made:

```duckstruct
struct Sale { item: string, amount: number }

let sales = [
  Sale { item: "bread", amount: 3 },
  Sale { item: "seed", amount: 12 },
  Sale { item: "bread", amount: 5 },
  Sale { item: "pond", amount: 40 },
]

// The items with sales over 4, by how much they sold, most first.
let totals = sales.group_by(f(s) = s.item).entries()
let big = for e in totals where e.value.any(f(s) = s.amount > 4) {
  (e.key, for s in e.value |0| |sum| sum + s.amount)
}
print(big.sort_by(f(t) = t.1, descending=true))   // [("pond", 40), ("seed", 12), ("bread", 8)]
```

Step by step:

1. [`group_by`](../../docs/reference/arrays/#group_by) makes a map from each item to its
   sales, and the map's [`entries`](../../docs/reference/maps/#entries) make it an array of
   `{ key, value }` again.
2. A `for` loop with `where` keeps the items with a sale over 4, using
   [`any`](../../docs/reference/arrays/#any), and makes each into a tuple of the item and its
   total. The total is itself a loop, folding the sales with `|0| |sum|`.
3. [`sort_by`](../../docs/reference/arrays/#sort_by) puts the largest total first.

## One loop instead of a chain

The methods are eager, as loops are: each step makes its whole array before the next one
starts, rather than passing elements along one at a time. That's simple to follow, and fine
for most arrays. Where it matters, in a loop that runs often over a big array, write the steps
as one `for` loop, which makes no array between them:

```duckstruct
let xs = [5, 2, 8, 1, 9, 4]

// The squares of the even numbers before the first 9 or more, added up: two arrays
// (the run before 9, then the squares), then the sum.
let chained = for x in (for y in xs.take_while(f(y) = y < 9) where y % 2 == 0 { y * y }) |0| |sum| sum + x

// One loop, and no array in between.
let looped = for x in xs |0| |sum| if x >= 9 { break sum } else if x % 2 == 0 { sum + x * x } else { sum }

print(chained)   // 68
print(looped)    // 68
```

`where` keeps some elements, `{ ... }` makes each into something else, `|init| |acc|` folds them
into one value, and [`break`](../../docs/syntax/#leaving-a-loop-early) stops early: together
they do what `take_while`, `count`, `find` and the rest do, in one pass.

## See also

- [Arrays](../../docs/reference/arrays/): every array method, and what other languages call
  them.
- [Maps](../../docs/reference/maps/): what `group_by` returns.
- [Loops](../../docs/syntax/#loops): `where`, folds and `break`.
