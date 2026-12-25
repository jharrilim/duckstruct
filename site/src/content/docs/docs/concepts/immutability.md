---
title: Immutability
description: Nothing in a Duckstruct program can be changed once it's made, how programs are written without changing anything, and what the compiler gains from it.
---

A Duckstruct value never changes once it's made. There is no assignment: a name keeps
the value it was given, a struct keeps its fields, and an array keeps its elements. What
would be a change elsewhere is a new value here, and the old one is still what it was.

This page says exactly what the rule covers, how programs are written under it, what the
compiler does with it, and what it costs.

## What can't change

The language has no `=` other than the one in a `let`, and no `+=`, `mut` or `var`. So
none of these can be written:

| | |
| --- | --- |
| Giving a name a new value | `count = 4` |
| Setting a field | `p.x = 5` |
| Setting an element or a key | `xs[0] = 9` |

It's the parser that refuses them, as an `=` it has no place for:

```duckstruct fails
let count = 3
count = 4
```

```text
error[parse::expected]: expected `;`, found `=`
 --> main.ds:2:7
  |
2 | count = 4
  |       ^ unexpected `=`
```

`p.x = 5` and `xs[0] = 9` get the same error, at their `=`.

Every method that sounds like a change returns a new value instead:

| | Gives | Leaves alone |
| --- | --- | --- |
| `xs.push(4)`, `xs + [9]`, `xs.sort()`, `xs.reverse()` | a new array | `xs` |
| `m.set("b", 2)`, `m.remove("a")`, `m.update(...)` | a new map | `m` |
| `s + "struct"`, `s.to_uppercase()`, `s.replace("d", "l")` | a new string | `s` |

The same goes for bytes, sets, tuples, objects and struct instances. A function can't
change what it's given either: there's no way to pass a variable so that the function
writes to it.

## A name can be used again

A second `let` of the same name is allowed. It makes a new variable, and the rest of the
block sees that one. Nothing that already holds the first is affected:

```duckstruct
let total = 10
let show = f() = total
let total = total + 5

print(total)    // 15
print(show())   // 10: `show` holds the first `total`
```

A `let` inside a block ends with the block, so it can't change a name outside it. This is
why an `if` or a loop can't update a variable from the code around it: their result has
to come out as their value.

## Writing without changes

Since blocks, `if`, `match` and loops all give values, the result of a computation is
bound once, where it's finished. What takes the place of a variable updated in a loop is
the loop's accumulator: each round's body gives the next value of it, and the loop gives
the last one. A `while` loop's state works the same way. [Loops](../../syntax/#loops)
covers all the forms.

```duckstruct
let words = "the quick brown the lazy the end".split(" ")

let lengths = for w in words w.length()
let long = for w in words where w.length() > 3 w
let letters = for w in words |0| |sum| sum + w.length()
let counts = for w in words |[:]| |seen| seen.update(w, 0, f(n) = n + 1)
let powers = while xs.length() < 5 |[1]| |xs| xs.push(xs[xs.length() - 1] * 2)

print(lengths)         // [3, 5, 5, 3, 4, 3, 3]
print(long)            // ["quick", "brown", "lazy"]
print(letters)         // 26
print(counts["the"])   // 3
print(powers)          // [1, 2, 4, 8, 16]
```

To carry several things through a loop, make the accumulator an object, a struct or a
tuple, and give a new one each round.

A struct with one field different is a new struct. `...p` gives it the fields of `p` that
[aren't written](../../core-types/#changing-some-fields):

```duckstruct
struct Point { x: number, y: number }
trait Moves { f with_x(self, x: number): Point; }
impl Moves for Point { f with_x(self, x: number) = Point { ...self, x } }

let p = Point { x: 1, y: 2 }
let q = p.with_x(9)

print(p)   // Point { x: 1, y: 2 }
print(q)   // Point { x: 9, y: 2 }
```

## Where the rule ends

The rule is about values. A few values are names for something the runtime or the system
keeps, and that thing does change:

- **A channel.** `send` adds to what's waiting in it and `recv` takes from it, so two
  names for one channel see each other's sends. It's the one built-in type like this, and
  the one whose `==` asks "is it the same one" rather than comparing contents.
- **Files, connections, sockets, databases and child processes.** A `File` value stays
  the same while the file's contents and cursor move, and it stops working after `close()`.
- **Handles and `Ptr`s from C.** What they refer to is C's, and C can change it. A C
  function that writes through a pointer doesn't write to a Duckstruct variable: its
  [`out` parameter](../../calling-c/#out-parameters) comes back as part of the result.
  Arguments given to C are meant only to be read, which the compiler can't check.

```duckstruct
use task::{ channel }

let inbox: Channel<number> = channel()
let same = inbox
same.send(7)

print(inbox.length())   // 1
print(inbox == same)    // true
```

- **A [`Shared`](../../reference/thread/#shared-1).** It holds one value, which any thread or task can
  replace. The value itself still never changes: whoever has it keeps it as it was.

State that several tasks need goes in a `Shared`, or is kept by one task, which the others reach over
a channel.

## What the compiler gains

**Memory.** A value can only hold values made before it, so no two can hold each other,
and counting references frees everything with no cycle collector: see
[Why counting is enough](../memory-management/#why-counting-is-enough). And since nobody
can watch a value change, one that nothing else holds can be changed where it is. In a
native program `push` and string `+` do so whenever the count is 1, which is what makes
the loops above linear: see [Updating in place](../memory-management/#updating-in-place).
The JavaScript backend does the same for a `push` onto a fold's accumulator, when it can
see in the loop's body that nothing else uses the array.

**Compile-time evaluation.** Once the checker knows a value, it knows it everywhere the
name is used, since nothing in between could have changed it. So it can work out what's
done with it:

```duckstruct
let xs = [1, 2, 3]
let ys = xs.push(4)
print(ys.length() + xs.length())
```

```js
const xs = [1, 2, 3];
const ys = [1, 2, 3, 4];
console.log(7);
```

A channel's methods are never worked out this way, as what's in a channel isn't a fact
about the value. [Compile-time evaluation](../compile-time-evaluation/) has the rest.

**Sharing and copying.** Two names for one array can't interfere, so a `let`, an argument
and a captured variable all share one block rather than copying it. And a copy can't be
told from the original, since `==` compares contents, so the compiler is free to copy
where sharing would be unsafe.

## Tasks and threads

[Tasks](../../async/#how-tasks-run) take turns on one thread and share values freely. A
value a task holds is the same after an `await` as before it, whatever ran in between.
What can differ is the outside world, and what's in a channel.

A native [thread](../../reference/thread/) doesn't share values with the tasks, even
though sharing would be safe to read. The reference counts aren't: they're changed
without locking, so two threads can't hold one block. What a thread's function captures
is copied for it, what's sent on a channel a thread holds is copied as it's sent, and
what the thread returns is handed back without a copy. Immutability is what makes this
invisible: a program can't tell that it got a copy. The compiler refuses a thread's
function that reads a top-level value other than a number, a boolean or a function,
since the tasks hold those.

## What it costs

- **No shorthand for a nested change.** Changing one field deep inside a struct means
  writing out each struct on the way down.
- **A dropped result goes unnoticed.** `xs.push(4)` on a line of its own compiles with no
  warning and does nothing. The new array has to be bound or returned.
- **Copies happen when a value is shared.** In a native program, a `push` onto an array
  that something else still holds copies it, so pushing onto an array inside a loop while
  also keeping the old one is quadratic. In JavaScript every `push` copies, apart from
  the fold case above.
- **State needs threading through.** A counter or a cache can't sit in a variable that
  functions update. It's passed in and returned, carried by a loop, or owned by a task
  behind a channel.
- **Structures that point both ways can't be built directly.** A tree whose nodes hold
  their parents, or a graph of nodes holding each other, has to be held as a map or an
  array of nodes that name each other by key or index.
- **Giving data to a thread copies it**, however large.
