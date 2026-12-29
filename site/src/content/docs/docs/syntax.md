---
title: Syntax Basics
description: Variables, functions, operators, conditionals, objects, loops and destructuring.
---

Duckstruct syntax is expression-oriented: blocks, conditionals and loops all
produce values, and the last expression in a block is its result.

## Statements

Each statement goes on its own line. To put two on one line, separate them with `;`:

```duckstruct
let a = 1
let b = 2; print(a + b)
```

Writing two statements on one line without `;` between them, like `let x = 1 print(x)`,
is a compile error.

A call's `(`, an index's `[` and a struct literal's `{` go on the same line as what
comes before them. On the next line, each starts a new statement, so these are two:

```duckstruct
let total = (1..=10).length()
(1..5).length()
```

A call's arguments can still spread over several lines once the `(` is open.

## Comments and printing

```duckstruct
// A comment runs to the end of the line.
print("hello") // prints: hello

/* A block comment runs to the closing star and slash,
   over as many lines as it needs. */
let total = 1 /* or in the middle of a line */ + 2
```

Block comments can hold other block comments, so a stretch of code can be commented
out even when it has comments of its own.

## Variables

`let` binds a name to a value. Bindings can't be reassigned, and values don't change. (`=` without a
`let` is only for [a browser object's properties](../reference/browser/#setting-a-property).)

```duckstruct
let count = 3
let price = 2.5
let greeting = "hello"
let ready = true
print(count * price)
```

## Functions

Functions are introduced with `f`. The body is a block whose last expression is
the result, or a single expression after `=`:

```duckstruct
f add(a, b) {
  a + b
}

f double(x) = x * 2

print(add(1, double(4)))
```

A parameter can have a default, and an argument can be given by name (see
[Optional parameters](../functions-and-traits/#optional-parameters)):

```duckstruct
f price(amount, tax = 2, tip = 0) = amount + tax + tip

print(price(10))          // 12
print(price(10, tip=3))   // 15
```

A function without a name is a value, so it can be stored, passed and returned.
See [Functions and Traits](../functions-and-traits/) for closures.

```duckstruct
let inc = f(x) = x + 1
print(inc(41))
```

## Printing

`print` writes a number, a string or a boolean, and anything else as it's written in a
program:

```duckstruct
struct Point { x: number, y: number }
enum Color { Red, Rgb { r: number } }

print("hello")                     // hello
print(["a", "b"])                  // ["a", "b"]
print(Point { x: 1, y: 2 })        // Point { x: 1, y: 2 }
print([Color::Red, Color::Rgb { r: 9 }])   // [Color::Red, Color::Rgb { r: 9 }]
print(["ana": 3])                  // ["ana": 3]
```

A struct or an enum can say how it's written, by implementing
[`ToString`](../reference/prelude/#tostring). It then goes in a string's `${...}` too:

```duckstruct
struct Money { cents: number }

impl ToString for Money { f to_string(self) = "${self.cents / 100} dollars" }

print(Money { cents: 1250 })            // 12.5 dollars
print([Money { cents: 300 }])           // [3 dollars]
print("it's ${Money { cents: 300 }}")   // it's 3 dollars
```

A struct's fields are in the order it declares them, and an object's in the order of their
names. `print` doesn't take [bytes](../reference/bytes/) themselves: say how to write them,
with `.to_hex()` or `.to_text_lossy()`.

A native program can write to stderr, or part of a line, with
[`os`](../reference/os/#writer)'s `eprint`, `stdout()` and `stderr()`.

## Operators

```duckstruct
let n = 7
print((n + 1) * 2 - n / 7)    // arithmetic: + - * /
print(n % 3)                  // 1: the remainder after dividing
print(n >= 5 && n != 6)       // comparisons and && (short-circuit)
print(n < 0 || !(n > 10))     // || and ! (short-circuit)
print("duck" + "struct")      // + joins strings
print("n is " + n)            // ...and a string with a number
print("apple" < "banana")     // strings compare alphabetically
```

Each operator takes particular types, and using one on others is a compile error:

| Operator | Takes |
|---|---|
| `+` | two numbers, two strings, a string and a number (in either order), or two arrays |
| `-` `*` `/` `%` | two numbers |
| `&` `\|` `^` `<<` `>>` `~` | integers (see [below](#bitwise-operators)) |
| `<` `>` `<=` `>=` | two numbers, or two strings |
| `==` `!=` | any two values |
| `&&` `\|\|` `!` | booleans |

`==` compares what values hold: `[1, 2] == [1, 2]` is `true`, and so are two objects or
two instances of the same struct with equal fields. `+` on two arrays makes a new array
of both: `[1] + [2, 3]` is `[1, 2, 3]`.

Arithmetic and the comparisons can be given to a struct or an enum of your own: see
[Operators on your own types](../functions-and-traits/#operators-on-your-own-types).

So `1 - "a"` and `1 + true` don't compile. `==` between values that can never be equal,
like `1 == "a"`, compiles with a warning, since it's always `false`. A number joined to
a string is written as `print` writes it: `"n is " + 0.5` is `"n is 0.5"`.

`%` binds like `*` and `/`, and its result has the sign of the left side, as in
JavaScript: `-7 % 3` is `-1`.

### Bitwise operators

`&` (and), `|` (or), `^` (exclusive or), `<<` and `>>` (shifts) and prefix `~` (flip every
bit) work on the bits of [integers](../core-types/#number-types):

```duckstruct
let flags = 0b0101u8
print(flags & 0b0100u8)       // 4
print(flags | 0b1000u8)       // 13
print(flags ^ 0xff)           // 250
print(~0u32)                  // 4294967295
print(1u32 << 31)             // 2147483648
print(-16 >> 2)               // -4
print(0x80000000u32 >> 4)     // 134217728
print(flags & 4 == 4)         // true: `&` binds tighter than `==`
```

- `&`, `|` and `^` take two integers of one type, as `+` does: `flags & 4` makes the `4` a
  `u8`, and an `i32` with a `u8` is an error.
- A shift gives its left side's type, and the amount may be any integer type. Bits shifted
  past the type's width are dropped, not an overflow: `1u8 << 7 << 1` is `0`. The amount
  must be from 0 to one less than the type's width in bits (0 to 7 for a `u8`); any other
  stops the program, and is a compile error when it's known while compiling.
- `>>` keeps a signed type's sign (`-16 >> 2` is `-4`) and fills an unsigned one with 0s.
- `~x` flips every bit of `x`'s type: `~0u8` is `255`, and `~0` is `-1` (an `i32`).
- Floats, and `number`, which may be one, are refused: convert with `as` first, like
  `(x as u32) & 0xff`.

They bind as in Rust: tighter than comparisons and looser than `+` and `-`; among
themselves, shifts first, then `&`, then `^`, then `|`. In a loop's head a `|` ends the part
it's in, so write `(a | b)` there ([Loops](#loops)). In a `match` case's pattern, it means
[any of these](../type-annotations/), as in `1 | 3 => ...`.

## Conditionals

`if`/`else` is an expression, so it has a value:

```duckstruct
f describe(x) {
  if x > 0 {
    "positive"
  } else {
    "not positive"
  }
}

print(describe(5))
```

Without an `else`, an `if` is a statement: it runs its block or doesn't.

```duckstruct
f warn(level) {
  if level > 3 {
    print("too high")
  }
}

warn(5)
```

## Objects

Object literals are written with `{ key: value, ... }`, and fields are read
with `.`. A field named like the variable holding its value can be written just
once:

```duckstruct
let point = { x: 3, y: 4 }
print(point.x + point.y)

let x = 1
let y = 2
let shorthand = { x, y }
print(shorthand.x)
```

Braces make an object when the first thing inside is a field (`name:` or
`name,`); otherwise they're a block. So a one-field shorthand needs a comma,
`{ x, }`, and `{ x }` is a block giving `x`.

Empty braces, `{}`, are the empty object wherever a value goes: `let options = {}`,
`log({})`, `f() = {}`, a `match` case's value. Where only a block can go, they're an empty
block: the body of an `if`, `else` or loop, and of `f name() {}`.

```duckstruct
let empty = {}
print(empty)        // {}
for x in [1, 2] {}  // a loop with nothing to do
```

`...p`, before the other fields, gives an object all the fields of `p`, with those written
after it changed or added:

```duckstruct
let p = { x: 3, y: 4 }
print({ ...p, x: 9 })          // { x: 9, y: 4 }
print({ ...p, name: "p" })     // { name: "p", x: 3, y: 4 }

f moved(p) = { ...p, x: p.x + 1 }
print(moved(p))                    // { x: 4, y: 4 }
print(moved({ x: 1, size: 2 }))    // { size: 2, x: 2 }
```

- It comes first, and there's only one. Any expression can follow the `...`, and is worked out once.
- `p` can be an object or a struct. An object made from a struct is just an object. Numbers, arrays and
  [maps](../reference/maps/) have no fields to give.
- In a function, it gives every field of what the function is called with, also those that the parameter's
  type doesn't say: `f go(p: { x: number }) = { ...p, y: 1 }` keeps the `z` of `go({ x: 1, z: 2 })`.
- If `p` may be one of several things, they need the same fields. Otherwise find which it is first, with a
  `match` or [`is`](../type-annotations/#type-tests-and-narrowing).

To give an object a name and a fixed set of fields, declare a
[struct](../core-types/#structs). One can be made from another with
[some fields changed](../core-types/#changing-some-fields): `Point { ...p, x: 1 }`.

## Loops

`for x in xs body` runs `body` for each element of the array `xs` (or each entry of a
[map](../reference/maps/#going-through-one)):

```duckstruct
for item in ["a", "b", "c"] {
  print(item)
}
```

A loop is an expression too. Its value is an array of the body's values, one per
element, like `map` in other languages. A loop whose body gives nothing, like the
one above, gives nothing. Two optional parts make it a filter or a fold:

- `where condition` skips elements for which the condition is false, so they add
  nothing to the array.
- `|init| |acc|` starts an accumulator `acc` at `init`, and each iteration's body
  value becomes the new `acc`. Name a second one, `|acc, i|`, for the element's index.
  Since a `|` ends the parts of a loop's head, a [bitwise or](#bitwise-operators) in
  `xs`, the `where` condition or `init` goes in brackets: `|(a | b)|`.
  An accumulator of several parts can be taken apart there, as a `let` would:
  `|(0, 1)| |(sum, product)|`, or `|(sum, product), i|` with the index.
  The accumulator's names shadow the element's: in `for i in 0..n |0| |acc, i|`, `i`
  is the index (here the same number as the element).

```duckstruct
let xs = [1, 2, 3, 4, 5]
let squares = for x in xs x * x
let small_squares = for x in xs where x < 4 x * x
let total = for x in xs |0| |acc| acc + x
let small_total = for x in xs where x < 4 |0| |acc| acc + x
let doubled = for x in xs |[]| |acc| acc.push(x * 2)
let weighted = for x in xs |0| |acc, i| acc + x * i
let (evens, odds) = for x in xs |(0, 0)| |(e, o)| if x % 2 == 0 { (e + 1, o) } else { (e, o + 1) }

print(squares.length())         // 5
print(small_squares.length())   // 3
print(total)              // 15
print(small_total)        // 6
print(doubled.length())   // 5
print(weighted)           // 40
print("${evens} ${odds}")   // 2 3
```

With `||` in place of `|init|`, the fold starts from the first element (the first
`where` keeps) and runs its body for the rest. There may be no element to start
from, so the fold gives an `Option`: `Option::Some` of what it built, or
`Option::None`. What it builds has the elements' type; to build something else, give
a starting value.

```duckstruct
f largest(xs: [number]) = for x in xs || |best| if x > best { x } else { best }
f show(found) = match found {
  Option::Some { value } => "largest: " + value,
  Option::None => "no numbers",
}

print(show(largest([3, 8, 2])))   // largest: 8
print(show(largest([])))          // no numbers
```

### Ranges

`a..b` is an array of the numbers from `a` up to, but not including, `b`, and
`a..=b` includes `b`. It's how to loop a number of times, or over an array's indexes:

```duckstruct
let xs = ["a", "b", "c"]

for i in 0..xs.length() {
  print(i + ": " + xs[i])
}

let sum = for n in 1..=100 |0| |acc| acc + n
print(sum)              // 5050
print((0..5).length())  // 5
```

A range counts up by 1 from its start, so `5..1` is empty. It binds more loosely
than arithmetic: `0..n - 1` is `0..(n - 1)`. Since it's an array, it has the array
methods: `(1..20).find(f(x) = x * x > 50)`.

### Taking elements apart

In place of a name, a loop can take each element apart with the same patterns as a
[destructuring `let`](#destructuring). The names it binds can be used in `where` and in the body:

```duckstruct
let points = [{ x: 1, y: 2 }, { x: 3, y: 4 }, { x: -1, y: 9 }]
let total = for { x, y } in points where x > 0 |0| |acc| acc + x * y

for (name, count) in [("apples", 3), ("pears", 5)] {
  print(name + ": " + count)
}

print(total)   // 14
```

Every element has to fit the pattern, so it can't test values (`{ kind: "a" }`) or
types (`Option::Some { value }`). Use `where`, or a `match` in the body, for those.

### Leaving a loop early

A bare `break` ends the loop around it with its value so far: the array built so
far in a plain loop, or the accumulator in a fold. In a fold, `break value` ends it
with `value` instead. A plain loop's `break` can't give a value of its own, since the
loop gives an array: make it a fold for that. In a fold that starts from its first
element, the value is put in an `Option::Some`.

```duckstruct
f first_big(xs) = for x in xs |Option::None| |acc| if x > 10 { break Option::Some { value: x } } else { acc }
f capped(xs) = for x in xs |0| |acc| if acc + x > 15 { break } else { acc + x }
f show(found) = match found {
  Option::Some { value } => "first big: " + value,
  Option::None => "none",
}

print(show(first_big([3, 8, 12, 5, 20])))   // first big: 12
print(show(first_big([1, 2])))              // none
print(capped([3, 8, 12, 5, 20]))            // 11

let until_big = for x in [3, 8, 12, 5] { if x > 10 { break } else { x * 2 } }
print(until_big.length())                   // 2
```

A `break` ends the innermost loop it's in, so a nested loop gives its result to
the outer one. It can only be in a loop's body: not in its array, starting value
or `where` clause, and not in a function defined inside the loop, which could be
called after the loop has ended.

### Repeating until something holds

`while condition |init| |state| body` repeats without an array: the state starts
as `init`, and while `condition` holds, the body's value becomes the new state. The
loop's value is the state it ends with. The condition and the body read the state by
its name:

```duckstruct
let halved = while n > 1 |100| |n| n / 2
let squares = while xs.length() < 5 |[]| |xs| xs.push(xs.length() * xs.length())
let collatz = while s.n != 1 |{ n: 27, steps: 0 }| |s| {
  { n: if s.n % 2 == 0 { s.n / 2 } else { 3 * s.n + 1 }, steps: s.steps + 1 }
}

print(halved)              // 0.78125
print(squares.length())    // 5
print(collatz.steps)       // 111
```

A state of several parts can be taken apart where it's named, as in a `for` loop, for the
condition and the body: `while a < 100 |(1, 1)| |(a, b)| (b, a + b)`.

`break` ends it early, as in a `for` loop: `break value` gives `value`, and a bare
`break` the state so far.

A `while true` loop ends only at a `break`, so its value is what its `break`s give, which
needn't be the state's type: here the state is a number, and the loop's value a string.

```duckstruct
let found = while true |1| |n| { if n > 40 { break "passed 40 at " + n }; n * 3 }
print(found.length())   // 15
```

Without a state, `while condition body` runs the body for what it does, and gives
nothing. Since a name can't be given a new value, its condition is one that can
change by itself, like a function reading input, or it's `true` and the body ends the
loop with `break`.

A `for` loop over values known while compiling is worked out then. A `while` loop
never is, as it may never end: it always runs when the program does.

## Closing what you open: `with let`

`with let x = value { ... }` runs the block with `x`, and calls `x.close()` when the block
ends, however it ends: at its last line, at a [`?`](../errors/#passing-errors-on-with-) that
gives up, or at a `break`. The block's value is the value of the whole.

```duckstruct
struct Door { name: string }
trait Closes { f close(self); }
impl Closes for Door { f close(self) = print("closed the " + self.name) }

f open(name: string) = Door { name }

let letters = with let door = open("barn") {
  print("in the " + door.name)
  door.name.length()
}
print(letters)
// in the barn
// closed the barn
// 4
```

It works with anything that has a `close()` method that takes nothing, whichever trait it's
from. The standard library's connections, listeners, sockets and databases have one. If
`value` itself fails, there's nothing to close, and the block doesn't run.

```duckstruct nocheck
// Closed whether or not the server answers.
f ask(address: string, question: string) =
  with let conn = connect(address).await? {
    conn.write_text(question + "\n").await?
    conn.read_line().await?
  }
```

- `x` is only there in the block. If the block's value is `x` itself, what you get has been
  closed.
- With several, nest them: the inner one is closed first.
- `close()` can't be async, and any value it gives is ignored.
- `with` is still an ordinary name anywhere but right before `let`.

A program that stops where it is, at an index that's out of range, say, doesn't close
anything.

## Destructuring

A `let` can take an object, an array or a [tuple](../core-types/#tuples) apart.
`name: alias` binds a field to a different name, `_` skips an element, and patterns nest. In an array pattern,
`...name` binds the elements between the ones named before and after it, as an array;
a bare `...` skips them:

```duckstruct
let { x, y: height } = { x: 1, y: 2 }
let [first, _, third] = ["a", "b", "c"]
let { size: [w, h] } = { size: [640, 480] }
let [head, ...tail] = [1, 2, 3]   // tail is [2, 3]
let [start, ..., end] = [1, 2, 3]  // 1 and 3
let (count, (label, _)) = (2, ("ducks", true))

print(x + height)
print(first + third)
print(w * h)
print(label + ": " + count)   // ducks: 2
```

A tuple pattern names each element, so it has as many parts as the tuple has elements. A
[tuple struct](../core-types/#fields-without-names)'s has its name first: `let Meters(m) = height`.

A function's parameter can be a pattern too, in a named function, a lambda or a method. It can
have a type and a default, which are for the whole of it:

```duckstruct
f distance((x, y), { x: x2, y: y2 }) = (x2 - x) * (x2 - x) + (y2 - y) * (y2 - y)
f area({ w, h }: { w: number, h: number } = { w: 1, h: 1 }) = w * h

print(distance((0, 0), { x: 3, y: 4 }))   // 25
print(area())                             // 1
print([("a", 1), ("b", 2)].flat_map(f((name, n)) = [name + n]))   // ["a1", "b2"]
```

Such a parameter has no name of its own, so its argument can't be given by name. Its pattern has to fit every
argument, as a `let`'s does: test values in the body, with `match`.

## Guards

A function can check something first and give up early with a guard, instead of
nesting the rest of its body in an `if` or a `match`. `guard condition else { ... }`
goes on when the condition is true, and otherwise gives the `else` block's value as
the function's. `let pattern = value else { ... }` goes on when the value matches the
pattern, with the pattern's names bound for the rest of the body. It takes any pattern
a `match` case can:

```duckstruct
f describe(input) {
  let Result::Ok { value } = parse(input) else { "not a number" }
  guard value >= 0 else { "negative" }
  "the number " + value
}

f parse(input) = match input {
  "" => Result::Err { error: "empty" },
  _ => Result::Ok { value: input.length() },
}

print(describe(""))      // not a number
print(describe("abc"))   // the number 3
```

The function's value is either the `else` block's or its body's last value, so a
declared result type (`: string`) checks both. The `else` block can use `?` like the
rest of the function.

A guard can only be at the top of a function's body, where its `else` ends the
function. In a block inside it (an `if` branch, a `match` case), in a loop's body, or
among a program's statements, it's an error: use a `match` or an `if` there, or
[`where` and `break`](#leaving-a-loop-early) in a loop. A plain `let` can't have a
pattern that may not match; that's what `let ... else` is for.

A value ending in a block needs brackets before a guard's `else`, so the two `else`s
can't be confused: `let x = (if c { a } else { b }) else { ... }`.
