---
title: Duck constraints
description: How Duckstruct works out what a function needs from each parameter by reading its body, and checks every call against that before the program runs.
---

A Duckstruct function doesn't say what types its parameters are. The compiler reads the
body, works out what each parameter has to provide, and checks every call against that.
What a function needs from a parameter is its *duck constraint*: the value only has to
have what the body uses. Nothing is written down, and nothing is left to find out when the
program runs.

## What a function asks for

```duckstruct
f total(order) = order.price * order.qty

struct Line { price: number, qty: number, sku: string }

print(total({ price: 2, qty: 3 }))                   // 6
print(total({ price: 2.5, qty: 4, note: "rush" }))   // 10
print(total(Line { price: 1, qty: 7, sku: "D-1" }))  // 7
```

`total` reads `price` and `qty`, so `order` must have both. That is all it asks. An object
with more fields fits, and so does a struct instance, since the check is about what a
value has and not what it's called. Hovering over `order` in an editor shows what was
gathered: `order: { price: _, qty: _ }`, two fields of any type.

## Two checks at each call

The compiler checks a function's body twice over. Once where it's defined, knowing nothing
about the parameters, to gather what they need. Then again for each call, with the types
of that call's arguments in place. Different uses of a parameter are caught by different
checks:

| Use in the body | What happens |
| --- | --- |
| Reading a field: `order.price` | Recorded. The argument must have the field. |
| Calling a method: `animal.sound()` | Recorded, with how many arguments it's given. |
| Passing it to another function | That function's needs are recorded too (see below). |
| An operator, calling it, indexing it: `x * 2`, `g(x)`, `xs[0]` | Not recorded. Checked when the body is checked with the argument's type. |

A recorded need that isn't met is reported at the call, under the argument:

```duckstruct fails
f total(order) = order.price * order.qty

print(total({ price: 2 }))
```

```text
error[type::argument]: `total`'s `order` parameter needs `.qty`
 --> main.ds:3:13
  |
3 | print(total({ price: 2 }))
  |             ^^^^^^^^^^^^ the argument is missing `.qty`

error: could not compile `main.ds` due to 1 error
```

Anything else is found by the second check, and reported where it goes wrong inside the
function. Calling `total({ price: "two", qty: 3 })` passes the first check, as both fields
are there, and then:

```text
error[type::operand]: cannot multiply a `string` by a `number`
 --> main.ds:1:18
  |
1 | f total(order) = order.price * order.qty
  |                  ^^^^^^^^^^^^^^^^^^^^^^^ `*` needs two numbers

error: could not compile `main.ds` due to 1 error
```

Either way the program doesn't compile. The difference is where the error points. When the
function is in another module, the error is shown at your call, with the line inside the
function below it.

## Through other functions

A parameter handed to another function takes on what that function needs:

```duckstruct fails
f total(order) = order.price * order.qty
f with_tax(order) = total(order) * (1 + order.tax)

print(with_tax({ price: 2, tax: 0.2 }))
```

```text
error[type::argument]: `with_tax`'s `order` parameter needs `.qty`
 --> main.ds:4:16
  |
4 | print(with_tax({ price: 2, tax: 0.2 }))
  |                ^^^^^^^^^^^^^^^^^^^^^^ the argument is missing `.qty`

error: could not compile `main.ds` due to 1 error
```

`with_tax` never reads `qty` itself, but the error is at the call you wrote, not somewhere
inside `total`. This goes through any number of calls. A function passed as a value keeps
its needs as well: with `f apply(g, x) = g(x)` and `f name_of(item) = item.name`, the call
`apply(name_of, { title: "pond" })` is an error at the `x` in `g(x)`, saying that
`name_of`'s `item` parameter needs `.name`.

## Structs, traits and annotations

Duck constraints are the default. The other tools are for when you want to say more:

- **A method need is met by a field or by an `impl`.** `f speak(animal) = animal.sound()`
  takes an object with a `sound` function, and any struct or primitive whose type has a
  `sound` method from a [trait](../../functions-and-traits/#traits) in scope. A string
  with no such method is refused: ``the argument is a `string` ``.
- **An annotation checks at the call what would otherwise be found in the body.** With
  `f total(order: { price: number, qty: number })`, the string price above is reported
  under the argument, as ``expected `number`, found `string` ``. Inside the function, a
  field the annotation doesn't list is an error. See
  [type annotations](../../type-annotations/).
- **A struct annotation asks for that struct by name.** `order: Line` refuses an object
  with the same fields. Use it when the name carries meaning the fields don't.
- **A trait annotation** (`shape: Area`) takes only types that implement the trait, and
  allows only the trait's methods on it.

## What this is and isn't

In a dynamically typed language, duck typing means a missing field is found when the line
that reads it runs, if it ever does. Here the same mistake stops the compile, whether or
not that line would run.

In a language with structural interfaces, someone writes the interface and keeps it in
step with the code. Here the body is the interface. Add a field read to a function and
every call that lacks the field is an error the next time you compile.

## In the compiled code

A native program has one compiled copy of a function for each combination of argument
types it's called with (see [how programs are compiled](../how-programs-are-compiled/)).
Within one copy, the parameter's layout is known, so a field read is a read at a fixed
position, with no lookup by name. From the compiler's tests, `corner` called with two
objects whose `x` is a different number type:

```duckstruct
f corner(p: { x: number, y: number }) { p.x + p.y }
```

```text
fn f_corner__o1de445cfcb(v0 (p): object#0) -> number {
bb0:
  v1: number = field v0.0
  v2: number = field v0.1
  v3: number = add v1 v2
  ret v3
}

fn f_corner__o395fcd9fd6(v0 (p): object#2) -> number {
bb0:
  v1: i32 = field v0.0
  v2: number = field v0.1
  v3: number = convert v1
  v4: number = add v3 v2
  ret v4
}
```

An object's fields are laid out sorted by name, so `{ x, y }` and `{ y, x }` share a copy.
In JavaScript output a field read is a plain property read.

## Where it stops

**Every branch counts.** Needs are gathered from the whole body, whichever way a call
would go:

```duckstruct fails
f label(item, verbose) {
  if verbose { item.name + ": " + item.detail } else { item.name }
}

print(label({ name: "duck" }, false))
```

This is refused, as `item` needs `.detail`, though this call never reads it.

**Recursion over objects of different shapes doesn't work**, for the same reason. In
`f depth(node) { if node.leaf { 0 } else { 1 + depth(node.child) } }`, a leaf written
`{ leaf: true }` is refused for having no `.child`. Use an [enum](../../core-types/#enums)
and `match`, where each variant has its own fields.

**A value that may be one of several structs doesn't meet a field or method need**, even
when each of them has it. Passing an `Order | Rush` to `total` is refused with
`` `order` is an `Order | Rush` ``. `match` on it in the function, or give both structs a
trait and annotate the parameter with it
(see [unions and narrowing](../unions-and-narrowing/)).

**Values from outside the program have no fields to check.** `json::parse` gives a
[`Json`](../../reference/json/#json), which is refused where `.city` is needed. Decode
into a struct first; the fields are then declared, and a bad input is an `Err` when the
program runs, not a missing field later:

```duckstruct
struct User { name: string, city: string }

f greeting(user) = "hello " + user.name + " of " + user.city

match User::decode("{\"name\": \"Ada\", \"city\": \"Pond\"}") {
  Result::Ok { value } => print(greeting(value)),
  Result::Err { error } => print(error),
}
```

**A function that's never called** has its body checked once, with nothing known about
its parameters. What it needs from them is only tested when something calls it.
