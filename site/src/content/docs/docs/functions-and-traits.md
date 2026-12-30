---
title: Functions and Traits
description: Functions, closures, duck constraints, methods and traits.
---

## Functions

Functions are introduced with `f`. The last expression in the body is the
result; a function whose body is a single expression can use `=`:

```duckstruct
f add(a, b) {
  a + b
}

f square(x) = x * x

print(add(2, square(3)))   // 11
```

Functions can call themselves:

```duckstruct
f fact(n) {
  if n <= 1 { 1 } else { n * fact(n - 1) }
}

print(fact(10))   // 3628800
```

A function's body can call any function defined in the same block, before or after it,
whether it's written `f name(...)` or `let name = f(...) ...`. So functions can call each
other:

```duckstruct
f is_even(n) { if n == 0 { true } else { is_odd(n - 1) } }
f is_odd(n) { if n == 0 { false } else { is_even(n - 1) } }

print(is_even(10))   // true
```

Code outside function bodies still runs in order: calling `is_even` above its
definition is an error.

### Optional parameters

A parameter can have a default, after `=`. A call that leaves it out gets the default:

```duckstruct
f connect(host: string, port: number = 80, retries: number = 3) = "${host}:${port} (${retries})"

print(connect("pond"))         // pond:80 (3)
print(connect("pond", 8080))   // pond:8080 (3)
```

- A default is any expression of the parameter's type, checked where it's written. It can
  use whatever is around the function, but not the function's other parameters, and it
  can't `await`.
- It's worked out at each call that leaves the argument out, after the arguments the call
  gives.
- Only functions defined with a name can have them, and [trait methods](#traits).

### Named arguments

An argument can say which parameter it's for, with `name=value`. Named arguments can be in
any order, and come after the ones without a name:

```duckstruct
f connect(host: string, port: number = 80, retries: number = 3) = "${host}:${port} (${retries})"
f area(width, height) = width * height

print(connect("pond", retries=5))   // pond:80 (5)
print(area(height=2, width=10))     // 20
```

The arguments are worked out in the order they're written.

Names and defaults are for calling a function by its own name, or a trait's method. A
function held by another name, such as a parameter or `let g = connect`, is given all its
arguments in order, and so are built-in functions like `print`.

## Functions as values and closures

`f(params) = body` (or `f(params) { body }`) without a name is a function
value. Functions can be passed to and returned from other functions, and a
function value remembers the variables it uses from where it was created:

```duckstruct
f apply(g, x) { g(x) }
f make_adder(n) { f(x) = x + n }
f twice(g) { f(x) = g(g(x)) }

let add5 = make_adder(5)
print(add5(10))                       // 15
print(apply(f(y) = y * 3, 4))         // 12
print(twice(f(y) = y + 1)(10))        // 12
```

Named functions are values too: `apply(fact, 5)` passes `fact`. A function value can
come from anywhere a value can, and be called there: `handlers[0](req)`, or the
result of a `match` or a fold.

## Duck constraints

When a function uses fields or methods on a parameter, Duckstruct works out what
that parameter must provide, and checks every call against it:

```duckstruct
f slope(coords) {
  coords.x / coords.y
}

print(slope({ x: 10, y: 2 }))
print(slope({ x: 9, y: 3, label: "steep" }))
```

Passing something that doesn't have them stops the compile, at the call:

```text
error[type::argument]: `slope`'s `coords` parameter needs `.y`
 --> main.ds:5:13
  |
5 | print(slope({ x: 10 }))
  |             ^^^^^^^^^ the argument is missing `.y`

error: could not compile `main.ds` due to 1 error
```

Any value with `x` and `y` will do, including a [struct](../core-types/#structs)
instance. This is structural typing: it is about what a value has, not what it is
called. Passing a value without `x` or `y` is a compile error that names the
missing field.

[Duck constraints](../concepts/duck-constraints/) explains how the requirements are
gathered, how they pass through other functions, and where they stop.

## Methods

A field can hold a function, and calling it looks like a method call. Duck
constraints cover methods too:

```duckstruct
f speak(animal) { animal.sound() }

let dog = { sound: f() = "woof" }
let cat = { sound: f() = "meow", lives: 9 }

print(speak(dog))
print(speak(cat))
```

A struct's field can be declared with a function type, and the call is checked
against it: its arguments must fit, and its result has the declared type.

```duckstruct
struct Button { label: string, on_press: f(string): string }

let save = Button { label: "Save", on_press: f(who: string) = "saved by " + who }
print(save.on_press("Ada"))          // saved by Ada
print(save.on_press("Ada").length()) // 11
```

## Traits

A trait is a set of methods that types can implement. Implement one with
`impl TraitName for TypeName { ... }`, for a struct or a primitive type
(`number`, `string`, `boolean`). The method's first parameter is the value it's
called on. When the value's type is known, the call goes straight to that type's
implementation.

```duckstruct
trait Area {
  f area(shape)
}

struct Rect {
  w: number,
  h: number,
}

impl Area for Rect {
  f area(shape) { shape.w * shape.h }
}

impl Area for number {
  f area(side) { side * side }
}

let r = Rect { w: 3, h: 4 }
print(r.area())   // 12
let side = 5
print(side.area())   // 25
```

A trait's method signatures can carry [type annotations](../type-annotations/),
which every implementation then follows:

```duckstruct
trait Scale {
  f scale(shape, factor: number): number
}

struct Square {
  side: number,
}

impl Scale for Square {
  f scale(shape, factor) { shape.side * factor }
}

print(Square { side: 2 }.scale(10))   // 20
```

They can also give parameters [defaults](#optional-parameters). Defaults and the names used
for [named arguments](#named-arguments) are the trait's, whatever an implementation calls
its parameters:

```duckstruct
trait Greet {
  f greet(self, name: string, greeting: string = "hello"): string
}

struct Duck { mark: string }

impl Greet for Duck {
  f greet(self, who, word) = word + " " + who + self.mark
}

let duck = Duck { mark: "!" }
print(duck.greet("goose"))                   // hello goose!
print(duck.greet("goose", greeting="bye"))   // bye goose!
```

### Traits as types

A trait name can be used as a type: a parameter typed `Area` accepts any value
whose type implements `Area`, and only the trait's methods can be called on it.
One function then works for every implementation:

```duckstruct
trait Area {
  f area(shape): number
}

struct Square {
  side: number,
}

impl Area for Square {
  f area(s) { s.side * s.side }
}

impl Area for number {
  f area(n) { n * n }
}

f describe(shape: Area) { print(shape.area()) }

describe(Square { side: 3 })   // 9
describe(4)                        // 16
```

Each call runs the implementation for the value it's given. A parameter without an
annotation works the same way, as long as everything passed to it has the method.
Struct and primitive values need an `impl` to count as the trait; objects are
duck-typed, so an object with the trait's methods works too.

Traits can be shared between files with `pub trait` and imported like other
items. A trait's methods can be called in a file that imports the trait (or defines
it); see [Traits and their methods](../modules-and-imports/#traits-and-their-methods).

## Operators on your own types

`+`, `<` and the others work on a struct or an enum that implements their trait. Each is a
trait [every program has](../reference/prelude/#operators), with one method:

```duckstruct
struct Money { cents: i64 }

impl Add for Money {
  f add(self, other: Money) = Money { cents: self.cents + other.cents }
}

impl Mul for Money {
  f mul(self, by: i64) = Money { cents: self.cents * by }
}

impl Compare for Money {
  f compare(self, other: Money) =
    if self.cents < other.cents { -1 } else if self.cents > other.cents { 1 } else { 0 }
}

let price = Money { cents: 1050 }
print(price * 2 + price)   // Money { cents: 3150 }
print(price < price * 2)   // true
```

| Trait | Method | Operators |
|---|---|---|
| `Add` | `add(self, other)` | `a + b` |
| `Sub` | `sub(self, other)` | `a - b` |
| `Mul` | `mul(self, other)` | `a * b` |
| `Div` | `div(self, other)` | `a / b` |
| `Rem` | `rem(self, other)` | `a % b` |
| `Neg` | `neg(self)` | `-a` |
| `Compare` | `compare(self, other): i32` | `a < b`, `a <= b`, `a > b`, `a >= b` |

- **The left side's type decides.** `price * 2` is `Mul` for `Money`. `2 * price` doesn't compile, since a
  number's `*` takes two numbers.
- **The right side and the result can be of any type.** `mul` above takes an `i64`, and gives a `Money`.
- **`compare` returns** a number below 0 when `self` comes before `other`, 0 when neither does, and a
  number above 0 when it comes after.
- **`==` and `!=` need no trait.** They compare what two values hold, for every type, and that can't be changed.
- **Built-in types keep their own operators.** `impl Add for number` doesn't compile.

A function can ask for any type with an operator, and takes the built-in ones that have it too:

```duckstruct
f least<T: Compare>(x: T, y: T): T = if y < x { y } else { x }

print(least(3, 2))       // 2
print(least("b", "a"))   // a
```

## A type's own methods and functions

`impl Type { ... }`, without a trait, gives a type methods and functions of its own. A
function there whose first parameter is `self` is a **method**, called on a value as
`value.name(...)`. Any other is a **type function**, called through the type as
`Type::name(...)`: a way to make one, or to read one from something else.

```duckstruct
struct Point { x: number, y: number }

impl Point {
  f origin() = Point { x: 0, y: 0 }
  f shift(self, dx: number, dy: number = 0) = Point { x: self.x + dx, y: self.y + dy }
  f sum(self) = self.x + self.y
}

enum Shape { Circle { r: number }, Square { side: number } }

impl Shape {
  f unit() = Shape::Square { side: 1 }
  f area(self) = match self {
    Shape::Circle { r } => r * r * 3,
    Shape::Square { side } => side * side,
  }
}

impl string {
  f joined(parts: [string]) = parts.join("-")
  f shout(self) = self.to_uppercase() + "!"
}

let p = Point::origin().shift(3, dy=4)
print(p)                            // Point { x: 3, y: 4 }
print(p.sum())                      // 7
print(Shape::unit().area())         // 1
print(string::joined(["a", "b"]))   // a-b
print("hey".shout())                // HEY!
```

- **The type** is a struct or an enum, or a built-in type: `string`, `bytes`, `boolean`,
  `array`, or a number type. A method on numbers is every number's, so it goes in
  `impl number { ... }`; a type function can be one number type's (`impl f64 { ... }`).
- **They're functions like any other:** with defaults, named arguments and type
  annotations, calling each other. A type function can be used as a value
  (`let make = Point::origin`).
- **`self` needs no annotation:** it's a value of the type. What a method does with it is
  checked where the method is written. On a type with type parameters, such as `Box<T>`, it's
  checked when the method is called.
- **They go where the type goes.** A module's `pub struct Point` brings its methods to
  every file that has a `Point`, with no trait to import, and `Point::origin` to a file
  that does `use shapes::{ Point }` (`shapes::Point::origin` after `use shapes`). A type
  that isn't `pub` keeps its type functions in its module.
- **A type's own method comes first.** When a trait in scope has a method of the same
  name for the type, `value.name()` calls the type's own.
- **More than one `impl Type`** may add to a type, as long as no two methods or functions
  have one name. `decode`, `encode`, `from_json`, `to_json`, `from_row`, `to_table` and
  `from_table` are every struct's and enum's already (see [json](../reference/json/),
  [sqlite](../reference/sqlite/) and [dataframe](../reference/dataframe/)), so none can have
  one of those names.

A trait is still the way to give several types one method, so that a function can take
[any of them](#traits-as-types).

The prelude has some type functions: [`Set::of(xs)` and `Set::empty()`](../reference/sets/).

## Generic functions

A function without annotations already works on any types, checked separately at each
call. Type parameters let an annotated function say how its types relate, and a bound
lets it use a trait's methods:

```duckstruct
struct Pair<A, B> { first: A, second: B }
trait Describe { f describe(self): string }
impl Describe for number { f describe(self) = "the number " + self }

f swap<A, B>(p: Pair<A, B>): Pair<B, A> = Pair { first: p.second, second: p.first }
f same<T>(a: T, b: T) = [a, b]
f show<T: Describe>(x: T) = x.describe()

print(swap(Pair { first: 1, second: "a" }).first)   // a
print(same(1, 2).length())                          // 2
print(show(3))                                      // the number 3
```

Each type parameter stands for one type at a call: `same(1, "x")` is an error, since
`T` can't be both `number` and `string`. Two variants of one enum are one type, the enum:
`same(Option::None, Option::Some(1))` is fine. A declared result like `Pair<B, A>` is checked
at each call, with the parameters' types in place.

In the function's body, a type parameter is the type the call gives it, so what's made there
can be declared with it:

```duckstruct
use task::{ channel }

f passed_on<T>(x: T): Task<Option<T>> = {
  let line: Channel<T> = channel()
  line.send(x)
  line.recv().await
}
print(passed_on("quack").await)   // Option::Some("quack")
```

A function that calls itself has to end up at types it has been called with before.
`f nest(x, n: i32) = if n == 0 { x } else { nest([x], n - 1) }` doesn't: it's compiled for
each type it's given, and each is an array of the one before, so calling it is an error.

What it returns has to end up at one type too. Nesting is fine, but not where how deep it goes is up to the
program when it runs, as each depth is another type:

```duckstruct fails
f nest(n: i32) = if n > 0 { [nest(n - 1)] } else { [] }
```

An enum that holds itself is one type, however deep it goes:

```duckstruct
enum Nest { End, More { of: Nest } }
f nest(n: i32) = if n > 0 { Nest::More { of: nest(n - 1) } } else { Nest::End }
print(nest(2))   // Nest::More { of: Nest::More { of: Nest::End } }
```

A `?` or an `await` in a function wraps what it returns, in a `Result` or a task. So such a function that ends
with a call of itself ends with `nest(n - 1)?`, and says what it returns, or with `nest(n - 1).await`.

In a union such as `T | [T]` or `T | Task<T>`, `T` is worked out from whichever member the
argument is: both `3` and `[3]` make it `number`.
