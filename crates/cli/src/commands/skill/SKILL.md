---
name: duckstruct
description: Write, run, test and debug programs in Duckstruct, the language of `.ds` files and `duckstruct.toml` projects built with the `ds` command. Use when reading or changing Duckstruct code, starting a project, or fixing a `ds` compile error.
---

# Duckstruct

A statically typed language with inference and duck (structural) typing, which compiles to
JavaScript or, through LLVM, to native programs. It looks a little like Rust and JavaScript
but is neither: go by this page and the docs rather than by habit.

## Docs

The official docs are at <https://josephharrisonlim.com/duckstruct/>. Read the page for what
you're about to use before guessing at syntax or a standard library name.

| Topic | Page |
|---|---|
| Install and first project | <https://josephharrisonlim.com/duckstruct/guide/quickstart/> |
| Syntax, operators, loops, guards, `with let` | <https://josephharrisonlim.com/duckstruct/docs/syntax/> |
| Numbers, strings, arrays, maps, tuples, structs, enums | <https://josephharrisonlim.com/duckstruct/docs/core-types/> |
| Functions, closures, traits, `impl` | <https://josephharrisonlim.com/duckstruct/docs/functions-and-traits/> |
| Type annotations, unions, `match` | <https://josephharrisonlim.com/duckstruct/docs/type-annotations/> |
| `Result`, `Option`, `?` | <https://josephharrisonlim.com/duckstruct/docs/errors/> |
| `use`, `pub`, dependencies | <https://josephharrisonlim.com/duckstruct/docs/modules-and-imports/> |
| Tasks and `await` | <https://josephharrisonlim.com/duckstruct/docs/async/> |
| Tests | <https://josephharrisonlim.com/duckstruct/docs/testing/> |
| Benchmarks | <https://josephharrisonlim.com/duckstruct/docs/benchmarking/> |
| `ds` commands and `duckstruct.toml` | <https://josephharrisonlim.com/duckstruct/docs/cli/> |

Each standard library type and module has a reference page at
`https://josephharrisonlim.com/duckstruct/docs/reference/<name>/`: `prelude`, `strings`,
`arrays`, `maps`, `sets`, `bytes`, `file`, `path`, `os`, `http`, `net`, `websocket`, `json`,
`csv`, `toml`, `yaml`, `time`, `task`, `thread`, `math`, `random`, `regex`, `log`, `flags`,
`crypto`, `sqlite`, `browser`, `bench`, `testing` (on the Tests page) and more.

## Commands

| Command | Does |
|---|---|
| `ds init [folder]` | Makes a project: `duckstruct.toml` and `src/main.ds` |
| `ds run [path]` | Compiles and runs a project or a `.ds` file; program arguments go after `--` |
| `ds test [path]` | Runs the `test` blocks |
| `ds bench [path]` | Times the `bench` blocks, in optimized native programs (a `ds` built with LLVM). To compare: `--save before`, then `--against before` |
| `ds compile [path]` | Builds into `output/` |
| `ds fmt [paths]` | Formats in place; `--check` only reports |
| `ds add <name>` | Adds a dependency (`--path` or `--git`) |

After changing code, run `ds fmt`, then `ds test` or `ds run`. Compile errors point at the
line and usually say how to fix it.

A project is built to JavaScript unless `duckstruct.toml` says otherwise. `file`, `net`,
`http`, `os`, `sqlite`, `hid` and `usb` need a native build (a `ds` built with LLVM):

```toml
entrypoint = "src/main.ds"

[target]
backend = "llvm"
link = true
```

## What differs from other languages

- No assignment, `mut`, `var`, `+=` or `return`. Values never change: methods such as `push`
  and `set` return a new value. Build things up with a loop's accumulator or `while`.
- Functions are `f name(a) { ... }` or `f name(a) = expr`. The last expression is the result.
- `if`, `match`, blocks and loops are expressions. `for` gives an array of its body's values.
- No ternary: use `if` and `else`, which give a value.
- Statements go on their own lines; `;` is only needed to put two on one line.
- Number types don't mix (`i32` with `f64`): convert with `as`. `42` is an `i32`, `0.5` an `f64`.
- Errors are values (`Result`, `Option`), passed on with `?`. There are no exceptions or `null`.
- There is no `async` keyword: a function that uses `.await` returns a `Task`.

## Cheatsheet

```duckstruct
// Bindings, strings and collections
let name = "Ada"
let greeting = "hello ${name}"
let xs = [1, 2, 3]
let ages: Map<string, number> = ["ana": 31]   // `[:]` is an empty map
let pair = (3, "three")                        // pair.0, pair.1
let point = { x: 3, y: 4 }                     // an object
let moved = { ...point, x: 9 }
let [head, ...tail] = xs
print(xs.push(4).length())                     // 4; `xs` is unchanged
print(ages.get_or("bo", 0))                    // 0
print(greeting.split(" "))                     // ["hello", "Ada"]

// Functions, defaults, named arguments, closures
f price(amount, tax = 2, tip = 0) = amount + tax + tip
print(price(10, tip=3))                        // 15
let double = f(x) = x * 2
print(double(21))                              // 42

// Loops
let squares = for x in xs x * x                // [1, 4, 9]
let big = for x in xs where x > 1 x            // [2, 3]
let total = for x in xs |0| |sum| sum + x      // a fold: 6
for i in 0..3 { print(i) }                     // `0..=3` includes 3
let halved = while n > 1 |100| |n| n / 2       // state goes in `|init| |name|`

// Structs, enums, match
struct Rect { w: number, h: number = 1 }
enum Shape { Circle { r: number }, Square(number), Empty }

f area(s: Shape) = match s {
  Shape::Circle { r } => 3 * r * r,
  Shape::Square(side) => side * side,
  Shape::Empty => 0,
}

// Traits, and a type's own methods
trait Describe { f describe(self): string }
impl Describe for Rect { f describe(self) = "${self.w} by ${self.h}" }
impl Rect { f area(self) = self.w * self.h }

print(area(Shape::Square(3)))                  // 9
print(Rect { w: 2 }.describe())                // 2 by 1

// Duck typing: anything with `.x` and `.y` will do
f sum_xy(p) = p.x + p.y
print(sum_xy(point))                           // 7

// Errors
f half(n: i32): Result<i32, string> =
  if n % 2 == 0 { Result::Ok(n / 2) } else { Result::Err("odd") }

f quarter(n: i32) = half(half(n)?)?        // `?` in a function makes it give a `Result`

f show(n: i32) {
  let Result::Ok(q) = quarter(n) else { "no" }
  "yes: ${q}"
}
print(show(8))                                 // yes: 2

test "halves" {
  assert(half(4)? == 2)
}
```

Unions and narrowing:

```duckstruct
f label(v: number | string) = if v is number { v + 1 } else { v + "!" }

f kind(v: number | string) = match v {
  0 => "zero",
  number n where n < 0 => "negative",
  number => "number",
  string s => s,
}

f total(xs: [number]) = match xs {
  [] => 0,
  [first, ...rest] => first + total(rest),
}

print(label(1))         // 2
print(kind(-5))         // negative
print(total([5, 6]))    // 11
```

Benchmarks, which `ds bench` times:

```duckstruct
use bench::{ hidden, case, group }

// `hidden` keeps the compiler from working out the answer ahead of time: put it around inputs.
bench "sort five" { hidden([5, 3, 1, 4, 2]).sort() }

// With something made first, which isn't timed.
bench group("sort", f() {
  let xs = for i in 0..1000 { i * 7919 % 1000 }
  case("a thousand", f() = xs.sort())
})
```

Modules and async:

```duckstruct
use math
use time::{ sleep }

f later(value: string, ms: number) = {
  sleep(ms).await
  value
}

let [a, b] = [later("a", 10), later("b", 5)].await   // both at once
print(a + b)
print(math::pi)
```

```duckstruct nocheck
// Your own files: `lib/shapes.ds` at the project root, items marked `pub`
use root::lib::shapes::{ Shape, ring }
```
