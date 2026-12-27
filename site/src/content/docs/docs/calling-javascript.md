---
title: Calling JavaScript
description: Declare what JavaScript has in an extern "js" block, use a package from npm or a file of your own, and what each type is on the other side.
---

A program compiled to JavaScript can use what JavaScript has: what's a global in the page, and what a
package exports. An `extern "js"` block says what's there. What browsers themselves have is
[declared already](../reference/browser/), so this is for the rest.

```duckstruct
extern "js" {
  type NumberFormat = "Intl.NumberFormat" {
    f new(locale: string): NumberFormat
    f format(self, n: f64): string
  }
}

print(NumberFormat::new("en").format(1234567.5))   // 1,234,567.5
```

The compiler takes a block at its word: it can't look at the JavaScript. A name that isn't there is
`undefined` when the program runs, and a type that's wrong is wrong from then on.

## Packages

`from` says which package a block is of:

```duckstruct nocheck
extern "js" from "canvas-confetti" {
  f confetti(options?: ConfettiOptions): Option<Task<_>> = "default"
  type ConfettiOptions = {
    particle_count?: i32 = "particleCount"
    spread?: f64
  }
}

let _ = confetti({ particle_count: 100, spread: 70.0 })
```

What it declares is what the package exports, and `"default"` is its default export. The program imports
the package as it starts.

`[packages]` in `duckstruct.toml` says where each package is, so only a file in a project can name one. There are
three ways:

```toml
[packages]
canvas-confetti = { url = "https://esm.sh/canvas-confetti@1" }
pond = { file = "js/pond.js" }
three = { name = "three" }
```

| Key | Where it is |
| --- | --- |
| `url` | An address, which the page loads it from. One that starts with `/`, `./` or `../` is the site's own |
| `file` | A file of the project's, copied beside the output, to `packages/` |
| `name` | Wherever the page's [import map](https://developer.mozilla.org/docs/Web/HTML/Element/script/type/importmap), or the bundler that the output goes through, says |

A package is a JavaScript module: a file with `export` in it. A `file` is copied alone, so one that imports others
has to be bundled first.

A [dependency](../modules-and-imports/#dependencies) says where its own packages are, and a program that uses it has
them too. Two that put the same package in different places are an error, as there'd be two of each of its classes.

Wrap a package in a module, so the rest of the program imports it like any other: put `pub` before
`extern`, and `use` what's in the block.

## What a block can declare

```duckstruct nocheck
pub extern "js" from "pond" {
  let depth: i32                                       // a value
  f quack_all(pond: Pond, each: f(string)) = "quackAll"  // a function
  type Pond {                                          // a class
    f new(size: i32): Pond                             // new Pond(size)
    f of_ducks(count: i32): Pond = "ofDucks"           // Pond.ofDucks(count)
    size: i32                                          // can be read and set
    let how_many: i32 = "howMany"                      // can be read
    f add(self, names: ...string): Pond                // a method
    f later(self): Task<Result<i32, BrowserError>>     // one that gives a promise
  }
  type Bird = { name: string; legs?: i32 }             // an object with these
  type Size = "small" | "large"                        // one of these strings
}
```

- **A name in quotes** after a declaration is JavaScript's own, where that's another name.
- **`type Name: Parent`** has all that `Parent` has, as a class that extends it.
- **`name?`** can be left out, and `...string`, last, is any number of them.
- **Declaring a function twice**, with other parameters, is two ways to call it.
- **`type Name = "Its.Name" { ... }`** is a class that's in something else, or has another name there.
- **`let ::name: Type`** is a value on the class itself.

A value of a class is used as [any of the browser's](../reference/browser/#notes) is: set a property with `=`, find
which one it is with `is` or `match`, and compare two with `==` for whether they're the same one.

## Types

| Here | In JavaScript |
| --- | --- |
| `string`, `boolean` | The same |
| `i32`, `u32`, `f64` and other numbers | `number`; `i64` is a `bigint` |
| `[T]`, `(A, B)` | An array |
| `Option<T>` | A `T`, or `null` or `undefined` |
| `Map<string, T>` | An object with names of its own |
| `f(A): B` | A function |
| `Task<Result<T, BrowserError>>` | A promise |
| `_`, for nothing given back | `undefined` |

- **A function that throws** stops the code that's running, as an index out of range does.
  [`attempt`](../reference/browser/#attempt) gives the error instead.
- **A function you give** is called with what its type says. Without a type for a parameter, it's the block's.

For any value at all, and for bytes and typed arrays, declare a type with what it crosses as. A typed array's has the
name of JavaScript's class for it:

```duckstruct nocheck
extern "js" {
  type Anything = _
  type Float32Array = [f32]
  type ArrayBuffer = bytes
}
```

## See also

- [`browser`](../reference/browser/): what a page has.
- [Workers](../reference/browser/#workers): programs that run beside a page's.
- [`duckstruct.toml`](../cli/#duckstructtoml)
- [Calling C](../calling-c/): the same, for native programs.
