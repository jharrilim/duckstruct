---
title: Testing
description: Writing tests beside your code, running them, and making testing libraries.
---

A test is a name and a block, at the top level of any file:

```duckstruct
f half(n: number) = n / 2

test "halves a number" {
  assert(half(4) == 2)
  assert(half(3) == 1.5)
}
```

`ds test` runs the tests of every file in the project:

```text
src/math.ds
  ok  halves a number

1 passed (0.1 s)
```

Tests go beside the code they test, where they can use all of it, not only what's `pub`.
They aren't part of the program: `ds compile` and `ds run` leave them out.

To time code rather than check it, see [Benchmarking](../benchmarking/).

## `assert`

`assert(condition)` does nothing when the condition is true. Otherwise the test fails, saying
what was compared and where:

```text
  FAIL  halves a number
        assertion failed: half(3) == 1
          left:  1.5
          right: 1
          at src/math.ds:5:3
```

Both sides are shown for `==`, `!=`, `<`, `<=`, `>` and `>=`, and each is worked out once. A second
argument says more: `assert(n > 0, "${n} isn't positive")`.

It's not only for tests. Anywhere else, a failed `assert` stops the program.

## What a test can do

A test's block is the body of a function, so it can wait for a task with `await`, and use
`?`, which fails the test with the error's message:

```duckstruct
use time::{ sleep }

struct Duck { name: string }

test "reads a duck" {
  let duck = Duck::decode("{\"name\": \"Dot\"}")?
  sleep(10).await
  assert(duck.name == "Dot")
}
```

Tests run one at a time, in the order they're written. One that fails doesn't stop the
others, and neither does one that stops the program, as an index out of range does. What
a test prints is shown only if it fails.

The file's own `let`s are there for its tests, but its other top-level statements don't run,
so testing `main.ds` doesn't start its server. The modules it uses run as they always do.

## Running some of them

```bash
ds test                        # every file in the project
ds test src/math.ds            # one file's, or a directory's
ds test --only "halves"        # those with this in their names
ds test --timeout 5            # a test has 60 seconds, unless you say
ds test --target js            # built for JavaScript, whatever the project is for
ds test --release              # optimized, as `ds compile` builds the program
ds test --release --incremental  # the same, and quicker to build again after an edit
ds test --debug                # with debug info, to run a test in a debugger (see the CLI page)
```

It exits with status 1 if a test failed or a file didn't compile. JavaScript is run by
[Node](https://nodejs.org).

## Testing libraries

The `testing` module has what tests are made with, so that you can write the kind of testing
library you like. `test` before a call adds whatever tests the call does:

```duckstruct
use testing::{ case, group, after }

f half(n: number) = n / 2

test group("half", f() {
  let four = 4
  print("made once, before the group's tests")
  after(f() { print("run once, after them") })

  case("halves", f() { assert(half(four) == 2) })
  for n in [10, 20] { case("halves ${n}", f() { assert(half(n) * 2 == n) }) }
})
```

| Function | What it does |
| --- | --- |
| `case(name, body)` | adds a test that calls `body` |
| `group(name, body)` | adds a group: `body` adds its tests, and groups in it |
| `after(body)` | calls `body` once the group's tests are done; the last one added runs first |
| `fail(message, at)` | fails the test; `at` can be left out |
| `here()` | where it's called, such as `"src/main.ds:3:5"` |

A group's function is called when its turn comes, and its tests run once it has added them
all. So what a group sets up is made just before its own tests. A group and its tests can
wait for tasks, with no `.await` needed where they're added.

To clean up, use `after` rather than `with let`, which would close its value before the tests
had run. After a test that fails, the program is started again for the tests left, which sets
up their group again.

### `describe`, `it` and `expect`

A library in that style is a module like any other:

```duckstruct
// spec.ds
use testing::{ case, group, fail, here }

pub f it(name: string, body: f(): _) = case(name, body)
pub f describe(name: string, body: f(_): _) = group(name, f() = body(it))

pub struct Expect<T> { value: T }
pub f expect<T>(value: T): Expect<T> = Expect { value }

pub trait Checks { f to_equal(self, other, at: string = here()) }
impl Checks for Expect {
  f to_equal(self, other, at) = if self.value != other { fail("they aren't equal", at) }
}
```

```duckstruct nocheck
use spec::{ describe, expect, Checks }

test describe("half", f(it) {
  let four = 4
  it("halves", f() { expect(half(four)).to_equal(2) })
})
```

`here()` as a parameter's default is where the call that leaves it out is: a failed
`to_equal` is shown at the test that called it, not in `spec.ds`.
