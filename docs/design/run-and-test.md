# Running and testing programs: `ds run`, `ds test` and `assert`

Status: built. The Testing page describes it for users.

## Goal

One command runs a program, and one runs its tests:

```bash
ds run
ds test
```

```duckstruct nocheck
f half(n: number) = n / 2

test "halves a number" {
  assert(half(4) == 2)
  assert(half(3) == 1)
}
```

```text
src/math.ds
  FAIL  halves a number
        assertion failed: half(3) == 1
          left:  1.5
          right: 1
          at src/math.ds:5:3

0 passed, 1 failed
```

Today a program is compiled, and then its output found and run by hand. There's no way to
write a test but to print things and look.

## `ds run [path]`

`path` is a project's directory or a `.ds` file; without one, it's the project the current
directory is in.

1. **It runs what the project builds.** With `backend = "llvm"` that's the native program.
   With JavaScript it's run by Node, if there's one on the `PATH`, and otherwise it's an
   error that says so. That keeps to [targets.md](targets.md): the output is still for a
   page and needs nothing of Node's, as when the tests here run it.
2. **A file on its own is built natively when this `ds` can,** and for JavaScript when it was
   built without LLVM. What a program says is the same on both. `--target js` or
   `--target llvm` chooses, for a project too.
3. **Only the program's own output is shown,** with warnings on stderr. `ds compile`'s lines
   saying what it wrote aren't. Input, the exit status and Ctrl-C are the program's: on
   macOS and Linux `ds` becomes it, rather than waiting for it.
4. **What it builds stays out of the way:** in `output/run-dev` in a project (`run-release`
   with `--release`, and `test-dev` / `test-release` for tests), which `ds init` already
   has git ignore, and in the cache directory for a file on its own, where each run
   replaces the last for the same profile. See [profiles.md](profiles.md).
5. **A build nothing has changed for isn't built again.** `ds run`, `ds test` and
   `ds compile` keep a stamp of each build in the cache directory (`builds/`): every file
   it read (the entry, its modules, `duckstruct.toml`) with a hash of what was in it, each
   file it wrote with its size and time, its warnings, and a key for the `ds` that built it
   and how (its target, whether for tests, where to, how much it's optimized). When all of that is as it was, what
   it wrote is used again and its warnings are given again. A build forgets the stamp
   before it starts, so one that fails part way is never reused. It's the whole build or
   nothing: see `crates/compile/src/fingerprint.rs`.

A native build of a small program takes about 20 ms, and of `examples/api-server` 2.5 s, nearly
all of it compiling rather than linking. (`compile_file` used to generate a native program
twice and drop the second. Doing it once made no difference that could be measured.)

## Writing tests

5. **`test "name" { ... }`, at the top level of any file,** beside what it tests. A file of
   tests on its own could only use what's `pub`, and most of what needs testing isn't.
   Nothing stops a project having a file with only tests in it.
   A library's tests start with `test` too: see below.
6. **`test` is a name anywhere else,** as `with` and `opaque` are: only at the top level, with
   a string, or a name that's called, after it on the same line, does it start a test.
7. **A test is left out of a program,** once it's been parsed. It isn't checked by
   `ds compile`, so it can't slow or break a build; the editor and `ds test` check it.
8. **Its block is a function's:** it can use everything in the file, `await`, and `?`, which
   fails the test with the error's message.
9. **Warnings about what's known are left out in tests.** The checker works out
   `[1, 2].find(...)`, and says which `match` cases can't happen. In a program that's a
   mistake found, and in a test it's the point.

## Testing libraries

`test "name" { ... }` is short for `test case("name", f() { ... })`, with `case` from a small
standard module, `testing`. What's after `test` is a call, which is made when the file is
tested, so a module can give others:

| Function | What it does |
|---|---|
| `case(name, body)` | adds a test to the group being collected |
| `group(name, body)` | adds a group, whose tests are those `body` adds |
| `after(body)` | runs `body` when the group's tests are done |
| `fail(message, at)` | stops the test, as a failed `assert` does |

A library in the style of `describe` and `it` is an ordinary module:

```duckstruct nocheck
use testing::{ case, group }

pub f it(name: string, body: f(): _) = case(name, body)
pub f describe(name: string, body: f(_): _) = group(name, f() = body(it))
```

```duckstruct nocheck
use spec::{ describe }
use testing::{ after }

test describe("half", f(it) {
  let four = 4
  let db = open(":memory:")?
  after(f() { db.close() })

  it("halves", f() { assert(half(four) == 2) })
  it("is kept", f() { assert(save(db, half(four))? == 1) })
  for n in [10, 20] { it("halves ${n}", f() { assert(half(n) * 2 == n) }) }

  describe("of an odd number", f(it) {
    let three = four - 1
    it("has a fraction", f() { assert(half(three) == 1.5) })
  })
})
```

10. **A group is collected, then run.** Its function is called when its turn comes, and adds
    tests and groups. Once it's done, they run one at a time in the order they were added.
    Neither `it` nor `describe` is awaited, whether or not a test waits, and the group's own
    function can wait too.
11. **A group in a group is collected when it's reached,** not with the one around it. So what
    it sets up is made just before its own tests, and after those that come first.
12. **Cleaning up is `after`,** as the group's function has returned before its tests run. For
    the same reason a test added inside `with let` would find it closed, so that's an error,
    found as the test is added, which says to use `after`.
13. **Adding a test from inside a running test is an error:** its group has been collected.
14. **`describe` hands `it` to the group** only because this library chooses to. It could as well
    be imported, as `testing`'s own functions are.
15. **What a failure ends.** `ds` starts the program again for the tests left, so what a group
    sets up may be made again. `after` doesn't run in the program that failed, where nothing
    runs after the failure: the system closes its files and connections.
16. **`here()`, as a parameter's default, is where the call that left it out is.** A library's
    own check would otherwise be reported in the library. `assert` has it too:

    ```duckstruct nocheck
    use testing::{ fail, here }

    pub f expect_even(n: number, at: string = here()) =
      if n % 2 != 0 { fail("${n} isn't even", at) }
    ```

    It's a string, `"src/main.ds:3:5"`. The checker puts it in where a call leaves the
    parameter out (`gives_the_place`), so it's of the call even in a method of a trait.

**How it's built.** Nothing in the language holds functions to be called later, and a native
build gives each function a kind of its own, so they can't be kept in one list. Tasks can:
`case` starts one that waits for its turn and then calls `body`, and the runner, a few leaves
of the `testing` module, keeps the tasks and gives them their turns (`testing.c` natively,
which finishes them as `net.c` does a timer, and `testing.js`). A file's tests are lowered
after the rest of it, as calls of `testing`'s (`Tests::Run` in `crates/hir/src/db.rs`), and
the editor checks them where they are (`Tests::Checked`).

A test whose `?` gives up gives an `Err` or a `None`, which `testing` looks for. So a test
whose last line happens to be an `Option::None` fails too, with a message that says so.

**What else was tried.** `describe` taking an array of tests needed commas and a list where a
block would do. `it` running its body where it's written needed `.await` after each test that
waits.

## `assert`

17. **`assert(condition)` is built in, like `print`,** and can be used anywhere. When it's
    false the program stops with status 1, as for an index out of range, or the test fails.
    `assert(condition, "why")` adds a line.
18. **It says what was compared.** For `==`, `!=`, `<`, `<=`, `>` and `>=`, that's both sides. For
    anything else (`xs.contains(3)`), it's the condition as written. Each side is worked out
    once. The call is lowered with a block beside it that does this (`crates/hir/src/asserts.rs`),
    which the checker takes if `assert` is the built-in there.
19. **One that's known to be false while compiling still only fails when it runs.** Most
    asserts in tests are of known values, and one failing shouldn't keep the others from
    running.

## Writing any value

A failed assert has to show values, and neither backend can yet. In JavaScript `print`
leaves it to the console, which writes `Color::Red` as `{}` and stops after 100 elements; a
native build refuses anything but a number, string or boolean.

20. **`print` writes any value the way it's written in a program,** the same on both
    backends: `[1, 2]`, `Point { x: 1, y: 2 }`, `Color::Red`, `["ana": 3]`. A string inside
    another value has its quotes, and on its own doesn't, as now. It's on one line,
    however long. A function is written `f(_, _)`, and a task as `Task`. A struct's fields are
    in the order it declares them, and an object's in the order of their names, which is all
    a native program has kept. `print` of bytes is still an error, which asks for hex or text,
    but bytes inside another value are written `b"GET\r\n"`.
21. **`"${x}"` and `+` still take only numbers and strings** (and booleans, for `${}`). An
    array in a message is more often a mistake.

This changes what `print` writes in JavaScript for arrays, objects and structs. Only
someone reading the console could have relied on it.

## `ds test [path]`

`path` is a file, or a directory, for every `.ds` file in it but those `ds fmt` skips and the
project's output. Without one, it's the current project.

22. **Each file with tests is a program of its own:** the file, linked as a module is when
    it's used, and its tests in order. It's built for the project's target, or
    `--target`'s.
23. **A file's bare top-level statements don't run.** Its `let`s do, as a test may need them.
    So testing `main.ds` doesn't start its server. The modules it uses run in full, as they do
    for any program.
24. **A test that stops the program doesn't stop the others.** Nothing catches an index out of
    range, so `ds` starts the program again from the next test. That costs a process for
    each failure and nothing for a pass.
25. **What a test prints is shown only if it fails.** The program prints a line before and
    after each test, with a word made up for that run, which `ds` reads and leaves out.
26. **A test has 60 seconds,** then it's stopped and has failed. `--timeout` sets another.
27. **`ds test --only "text"`** runs those whose names, with their groups', have
    `text` in them. The groups' own functions are still called, as only
    they know what's in them.
28. **The exit status is 1 if any failed,** or a file didn't compile. The others still run.

A native program's tests come to their ends as fast as they can; what takes time is building
one program for each file.

## Steps, as they were built

1. **`ds run`,** and generating a native program once. Docs: the quickstart and the CLI page.
2. **`print` of any value** on both backends, with a program that prints one of each.
3. **`assert`.** Both backends, and its message in `tests/error_messages`.
4. **`test` blocks:** the parser (with tests in `crates/parser/src/lib.rs`), formatter, editor
   support and the tree-sitter grammar.
5. **`testing`:** the module, `here()`, and `test` before a call.
6. **`ds test`,** and a page on testing, with `describe` and `it` as its example of a library.

## Later

- `os::args()`, and `ds run . -- a b` to pass them. Built since: see [process.md](process.md).
- Running files' tests at the same time.
- `ds test` on both backends at once, for a module meant for either.
- Opening a JavaScript project's page in a browser.
- Running again when a file changes.
