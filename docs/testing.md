# Testing

Where each kind of test lives, which one a change needs, how to run only what matters, and
what the full run costs. For agents and people alike.

## The full run

`cargo test --workspace` (`runt test`) runs about 860 tests. On 4 cores, once it's built:

| | Time |
|---|---|
| Building the tests from nothing | ~50 s |
| Rebuilding after an edit to one crate | ~4 s |
| Running everything | ~40 s |

Nearly all of the run is four tests that loop over many cases. Each spreads its cases over
threads (`tests/support/parallel.rs`):

| Test | What it loops over | Time |
|---|---|---|
| `programs_javascript`, `random::random_programs_javascript` (`tests/programs.rs`) | every program in `tests/programs/`, 60 random programs | ~16 s |
| `every_program_stays_the_same_program` (`crates/formatter/tests/repository.rs`) | every `.ds` file in the repository, at 5 settings | ~8 s |
| `ide::tests::ide_prelude_references_dont_shadow_the_files` (`crates/compile`) | 300 hovers, each checking the file again | ~7 s |
| `docs_examples_compile_and_run` (`tests/docs_examples.rs`) | every `duckstruct` block on the docs site | ~4 s |

Everything else together takes a few seconds. Cargo runs one test binary at a time, so a
binary's slowest test is what the run waits for.

The program set takes as long as its slowest program, `array_sort.ds`: about 10 s to compile in
a debug build. That's the checker, not the test (it changes a lot with the list the program's
loop goes over), and it's worth fixing in the checker. A program that takes more than a second to
compile probably shows a slow checker too.

Doctests are off in every crate (`doctest = false` in each `Cargo.toml`). Looking for them
made rustdoc build every crate on every run: 23 s, for no tests. A doc comment's code block is
for reading. Put a test in a `#[cfg(test)]` module instead.

## Running less

Run what covers the change, then everything before committing.

```bash
cargo test -p tycheck
```

```bash
cargo test --test tycheck generic_functions::
```

```bash
cargo test --test programs
```

```bash
cargo test -p formatter
```

| Changed | Run first |
|---|---|
| `lexer`, `parser`, `syntax`, `ast` | `cargo test -p parser` (and `-p <crate>`), `--test ast` |
| `hir` | `-p hir`, `--test hir`, `--test tycheck` |
| `tycheck` | `-p tycheck`, `--test tycheck`, `--test error_messages` |
| `codegen` (JavaScript) | `-p codegen`, `--test programs`, `--test compiler` |
| `codegen` (LLVM) | `runt docker test --llvm` (never on the host) |
| `compile` (modules, manifest, IDE) | `-p compile`, `--test compiler`, `--test cli_check` |
| `cli` | the matching `--test cli_*` |
| `formatter` | `-p formatter`, `--test cli_fmt` |
| `diagnostics` | `-p diagnostics`, `--test error_messages` |
| `std` (prelude, modules) | `--test programs`, `--test tycheck`, `--test builtins`, `--test docs_examples` |
| a docs page | `--test docs_examples` |

## Where tests live

| Kind | Where | Runs | Use it for |
|---|---|---|---|
| Unit | `#[cfg(test)]` modules in `crates/*/src` | in the crate, no files | one function or pass: parser trees, lowering, one checker rule, formatter layout |
| Checker | `tests/tycheck.rs`, in a `mod` per area | parse → lower → check, in memory | what a program's types are, what folds, which errors it gets |
| Error text | `tests/error_messages.rs` | one snapshot of many mistakes | how a diagnostic reads (`docs/design/diagnostics.md`) |
| Compiler | `tests/compiler.rs` | compiles stubs in `tests/codestubs/` | the emitted JavaScript (snapshots), projects and manifests |
| Programs | `tests/programs/*.ds` and `.out` | compiled and run on each backend | what a program prints, the same on both backends |
| Random programs | `tests/random/` | generated programs, run | that what the checker works out matches what runs |
| CLI | `tests/cli_*.rs` | the built `ds` binary | arguments, exit status, what's printed |
| Formatter | `crates/formatter/tests/` | in memory | layout (`constructs.rs`), every file in the repository (`repository.rs`) |
| Docs examples | `tests/docs_examples.rs` | each code block in `site/src/content/docs` | the docs still compile and run |
| LLVM | `crates/codegen/src/llvm/tests.rs`, MIR snapshots, `tests/programs.rs` with `--features llvm` | Docker only | native code, memory, linking |
| Editor | `dscode/` (`npm test`) | VS Code end to end | the extension and language server |

### Choosing between a program and a unit test

A program checks something end to end, on both backends, and it costs the most. A unit or
checker test costs a few milliseconds.

- **Is it about what runs?** Printing, a runtime function, a backend's own code: a program.
- **Is it about what the checker decides?** A type, an error, a fold: `tests/tycheck.rs` or a
  unit test in `tycheck`.
- **Is it about one pass's output?** A tree, HIR, MIR, emitted code: a unit test with a snapshot.

**A program whose values are all known is a checker test.** The checker folds whatever it
knows, so the compiled program prints constants, and neither backend's code for it runs. To
make the backend do the work, read the inputs at runtime:

```duckstruct
struct Input { a: number, b: number }
let input = match Input::decode("{\"a\": 7, \"b\": 3}") { Result::Ok { value } => value, Result::Err { error } => Input { a: 0, b: 1 } }
print(input.a % input.b)
```

To see what a program folds to, compile it and read `main.js`:

```bash
ds compile path/to/main.ds
```

About 20 programs in `tests/programs/` fold to nothing but constants (`numbers`, `remainder`,
`string_escapes`, `forward_calls` among them). Some mean to (a bug the checker once had). Some
say they test the backends, and don't: `remainder` says it works `%` out at compile time *or at
run time*, but only the first happens.

A test that loops over many cases (programs, files, examples) runs them with
`parallel::map` from `tests/support/parallel.rs`. It uses as many threads as `cargo test`
would (`RUST_TEST_THREADS`, or one per processor), and keeps the cases' order. Each case needs
its own temporary directory, and nothing that two cases share may change while they run.

## Snapshots

Snapshots use `insta`. A changed snapshot fails the test and writes a `.snap.new` next to the
old one, in the `snapshots/` directory beside the test. Read the diff, and accept only what the
change meant to change:

```bash
grep -v '^assertion_line' X.snap.new > X.snap && rm X.snap.new
```

Leave no `.snap.new` files behind. The LLVM memory snapshot
(`tests/snapshots/programs__programs_llvm_memory.snap`) has a line for every program, so a new
program adds a line there, made in Docker.

## What needs what

- **`node`** runs the JavaScript programs, docs examples and CLI tests. Without it they skip, with
  a message, and pass. So a run without `node` checks much less.
- **LLVM** tests build only with `--features llvm`, and run only in Docker:
  `runt docker test --llvm` (`.claude/rules/llvm-codegen-docker-tests.md`).
- **`runt docker test`** runs the host suite in the `docker/test` image with 128 MB of memory, one
  CPU and one test thread.

There is no CI test run. Run the host suite and the LLVM suite before merging (the branching
skill says when).
