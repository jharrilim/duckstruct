# Program set

Each `name.ds` here is a small duckstruct program, and `name.out` is exactly what it must
print. `tests/programs.rs` runs every program through each backend and compares:

- JavaScript: `cargo test --test programs` (needs `node`; skipped without it).
- LLVM: `runt docker test --llvm` (LLVM tests only run in Docker).

The other ways of building a native program (in parts, incrementally, unoptimized) are tried
on a few of them, listed in `BUILT_OTHER_WAYS`, and on all with `runt docker test --llvm --all`.

Both backends are checked against the same `.out`, so a program also checks that the
backends agree.

To add a program, write `name.ds` and its expected `name.out` (work the output out by
hand, not by copying what a backend prints). If one backend can't run it yet, start the
file with a comment saying so, which skips it on that backend:

```
// skip-llvm: choosing between different functions at runtime isn't supported yet
```

The checker works out whatever it knows while checking, so a program whose inputs are all
literals compiles to nothing but `console.log(<constant>)`, and neither backend's code for
what it tests ever runs. To test what runs, read the inputs when the program runs:

```
struct Input { a: number, b: number }
let { a, b } = match Input::decode("{\"a\": 7, \"b\": 3}") {
  Result::Ok { value } => value,
  Result::Err { error } => Input { a: 0, b: 1 },
}
print(a % b)
```

A program can keep known values too, next to the decoded ones, so the checker's answer and
each backend's are held to the same `.out`. `cargo test --test programs` fails for a program
that compiles to only constant prints, unless it says it's about what the checker decides
with a leading comment:

```
// folds: a regression for a checker rejection
```

A program that ends with an error on purpose (a `?` at the top level on an `Err`) has a
`name.err` too: exactly what it must write to stderr. It must then end with status 1.

Numbers print the way JavaScript's `console.log` does (`120`, `0.5`,
`0.30000000000000004`), in both backends.
