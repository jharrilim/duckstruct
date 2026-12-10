# Program set

Each `name.ds` here is a small duckstruct program, and `name.out` is exactly what it must
print. `tests/programs.rs` runs every program through each backend and compares:

- JavaScript: `cargo test --test programs` (needs `node`; skipped without it).
- LLVM: `runt docker test --llvm` (LLVM tests only run in Docker).

Both backends are checked against the same `.out`, so a program also checks that the
backends agree.

To add a program, write `name.ds` and its expected `name.out` (work the output out by
hand, not by copying what a backend prints). If one backend can't run it yet, start the
file with a comment saying so, which skips it on that backend:

```
// skip-llvm: choosing between different functions at runtime isn't supported yet
```

Numbers print the way JavaScript's `console.log` does (`120`, `0.5`,
`0.30000000000000004`), in both backends.
