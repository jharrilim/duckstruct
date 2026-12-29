---
paths:
  - "crates/codegen/**"
  - "docker/test/**"
---

# LLVM codegen tests — Docker only

**Do not** run LLVM-backed `codegen` tests on the host for normal development or CI-style checks. They link **Inkwell/llvm-sys**, can spike memory, and the project standard is to run them inside the constrained **docker/test** image.

## What to run instead

From the repo root, use the Runtfile's `docker test` command with `--llvm`:

```bash
runt docker test --llvm
```

It mounts the current tree into the LLVM 22 test image, compiles the codegen tests (4g memory cap, all CPUs; raise with `--build-memory`), then runs `cargo test -p codegen --features llvm`, the linking tests (`cargo test -p compile --features llvm link::`) and the `tests/programs` set through the LLVM backend (`cargo test --features llvm --test programs`) in a container capped at 2g of memory, 1 CPU and 1 test thread. Build output lives in a Docker volume per checkout (git worktrees each get their own), so later runs only recompile what changed and checkouts never run each other's builds. Insta snapshots are written straight to your checkout. `runt docker clean` deletes the volumes of checkouts that no longer exist.

- Raise the memory cap if the container is OOM-killed (exit 137): `runt docker test --llvm -m 4g`.
- Run a different command in the LLVM image by passing it after `--`, e.g. `runt docker test --llvm -- cargo test -p codegen --features llvm array`.
- `runt docker shell --llvm` opens a bash shell in the same image for poking around.
- See `runt docker test --help` for the CPU (`-c`) and job (`-j`) options.

## Scope

- Applies to **unit tests behind** `crates/codegen`’s **`llvm` feature** (`#[cfg(test)]` in `llvm` modules, snapshots, object smoke).
- Non-LLVM `codegen` tests (`cargo test -p codegen` without `--features llvm`) are unaffected and may still run on the host if useful.

## Rationale

Keeps LLVM test runs reproducible, caps memory via cgroup limits, and avoids “works on my machine” host LLVM/layout differences.
