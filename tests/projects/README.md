# Example projects

- **llvm_executable** – Single-module project that compiles to LLVM IR, object file, and a linked executable. Requires `--features llvm` and LLVM installed.

  ```bash
  cargo run --features llvm -- compile tests/projects/llvm_executable
  ```

  Output appears under `tests/projects/llvm_executable/output/llvm/` (`.ll`, `.o`, and the executable when `link = true` in `duckstruct.toml`).

- **moofile** – A document store in C, built from its source through `[libraries.moofile]`, and a module (`src/moofile.ds`) binding it: an opaque `Collection` holding C's handle, errors copied from C and freed. `tests/cli_libraries.rs` runs a copy of it, and builds it as a dependency, a shared library and an archive.

  ```bash
  cargo run --features llvm -- run tests/projects/moofile
  ```
