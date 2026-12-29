# duckstruct

This repository implements **duckstruct**, a programming language. The compiler, runtime pieces, and tooling are written in **Rust** (workspace crates under `crates/`).

The workspace root package builds the **`ds`** binary (`src/main.rs`); library crates live under `crates/`.

## Workspace crates (brief)

Rough front-to-back compiler order, then supporting crates:

- **`lexer`** — Tokenization (`logos`).
- **`syntax`** — Rowan `SyntaxKind` / language definition for the concrete syntax tree.
- **`parser`** — Parser from tokens to CST (event-based + sink).
- **`ast`** — Typed AST over the CST (expr / pat / stmt, `Root`).
- **`hir`** — Lowers `ast::Root` into an arena-backed HIR (`Database`).
- **`tycheck`** — Type checking and inference; typed HIR and diagnostics integration.
- **`codegen`** — Code generation: JavaScript by default; optional LLVM backend (`llvm` feature).
- **`compile`** — Compiler driver: modules, manifest, parse → lower → typecheck → codegen; links in stdlib.
- **`formatter`** — Formats source for `ds fmt`: comments + CST → layout → text, then checks the result is the same program.
- **`cli`** — Clap-based CLI for `ds` (compile, check, fmt, init, repl, etc.).
- **`diagnostics`** — Shared diagnostic model; human-readable output and LSP JSON bridges.
- **`data-structures`** — Shared utilities (e.g. `la_arena` re-exports, `FxIndexMap` helpers).
- **`std`** (package name **`duckstruct-std`**) — Standard library sources: builtins/globals per backend, modules like `file`, exposed to the compiler as pre-typechecked modules.

## Testing

- **Unit tests** live next to the code: `#[cfg(test)]` modules inside workspace crates (and occasionally small focused tests in `src/` files).
- **Integration / end-to-end tests** for the compiler and language behavior live under the workspace root **`tests/`** (e.g. `tests/tycheck.rs`, `tests/compiler.rs`); they exercise multiple crates together like a real build would.
- **Snapshot tests** use **`insta`**. Insta will write the `.snap` files in **`snapshots/`** dirs when the tests run. Snapshots are especially useful for large structured output (AST dumps, serialized trees) and for **human-readable diagnostic** output so review diffs stay readable.

### Running tests

Project commands live in the root **`Runtfile`** and run with **`runt`** (`runt --help` lists them).

- **`runt test`** runs the workspace tests on the host (extra arguments go to `cargo test`, e.g. `runt test -- -p parser`).
- **`runt docker test`** runs the same tests inside the resource-limited `docker/test` image.
- **`runt docker test --llvm`** runs the LLVM codegen tests (`--features llvm`). These run only in Docker, never on the host; see the LLVM codegen tests rule.
- **`runt lint`** checks formatting and runs clippy; **`runt fmt`** formats the workspace.

## Targets

LLVM builds native programs; JavaScript output is for the **browser only**. Nothing is built
for Node (it still runs JavaScript output in tests). Modules that need the system (`file`,
`net`, `http`, `os`, `sqlite`) are LLVM only, and compiling one to
JavaScript is the `module::native_only` error. Don't design or add Node-side features. See
`docs/design/targets.md`.

## Type system

duckstruct uses **constraint-style type checking on function parameters** (requirements on parameters rather than only nominal types). When changing inference, diagnostics, or call typing, preserve that model and align with existing `tycheck` / parser behavior instead of assuming a conventional nominal-only system.

## Language server

The **VS Code extension and LSP server** live under **`dscode/`** (client, server, scripts). Editor behavior, protocol messages, and E2E tests belong there; keep Rust diagnostics and LSP surfaces consistent when you touch both sides.
