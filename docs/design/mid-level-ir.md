# A mid-level IR for the LLVM backend

Status: planned. Today the LLVM backend goes straight from the typed HIR to LLVM IR
(`crates/codegen/src/llvm/`).

## Goal

Put a small, explicit intermediate representation (MIR, as in Rust's) between the type
checker's output and LLVM:

```
typed HIR ──lower──▶ MIR (per function version) ──passes──▶ MIR ──emit──▶ LLVM IR
```

The immediate reason is [automatic memory management](memory-management.md): inserting
reference counting needs liveness ("is this the last use of `x`?"), drop points on
branches and at block ends, and explicit temporaries (`print(a + b)` must release the
joined string). All three are textbook on an explicit IR and awkward on expression trees
compiled directly to LLVM. Koka's Perceus and Lean 4 do their reference counting on an IR
like this for the same reasons.

It also splits today's emitter into two simpler jobs: **lowering** decides everything
(kinds, which function version to call, what a closure captures, what folds), and
**emission** turns explicit instructions into LLVM mechanically. Each pass in between can
be tested by snapshotting readable MIR instead of LLVM IR.

The JavaScript backend is unaffected.

## Shape

A MIR program is a set of **function versions** (one per combination of argument kinds,
as today), the globals, and `main`.

```
fn area__o0(v0: Object(0)) -> Number {
  bb0:
    v1 = field v0.0          // w
    v2 = field v0.1          // h
    v3 = mul v1 v2
    ret v3
}
```

- **Values** are SSA variables (`v0`, `v1`, ...), each with a `Kind` (the existing
  `llvm::kinds::Kind`: number, boolean, string, object layout, function value, array).
  Every intermediate result is a variable, so temporaries are explicit.
- **Instructions** define at most one variable:
  - constants: number, boolean, string literal (static)
  - arithmetic, comparisons, `not`, `neg`; string `concat` and `strcmp`
  - `call version(args)` and builtin calls (`print`, `read`, `write`)
  - objects: `make_object shape(fields)`, `field v.i`
  - function values: `make_func shape(captures)`; calls through them resolve to a version
    at lowering time, so they're ordinary `call`s with the captures as the first argument
  - arrays: `make_array elem(values)`, `array_len`, `array_push`, `array_get v i`
    (bounds-checked)
  - globals: `load_global`, `store_global`
  - reference counting (added by the ownership pass): `dup v`, `drop v`
- **Blocks** end in one terminator: `ret v`, `jump bb(args)`, `branch v bb_then(args)
  bb_else(args)`, or `abort`.
- **Joins use block parameters** instead of phi nodes: an `if`/`else` jumps to a join
  block with its result as an argument, and a loop's index and accumulator are
  parameters of its header block. Emission turns them into LLVM phis. Block parameters
  make "a value flows into this block" explicit, which the ownership pass needs (a
  value passed to a block is moved into it).

## Lowering (typed HIR → MIR)

Lowering takes over what `compile_expr` decides today:

- **Kinds and versions:** each user function is lowered once per argument-kind
  combination, on first use, exactly as `user_function` does now.
- **Probing a return kind** becomes lowering the body to see its kind, with no LLVM
  function to create and delete.
- **Closure capture**, **constant folding** (only pure expressions, via `TyCheck::is_pure`)
  and **joining kinds** at branches and loops (`join_kinds`) move here unchanged.
- **Short-circuit `&&`/`||`**, `if`/`else` and loops become explicit blocks.

Lowering is the only stage that reads the typed HIR.

## Passes on MIR

1. **Ownership** (memory management stage 3+): liveness per block, then `dup` before a
   non-last use of a counted value, `drop` where a counted value dies (including at the
   start of a branch that doesn't use it), and borrow rules per instruction (`print`
   borrows, `concat` consumes its left side, ...). Numbers and booleans are never counted,
   so their `dup`/`drop` never appear.
2. **Reuse** (memory management stage 5): `array_push` and `concat` on a value whose count
   is 1 update in place.
3. Later, if useful: borrowed-parameter inference, inlining small versions, escape
   analysis.

## Emission (MIR → LLVM)

One LLVM function per version, one LLVM block per MIR block, one or a few LLVM
instructions per MIR instruction. Per-kind `dup`/`drop` become calls to generated
per-kind functions, plus a small runtime (see Open questions).

## Testing

- **MIR snapshots:** a printer renders MIR in the format above, and passes are tested by
  snapshotting MIR before and after them: lowering of each construct, and where the
  ownership pass puts `dup`/`drop`.
- **End to end:** the existing LLVM tests, the cross-backend program set and the docs
  examples must keep passing at every step.

## Migration

1. MIR types and the printer (`llvm/mir/`).
2. Lowering and emission for the whole language, side by side with the current emitter:
   a switch picks the path, and the tests run both until the new one matches.
3. Make the new path the default and delete the old emitter (`llvm/expr/`, most of
   `functions.rs`).
4. Memory management, on MIR, following its plan.

## Open questions

- **Runtime helpers:** a small C runtime file (allocation with a header, `dup`/`drop`,
  leak counters for tests) compiled and linked with the program, or generated LLVM IR
  like today's `print`/`read`. Leaning C: readable, and easy to run under
  AddressSanitizer. Per-kind drop functions are generated either way.
- **Globals:** keep today's "zero-initialized global, computed at the start of `main`"
  scheme, or lower top-level `let`s into `main` and pass them as needed.
- **Where folding happens:** in lowering (as now), or as a MIR pass over constants.
