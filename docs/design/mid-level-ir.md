# A mid-level IR for the LLVM backend

Status: in use. The LLVM backend lowers to MIR and emits LLVM from it
(`crates/codegen/src/llvm/mir/`). The passes for memory management come next (see
[memory-management.md](memory-management.md)).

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
  `llvm::kinds::Kind`: number, boolean, string, object layout, function value, array,
  union, and `int` for lengths and indices).
  Every intermediate result is a variable, so temporaries are explicit.
- **Instructions** define at most one variable:
  - constants: number, boolean, string literal (static)
  - arithmetic, comparisons, `not`, `neg`; string `concat` and `strcmp`;
    `number_to_string` (a new string, written as JavaScript writes the number, for
    `"count: " + n`);
    `equal` (deep equality of two arrays or objects, through a generated `ds_eq_<kind>`)
    and `array_join` (`[1] + [2]`, through `ds_join_<kind>`, `dup`ing counted elements
    into the new array); both borrow their operands;
    `str.<method>` (a string's built-in method, through a generated `ds_str_<method>`
    in `llvm/string_methods.rs`: UTF-8 bytes, positions counted in characters), which
    borrows the string and its arguments and gives a new value
  - `call version(args)` and builtin calls (`print`, `read`, `write`)
  - objects: `make_object shape(fields)`, `field v.i`
  - function values: `make_func shape(captures)`; calls through them resolve to a version
    at lowering time, so they're ordinary `call`s with the captures as the first argument
  - arrays: `make_array elem(values)`, `array_len`, `array_push`, `array_get v i`
    (unchecked: lowering branches to an `abort` block first where needed). A loop that gives an element
    for each one it's over makes its array whole with `array_reserve len`, then writes each
    with `array_init v i value` (see [loops.md](loops.md#loops-of-known-length-on-llvm))
  - unions, a value that is one of several kinds decided at runtime (choosing between two
    functions with `if`/`else`, the elements of a mixed array like `[n, "a"]`):
    `make_union`, `tag v`, `member v.i`, and `int_eq` to test the tag. A union is a tag
    and room that its members share (`enum-layout.md`). Joining different kinds makes one (`join_or_union`).
    An operation on a union (a call, `print`, operators, `!`, a field read, a method
    call) lowers to a switch on the tag, doing the operation on each member it may hold
    and joining the results, into a union if they differ. Values of different kinds are
    never equal, as with JavaScript's `===`. What a member can't do (`x + 1` when `x` may
    be a string) is a compile error. A loop accumulator can't widen to a union, and a
    value of a new kind can't be pushed onto an array that isn't already mixed, nor one
    that isn't among a mixed array's kinds.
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

Lowering (`mir/lower.rs`) makes every decision about the program:

- **Kinds and versions:** each user function is lowered once per argument-kind
  combination (and, for a closure that captured something, per function shape), on
  first use.
- **Return kinds the type checker didn't pin down** are learned by lowering the body: a
  recursive call met along the way assumes what the function's own type gives, if that has
  a kind, else a number (or, joined with a branch of another kind, that kind). If the body then returns something else, or fails (using the
  assumed number as an array, say), it is lowered again assuming other kinds in turn
  (`settle_recursion`: what it returned, the arguments', then a string, a boolean and
  an empty array), until one gives back the kind assumed; else with the kind it first
  returned.
- **Closure capture**, **constant folding** (only pure expressions, via `TyCheck::is_pure`)
  and **joining kinds** at branches and loops (`join_kinds`).
- **Functions defined in a block** (`f name(...)` inside a body) are closures, like
  `let name = f(...) ...`: calls by name go through the closure value, and a recursive
  call reaches the function itself through the closure its version was given (or, when it
  captured nothing, calls its version directly through `local_functions`).
- **Short-circuit `&&`/`||`**, `if`/`else`, loops and bounds checks are explicit blocks.

Lowering is the only stage that reads the typed HIR.

## Passes on MIR

1. **Ownership** (memory management stage 3+): liveness per block, then `dup` before a
   non-last use of a counted value, `drop` where a counted value dies (including at the
   start of a branch that doesn't use it), and borrow rules per instruction (`print`
   borrows, `concat` consumes its left side, ...). Numbers and booleans are never counted,
   so their `dup`/`drop` never appear.
2. **Reuse** (memory management stage 5): `array_push` and `concat` on a value whose count
   is 1 update in place.
3. Later, if useful: borrowed-parameter inference, escape analysis.

MIR passes are for what LLVM can't know: ownership, and reuse (which depends on reference
counts). General optimization stays elsewhere. Calls with known arguments are already
evaluated by the type checker (it re-checks a call's body with the argument values and
folds pure calls into their result), calls are already direct thanks to per-kind
versions, and inlining or propagating constants through runtime-only calls is LLVM's job
(see Decisions).

## Emission (MIR → LLVM)

One LLVM function per version, one LLVM block per MIR block, one or a few LLVM
instructions per MIR instruction. Per-kind `dup`/`drop` become calls to generated
per-kind functions and a small generated runtime (see Decisions).

## Testing

- **MIR snapshots:** a printer renders MIR in the format above, and passes are tested by
  snapshotting MIR before and after them: lowering of each construct, and where the
  ownership pass puts `dup`/`drop`.
- **End to end:** the existing LLVM tests, the cross-backend program set and the docs
  examples must keep passing at every step.

## Migration

1. Done: MIR types, builder, printer and verifier (`llvm/mir/`).
2. Done: lowering and emission for the whole language, side by side with the direct
   emitter until every program and LLVM test printed the same through both.
3. Done: MIR is the only path; the direct emitter is deleted.
4. Memory management, on MIR, following its plan.

## Decisions

- **Runtime helpers are generated LLVM IR**, like today's `print` and `read`, in one
  documented module (`llvm/runtime.rs`) with its emitted IR snapshot-tested. Allocation
  with a header, increment, decrement and free are a handful of functions, and the
  per-kind release functions must be generated anyway. This keeps `ds compile` output a
  single self-contained object file, with no C compiler step. (A C runtime wouldn't make
  AddressSanitizer more useful: it catches double and invalid frees, and LeakSanitizer
  reports leaks, by intercepting `malloc`/`free`, whatever generated the code.) Leak
  counters for tests are generated too: global counters checked at the end of `main`
  when a test flag is set.
- **Globals keep the current scheme:** zero-initialized globals, computed in order at the
  start of `main` (lowering emits that sequence explicitly), read with loads. A global
  holds its reference for the whole program and is never released; reading one is a
  `dup`. `dup` and `drop` treat a null pointer as nothing to do, which covers a global
  before it's set and `[]`'s null buffer.
- **Folding stays in lowering.** It needs the types that carry known values and
  `TyCheck::is_pure`, which only the typed HIR has. There's no plan for MIR inlining or
  constant propagation (see Passes on MIR).
- **Run LLVM's optimizer** (done). Object files are compiled from the IR after LLVM's
  verifier and its standard `default<O2>` pipeline (`llvm/module.rs`), which gives
  inlining, constant propagation and dead code removal for runtime-only code, and will let
  LLVM inline and simplify small generated `dup`/`drop` helpers. The `.ll` file written
  next to the object is that optimized IR; `generate_llvm` (and the IR snapshot tests)
  show the IR before optimizing. (The target machine's `OptimizationLevel` only affects
  machine-code generation.)
  First, everything but `main` and what the C runtimes call is made the module's own, and
  what nothing uses is dropped (done later). Modules are lowered whole, so a program that
  took one function from `http` used to carry all of it.
- **String and array buffers carry `{count, length, capacity}`** in their header. The
  capacity is what makes in-place `+` and `.push` possible, and keeping the length means
  `+` and comparisons no longer scan the whole string with `strlen`.
