---
name: stdlib-addition
description: Add to duckstruct's standard library - a built-in method on strings, arrays or bytes, a prelude trait method written in duckstruct, or a standard library module or one of its leaves - so the backends it's for (JavaScript for the browser, LLVM for native programs) agree, the checker folds it, and docs and tests cover it. Use when asked to add or change a method like `replace`, `join` or `to_number`, a prelude type or trait, or a module such as `json`, `math` or `http`.
---

# Adding to the standard library

Every addition has to work the same on each backend it's for, fold at compile time when its
inputs are known, and be documented and tested. Most of the work is deciding where it lives;
the wiring after that is mechanical.

**Which backends:** JavaScript output is for the browser only (`docs/design/targets.md`). Pure
computation (methods, `json`, `math`) goes on both. Anything that needs the system (files,
sockets, the environment, a database) is a module with `backends: BackendSet::LLVM`, and has
no JavaScript side at all: compiling it to JavaScript is the `module::native_only` error.
Never implement anything on Node.

## 1. Decide where it lives

| Kind | Where | When |
|---|---|---|
| **Built-in method** | `crates/std/src/primitive_methods/` (signature and compile-time result), then each backend | It needs speed, or something the language can't write (`join` measures and copies once; `split` needs `strstr`). |
| **Prelude method** | `crates/hir/ds/prelude/core.ds`, as a trait and an `impl ... for string` (or `array`, `bytes`) | It can be written in duckstruct from existing methods (`replace` is `split` then `join`; `get`, `find`). Both backends then agree for free. |
| **Hidden helper** | A built-in method whose name starts with `__` (`__is_decimal`, `__text_error_at`), called by a prelude method | A prelude method needs one small piece the language lacks. `__` names stay out of the "has the methods" help. |
| **Module** | `crates/std/src/<name>.rs`: a `ModuleDescriptor` with its `backends`, its duckstruct `SOURCE` (`include_str!` of `crates/std/ds/<name>.ds`) and its `externals` (leaves), registered in `register_stdlib!` in `crates/std/src/lib.rs` | It needs a `use` (`file`, `json`, `http`). A module's leaves are visible only inside its own source. |

Prefer the prelude, with a hidden helper if needed, over a big built-in. Every prelude method
is code neither backend can get wrong.

**Make it behave the same on both backends,** except that a native program is never slower for it: the last bits of
a float may differ where that's what speed takes (see the `backend-performance` skill). JavaScript's own functions often accept more than
C's or Rust's, or accept something different. Define the exact behaviour, and make each backend
check for it:
- `Number("")` is `0` and `strtod` reads `inf`. `to_number` takes decimal notation only, and
  each backend checks the text first: a regex in JavaScript, and on LLVM a first-character
  check, no `x`, and `strtod` reading every byte.
- `replaceAll` treats `$&` in the replacement specially, and splits `""` into UTF-16 units.
  `replace` is built from `split` and `join` instead.
- Positions count characters (code points), not bytes or UTF-16 units: see
  `crates/std/src/js/primitive/string.js`.

Write those rules into the doc comment of the `*_evaluate` function and into the user docs.

**Results that may be missing** are an `Option` (`get`, `find`, `to_number`), written in the
prelude. Add the trait to `USES` in `prelude.rs` (for example `("ToNumber", &["Option"])`), so a
program that defines its own `Option` doesn't get it.

## 2. Wire up a built-in method

1. **Signature and folding** in `crates/std/src/primitive_methods/{string,array,bytes}.rs`:
   - `x_signature(recv) -> Option<Ty>` gives the `Ty::Function`, or `None` when the receiver
     doesn't fit. For example, `join` needs `[string]`, and also allows `[]` and elements that
     aren't known yet.
   - `x_evaluate(recv, args) -> Option<Ty>` gives the result when the receiver and arguments
     are known. Cap work that could be large (`repeat` stops above 4096 bytes).
   - Add a `method(Receiver, "name", required_arity, sig, eval)` entry to `PRIMITIVE_METHODS`
     in `mod.rs`. Parameters past `required_arity` are optional.
2. **JavaScript:** `crates/codegen/src/js/builtins.rs` `call()`.
   - When JavaScript's own method behaves the same, emit it inline (`join`, `includes`).
   - Otherwise add a function to the runtime file (`crates/std/src/js/primitive/string.js`,
     `list.js` or `bytes.js`) and add the name to the `m @ (...)` list. It's called as
     `Duckstruct.Lib.Primitive.Str.<name>(recv, args...)`.
3. **LLVM:**
   - **String methods:** in `crates/codegen/src/llvm/string_methods.rs`, add a `StrMethod`
     variant, and add it to `ALL` and `name()`. Write its body in `string_method()`, using
     `str_fn`, `byte_len`, `byte_ptr`, `new_string`, `each_index`, `libc(...)` and
     `array_parts`. The function is named `ds_str_<name>`; leading `_`s are trimmed.
     - Its result kind goes in the `match m` in `method_call` in
       `crates/codegen/src/llvm/mir/lower.rs`.
     - If its arguments aren't all strings, update `takes_numbers`, `takes_a_number_first` or
       `takes_an_array`, which `crates/codegen/src/llvm/mir/verify.rs` checks.
   - **Array methods:** add a `("name", [args])` arm to the `Kind::Array` branch of
     `method_call`, and add the name to `ARRAY_METHODS` in
     `crates/codegen/src/llvm/builtins.rs`. An array method can emit a `StrMethod` or
     `BytesMethod` op whose first argument is the array, as `join` and `to_bytes` do.
   - **Bytes methods:** add the same pieces to `bytes_methods.rs`.
   - **Memory:** a new string or array a method makes belongs to the caller, and arguments are
     only read. The memory snapshot (step 5) checks that nothing leaks.
4. `tests/builtins.rs` fails if either backend misses an entry in `PRIMITIVE_METHODS`.

## 3. Wire up a prelude method

Add the trait and impl to `crates/hir/ds/prelude/core.ds`, which `PRELUDE` in
`crates/hir/src/prelude.rs` includes, and the trait's name to `ITEMS` there. Pitfalls:

- **The checker checks the prelude with every program, sometimes without the method table**
  (`tests/tycheck.rs`'s `tycheck()` helper). There, `self.split(...)` makes `self` look like an
  object, so `self == ""` warns "this comparison is always false". Compare a method's result
  instead, such as `self.length() == 0`.
- **Don't rely on `NaN != NaN`.** Make a hidden helper that returns a `boolean`
  (`__is_decimal`).
- **Adding impls changes other tests:**
  - `statement_order::an_impl_after_an_expression_statement_keeps_it` counts the prelude's
    impls; add an `"impl"` for each new one, and update its comment.
  - LLVM MIR snapshots that name lambdas, such as `lower_a_closure` and
    `ownership_of_a_closure_holding_a_string`, change number (`f_lambda_impl152` becomes
    `impl193`). Accept them only when the numbering is the only change:
    ```bash
    for f in crates/codegen/src/llvm/mir/snapshots/<name>.snap.new; do o=${f%.new}; diff <(grep -v '^assertion_line' $f | sed -E 's/impl[0-9]+/implN/g') <(sed -E 's/impl[0-9]+/implN/g' $o) && grep -v '^assertion_line' $f > $o && rm $f; done
    ```
  - The "has the methods" help in `tests/snapshots/error_messages__error_messages.snap`
    lists prelude methods too.

## 4. Wire up a module leaf

- **The signature** goes in the module's `externals` (an `ExternalDescriptor` with name,
  backends and signature).
- **JavaScript** (only for a module on both backends): add the callee to the chain in
  `generate_expr` in `crates/codegen/src/js/mod.rs` (`__parse_number`, `math_leaf`). Runtime
  helpers go in `crates/std/src/js/` and are loaded through `used_runtime_ids`. It must run in
  a browser: no `require`, no `process`.
- **LLVM:** reuse a `StrMethod` through `StrMethod::leaf` (json), an intrinsic
  (`math_intrinsic`), or a `NetOp` with its C runtime (`net.c`, which is linked only into
  programs that use `net`).
- **Errors a module returns** belong in a prelude for that module (`crates/hir/ds/prelude/file.ds`,
  `net.ds`, loaded as `FILE_PRELUDE` and `NET_PRELUDE`) that implements `Error`.

## 5. Tests

- **A program test,** `tests/programs/<name>.ds` with its expected `<name>.out`, runs on both
  backends (a native-only module's test starts `// skip-js: `x` needs a native build`). Read
  inputs at runtime, or the checker folds everything and the backend code never runs. Decoding
  a literal works on both backends, since the checker can't fold it:
  ```duckstruct
  struct Input { text: string }
  let input = match Input::decode("{\"text\": \"a|b|12.5\"}") { Result::Ok { value } => value, Result::Err { error } => Input { text: "" } }
  let words = input.text.split("|")
  ```
  Cover edge cases on purpose: `""`, an empty array, non-ASCII text, separators longer than
  one character, and inputs each backend's native function would read differently. Write the
  `.out` from the JavaScript run only after checking each line by hand.
- **The LLVM memory snapshot** gets a new line for the program. Every line must say `live=0`.
- **Checker tests** go in `tests/tycheck.rs`, in the module for the area:
  - known inputs fold (`display(&t, "a")` shows `'a+b'`; an `Option` shows
    `Option::Some<number>`);
  - a wrong receiver or argument is an error.
  - A test meant to exercise unknown values must not call the function with literals, since
    calls are checked with their arguments. Check the body with annotated parameters instead,
    and assert on what the checker reports (`d.label`, such as "found `[string]`").
- **Prove the test fails without the change:**
  ```bash
  git stash -q -- <changed source file>
  ```
  Run the test, then `git stash pop -q`.

## 6. Docs

- **Reference pages** are `site/src/content/docs/docs/reference/{strings,arrays,bytes,prelude}.md`,
  or the module's own page (listed in `site/astro.config.mjs`). Follow the
  `stdlib-reference-docs` skill: an index row and an entry of its own, in alphabetical order,
  with its signature, its exact rules (grammar, edge cases), when it fails, and an example with
  `// result` comments. Say where it comes from (built in or from the prelude) in the page's
  notes. Update the prelude page's list of what a program loses by defining its own `Option`.
- **`tests/docs_examples.rs`** compiles and runs every `duckstruct` code block, but doesn't
  check the `// result` comments. Run each example and compare its output by hand.
- **`docs/design/*.md`:** if the addition closes a note there, mark it "Fixed after:" with a
  sentence on how it was fixed.

## 7. Checks

Which of these a change needs is in the `branching` skill, under "Which tests to run": a module written in Duckstruct needs only
its own programs, where the prelude or a built-in method needs all of them. In full:

```bash
cargo fmt --all
```

```bash
cargo test --workspace --no-fail-fast
```

```bash
cargo clippy -q --workspace --all-targets
```

```bash
cargo test -q --test docs_examples
```

```bash
(cd site && npm run build)
```

```bash
runt docker test --llvm
```

```bash
runt docker test --llvm -- sh -c "cargo clippy -q -p codegen --features llvm --tests"
```

LLVM runs only in Docker (see `.claude/rules/llvm-codegen-docker-tests.md`). While working, run only the programs a change touches,
by name or the start of one (of the memory snapshot, only their lines are then checked):

```bash
DS_PROGRAMS=net_,http_ cargo test -q --features llvm --test programs -- programs_llvm
```

Accept a snapshot only after reading its diff:

```bash
grep -v '^assertion_line' X.snap.new > X.snap && rm X.snap.new
```

Leave no `.snap.new` files behind.
