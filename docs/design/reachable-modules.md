# Checking only what a program reaches

Status: designed, not built.

## Goal

A program that uses one thing from a module pays for that thing, not for the whole
module. `use http::{ Server }` checks and emits `Server` and what it calls. It doesn't
check and emit every function in `http`.

## Why

Linking (see `modules.md`) puts every item of every module a program uses into the
program. The checker then checks every one of them, and the JavaScript generator emits
every one of them. That was fine while the standard library was small. `modules.md`
left this as an open question, to measure "once the standard library is larger". It is
larger now:

- `examples/api-server` takes 314M instructions to compile. A program that is only
  `use http::{ Server }` takes 244M of those, about 78%.
- Of those 244M, about 75% goes to checking `http`'s definitions, 15% to linking them and
  10% to parsing them. `http` has about 124 top-level items in 921 lines, and all of them
  are processed for every program that uses it, however little it uses.
- Checking a definition that nothing calls does nothing useful. A function's body is
  checked again at each call with the argument types, so checking it on its own gives
  the program no types it uses. Mistakes in a standard library module are reported by
  that module's own check (`check_stdlib_module`, in the standard library's tests), not
  the program's. The program's check sets the module as the origin (`check_in`) so
  that only mistakes a program's call leads into are attributed to it.
- The output carries the dead code too. `use json::{ parse }` followed by `print(1)`
  compiles to 42 KB of JavaScript: all 46 of `json`'s functions, though nothing calls
  `parse`. Point 7 of `modules.md`, "only what's used is emitted", isn't true yet for
  JavaScript.

This doesn't only cost the CLI. The language server checks the file again on each
change. A project whose own modules use `http` also checks each of those modules on its
own, linked with `http`, so it pays again for each of them.

## Design

After linking, and before checking, the linker works out which of a module's top-level
items the program can reach. Only those go on to be checked and generated. The
program's own items are all kept, as now: the program's mistakes are reported whether or
not anything calls them.

### What counts as reached

The roots are:

- Every top-level statement of the program itself.
- Every top-level statement in a module that runs when the program starts: a `let`
  whose value isn't a function, and a bare expression. These are few
  (`HEAD_LIMIT`, `BODY_LIMIT` and `__URL_PLAIN` in `http`), and keeping them all means
  pruning never changes what runs. A `let` of a literal could be dropped once nothing
  refers to it, but that can come later.
- The prelude, and each module's part of it (`MODULE_PRELUDES`). It's small, and the
  checker relies on its types (`Option`, `Result`) being defined.
- Functions generated for `T.from_json`, `T.to_json` and `T.from_row` (`link_generated`).
  They exist only because the program writes those paths, so they're reached by
  definition.

From the roots, the walk follows what each kept item's HIR refers to, until nothing new
is added:

- A variable or path reference to a top-level name. After renaming, a module's items
  have qualified names (`http/__parse_head`), so a reference names exactly one item.
- A struct or enum named in a constructor, a type annotation, an `is` test or a
  pattern. A struct also keeps its default values (`struct-defaults.md`).
- A trait named in an annotation, an `is` test, a bound or an `impl`.
- Lambda bodies and the methods of an `impl` are walked like any other body.

### Methods and traits

A method call is resolved from the receiver's type, and the walk doesn't know types.
So the walk is conservative about methods:

- An `impl` is kept when its type or its trait is kept. All of its methods are kept with
  it, and walked.
- A trait is kept when any type that implements it is kept. Then an `x is Trait` test,
  or a call dispatched at run time, finds every implementation it would find today.

This keeps more than a typed walk would. A struct with ten methods, of which the program
calls one, keeps all ten, and each of them is still checked on its own, with what it
calls. That costs time but is never wrong. If kept methods turn out to be a large share
of what's left, there are two ways to drop them. The walk could keep a method only when
some kept body calls a method of that name. Or the checker could skip a module
function's check on its own until something calls it. That doesn't need to be decided
now.

### Where it runs

The walk runs on the linked HIR, in `hir::link`, after `link_generated` and
`lower_prelude`. The `Database` records the items it drops, and `defs_iter` skips them.
The checker and both generators then see only what is kept, without changes of their
own. Checking is 75% of the cost, so this gets most of the gain.

Lowering the unreached items and then dropping them still costs the 15% for linking
and the 10% for parsing. A later step can walk each module's syntax before lowering,
following the same edges by name through the module's own scope, and lower only what's
reached. The standard library's parse of each module can also be cached once per process
(the language server reparses the same module text on every change). Both are worth
doing only once the first step is measured.

### What doesn't change

- **Diagnostics.** A module's unreached item could only produce a mistake that is the
  module's own, which the program's check doesn't report. A mistake a program's call
  leads into is found when the call is checked, as now, because the callee is reached.
- **Exports.** Whether `use http::{ Server }` names a public item is decided from the
  module's exports, before linking, as now.
- **The standard library's own tests.** `check_stdlib_module` checks a module with
  nothing pruned: there's no program, so every item is a root.
- **A project's own modules.** Each is still checked on its own with nothing pruned, so
  their mistakes are reported. Only the modules linked into another module's check are
  pruned.
- **The language server.** Hover and go-to-definition work on the program's own
  expressions, which are all kept.

### Making sure nothing changes

Pruning should only make the compiler faster and its output smaller. The check for that
is the corpus used for the performance work so far: `tests/programs`, `tests/projects`,
`tests/random` and `examples`, about 200 programs. For each one, compare against the
compiler without pruning:

- Diagnostics are the same, in the same order.
- The JavaScript output runs the same.
- Programs built with LLVM give the same output.

A debug-only switch (an environment variable read by `link`) that turns pruning off
makes this a test, not a one-off check.

## Steps

1. **The walk and the switch.** Add reachability in `hir::link`, `defs_iter` skipping
   dropped items, and the switch that turns pruning off. Compare the corpus with pruning
   on and off.
2. **Measure.** Compare instruction counts for `api-server`, a `use http` program and a
   `use json` program, and the size of their JavaScript output. Note the results here.
3. **Emitted output.** Check that the JavaScript generator emits only kept items, which
   should follow from step 1 alone, and that point 7 of `modules.md` holds.
4. **Prune before lowering**, if linking and parsing are then a large share of what's left.

## Open questions

- **Methods called by name on an unknown type.** A call that's dispatched at run time
  (the receiver's type is a trait or a union) is the reason impls are kept whole. Is
  there a case where the walk misses an impl the dispatcher needs? For example, an impl
  of a prelude trait for a module's private struct that's only ever seen through the
  trait. Keeping the impl whenever its type is kept covers that, because the program
  can't get such a value without something constructing it. That needs a test.
- **Module-level functions passed as values.** `let handler = http/__route` and a
  function in an object or array are references like any other, so they're followed. A
  function name built at run time can't exist in duckstruct, so nothing is lost there.
  Is there any other way code names an item that the walk doesn't see?
- **Blocking versions.** The JavaScript generator emits `sync` versions of what `sync`
  calls (`generate_wanted`). These come from kept items' calls, so they should follow,
  but this is checked in step 3.
