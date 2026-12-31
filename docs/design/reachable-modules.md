# Checking only what a program reaches

Status: built.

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
  compiled to 42 KB of JavaScript: all 46 of `json`'s functions, though nothing calls
  `parse`. Point 7 of `modules.md`, "only what's used is emitted", wasn't true for
  JavaScript. (LLVM already emitted only the functions that are called, since it
  generates each one for the types it's called with.)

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

The walk runs on the linked HIR, after `link_generated` and `lower_prelude`:
`Database::keep_reached` (`crates/hir/src/reach.rs`), which `compile`'s
`check_linked_module` calls after `hir::link`. It removes the items it drops from the
database's statements. The checker and both generators then see only what is kept,
without changes of their own. Checking is 75% of the cost, so this gets most of the
gain.

After renaming, each module item's name has a `/` (`http/__parse_head`), and every
reference to it uses that name. The program's own items and the prelude's never have
one. So the walk follows names: it doesn't track local scopes, and a local name that
happens to be a module item's only keeps more.

One thing outside the checker did depend on what was linked. A native program that uses
a module that uses `net` (`http`'s `url_encode`) was always linked with the `net`
runtime (`net.c`). That runtime calls back into the program (`ds_net_finish`,
`ds_net_block`), which the program only defines when it waits on a socket or a timer.
Before, `http`'s async functions were always generated, so they were always defined.
Now the generator says whether it defined them (`Needs::net`), and `net.c` is linked
only then.

### Before lowering

Lowering the unreached items only to drop them was most of what a small program cost:
`use http::{ Server }` with `print(1)` spent 36M of its 63M instructions linking. So a
coarser walk runs first, on the modules' syntax (`crates/hir/src/prune.rs`), and
`hir::link_reached` lowers only the items it keeps. `keep_reached` then runs as before
on what was lowered, and leaves out the rest.

Nothing is renamed yet, so this walk reads names as they're written, and keeps whatever
it can't tell about:

- Every name in a kept item counts, wherever it's written: a local variable or a field
  named like an item keeps the item. A name right after a `.` is a field or a method,
  and doesn't count.
- A name is the module's own item, or what its `use`s import by that name. A path
  (`json::parse`, `root::lib::shapes::ring`) is a module's item, as the linker's
  `Renamer` reads it.
- What a module runs when it starts is kept, as is an `impl` for a type that isn't the
  module's own, and an item named like one of the prelude's (it takes the prelude's
  place).
- But an `impl` of the module's own trait for a type that isn't its own (`math`'s
  `impl Math for number`) is kept only once a kept item names the trait, or calls a method
  of one of the trait's names after a `.` (`x.sqrt()`). The walk doesn't know which impl a
  method call reaches, so any call of that name keeps it. Before, `use math::{ pi }`
  compiled to 30 KB of JavaScript, all of the `Math` methods, and `random`, once it used
  `math` for `normal`, cost every program that used `random` or `crypto` the same. Now
  they're 190 bytes and what `random` uses. A program that calls one `Math` method still
  keeps the whole impl, and the checker checks all of it, which is little: it's what lets
  an error list the methods there are. The generated code hasn't the rest (see "Methods
  one by one in JavaScript").
- An `impl` of a type's own functions and methods (`impl DataFrame { .. }`) is kept once its type is and a kept item has the name of one of
  them in it, wherever. So a type with many can have them in blocks by what they're for, and a program pays for those it uses. A block with a `close`, `message`
  or `to_string` always stays with its type, as the compiler calls those where they aren't written. What's left out is noted (`Database::left_out`), for
  the messages that list what a type has.
- `json` and `sqlite` are kept whole once a kept statement names a method the linker
  writes functions for (`Shape::from_json`, `Row::from_row`): those functions use the
  modules' items by name.

An item that isn't lowered is still in its module's exports, so `use`s find it, and
`Private` and `NotFound` are reported as before. Its name is still renamed to its
qualified name in the module's code too. So if the walk ever missed a reference, the
check would say the item isn't defined, rather than the name meaning something else.

The walk reads each statement's tokens from the syntax tree's underlying ("green") data,
not through rowan's cursors: a cursor for each node made the walk cost 19M, more than
it saved for `api-server`. It costs about 6M now.

Parsing is left: each standard library module is still parsed whole. Its parse could be
cached once per process for the language server, which parses the same module text
again on every change.

### What doesn't change

- **Diagnostics.** A module's unreached item could only produce a mistake that is the
  module's own, which the program's check doesn't report. A mistake a program's call
  leads into is found when the call is checked, as now, because the callee is reached.
- **Exports.** Whether `use http::{ Server }` names a public item is decided from the
  module's exports, before linking, as now.
- **The standard library's own tests.** `check_stdlib_module` checks a module with
  nothing pruned: there's no program, so every item is a root.
- **A project's own modules.** (Now what's pruned is checked at the same time, for whether anything is wrong with it:
  [modules-at-once.md](modules-at-once.md).) Each is still checked on its own with nothing pruned, so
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

Setting `DS_KEEP_UNREACHED` turns pruning off, for this comparison.

When built, with that comparison:

- All 215 `.ds` files in those folders (and a few edge cases) give the same `ds check`
  output, the same compile output, and the same output when the JavaScript runs.
- `reading-a-file` prints the same, and `api-server` answers the requests in
  `examples/README.md` the same.
- One line of the LLVM memory snapshot changed: `own_file_error` allocates 48 bytes
  more (1672, from 1624), in the same 26 allocations. The IR before optimization is the
  same apart from the order of functions and the numbers of layouts. What changes is the
  coroutine frame LLVM lays out for `http/__request`. So this comes from the optimizer
  seeing the functions in another order, not from anything the program does.

### Methods one by one in JavaScript

LLVM's code only ever had what's called. JavaScript's had each method of a kept impl, as each
was registered with the trait runtime, which finds the method of a value whose type isn't known
until the program runs, and with them every function they call. `(2).sqrt()` was 43 KB, and
each method added to `math` would have made every program that uses it larger.

Two things changed in the generator (`crates/codegen/src/js/mod.rs`):

- A linked module's method, from a trait of the module's or a type's own, is registered only if a method of its name is
  called on a value of a type that isn't known, or its trait is asked about (`x is Math`).
- A linked module's function is written only once something else that's written has its name in
  it. It reads the names in the JavaScript itself, so it can't miss one, though a string with such a
  name in it keeps the function too.

`(2).sqrt()` is 8 KB now. That was first done for built-in types only. With the methods of a module's structs and enums,
a program that decodes JSON is 26 KB smaller (`Json`'s methods), and the test programs' JavaScript 15% smaller in all.

## Steps

1. **The walk and the switch.** `Database::keep_reached`, called after linking, and
   `DS_KEEP_UNREACHED` to turn it off. The corpus compares the same with it on and off
   (above).
2. **Measure.** Instructions to compile (`ds compile`, JavaScript), before and after:

   | Program                            | Everything kept | Reached only |
   | ---------------------------------- | --------------: | -----------: |
   | `examples/api-server`              |            314M |         205M |
   | `use http::{ Server }`, `print(1)` |            236M |          61M |
   | `use json::{ parse }`, `print(1)`  |             51M |          19M |

   The JavaScript of the `json` program went from 42 KB to 15 bytes. Across the
   corpus, JavaScript output is 5% smaller. Most programs use no module, and `http`
   and `sqlite`, the largest, compile only to native programs.
3. **Emitted output.** The JavaScript generator emits only kept items, from step 1
   alone, so point 7 of `modules.md` now holds for both backends.
4. **Prune before lowering.** Instructions to compile, before and after:

   | Program                            | Step 3 | Step 4 |
   | ---------------------------------- | -----: | -----: |
   | `examples/api-server`              |   209M |   206M |
   | an `http` server, alone            |   134M |   119M |
   | `use http::{ Server }`, `print(1)` |    63M |    33M |
   | `use json::{ parse }`, `print(1)`  |    20M |    12M |

   `api-server` gains least: it reaches most of `http`, and its `from_row` and `to_json` keep
   `json` and `sqlite` whole. The JavaScript generated is the same, apart from the
   numbers in hidden names (`__ds_match3`), which count what's lowered.

## Open questions

- **Methods called by name on an unknown type.** A call that's dispatched at run time
  (the receiver's type is a trait or a union) is the reason impls are kept whole. Is
  there a case where the walk misses an impl the dispatcher needs? For example, an impl
  of a prelude trait for a module's private struct that's only ever seen through the
  trait. Keeping the impl whenever its type is kept covers that, because the program
  can't get such a value without something constructing it.
  (`a_type_keeps_its_impls_and_variants` in `reach.rs` tests that an impl goes with its
  type.)
- **Module-level functions passed as values.** `let handler = http/__route` and a
  function in an object or array are references like any other, so they're followed. A
  function name built at run time can't exist in duckstruct, so nothing is lost there.
  Is there any other way code names an item that the walk doesn't see?
- **Blocking versions.** The JavaScript generator emits `sync` versions of what `sync`
  calls (`generate_wanted`). These come from kept items' calls, so they follow. The
  corpus' programs that use `sync` compare the same.
