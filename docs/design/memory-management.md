# Automatic memory management for the LLVM backend

Status: done (stages 1 to 7). Everything the LLVM backend allocates is freed, `.push`
and string `+` update in place when nothing else holds the value, and parameters a
function only reads are borrowed, so calls to it count nothing.

## Goal

Free every heap allocation the LLVM backend makes, deterministically and without a
garbage collector, and turn duckstruct's immutable updates (`.push`, string `+`) into
in-place updates when nothing else can see the value.

The approach is compile-time reference counting in the style of Perceus (Koka) and
Lean 4: the compiler inserts reference-count increments (`dup`) and decrements (`drop`)
where values are copied and last used, and generates type-specific release code.

## Why this fits duckstruct

- **No cycles.** The language has no mutation: `=` only appears in `let` and
  `f name() = ...`, fields can't be reassigned, and `.push` returns a new array. A value
  can only refer to values that existed before it, so reference cycles can't form and
  plain reference counting frees everything. No cycle collector, no tracing pauses.
- **Exact layouts at compile time.** Functions are compiled once per combination of
  argument kinds, so every value in compiled code has a known kind (number, string,
  `Array(elem)`, `Object(shape)`, `Func(shape)`). `dup`/`drop` can be generated per kind,
  with no runtime type tags and no conservative scanning.
- **Single-assignment, expression-shaped bodies.** `let`s are never reassigned and bodies
  are expression trees, so where each value is last used can be computed statically.
- **Reuse.** When a value's count is 1 at an update, no one else can observe it, so the
  update can happen in place. `for x in xs |[]| |acc, i| acc.push(x)` is O(n²) today
  (every push copies); with reuse it becomes amortized O(n), with immutable semantics
  unchanged.

## What is on the heap today

| Value | Allocated by | Notes |
|---|---|---|
| String from `+` | `strings.rs` (`malloc`, `strcpy`, `strcat`) | |
| String from `file::read` | `stdlib.rs` (`add_file_read_implementation`) | |
| String literal | private global (`llvm_nul_terminated_string_literal`) | static, must never be freed |
| Array buffer | `array.rs` (`build_array`, `array_push`) | `[]` has a null buffer |
| Object, closure | not heap: by-value LLVM structs | contain heap pointers in fields/captures |
| Box (a struct that holds itself) | `MakeBox` in `mir/emit.rs` (`ds_alloc_rc`) | holds the struct's by-value object |

Numbers and booleans are plain values.

## Design

### Runtime representation

- **Heap header.** Every string and array buffer starts with a header
  `{ i64 count, i64 length, i64 capacity }`; pointers in values point just past it, so
  strings stay valid C strings for `printf`/libc. (Decided in
  [mid-level-ir.md](mid-level-ir.md#decisions): the capacity enables in-place updates,
  and the length saves scanning strings with `strlen`.) A string can hold a NUL of its
  own (`"\0"`), so the runtime reads strings by that length: comparing with `memcmp`,
  searching with `memmem`, printing with `write` when there's a NUL inside.
  - Count `>= 1`: live, owned by that many references.
  - A reserved value (e.g. `i64::MIN`): **static**. `dup`/`drop` leave it alone. String
    literals become globals with a static header followed by the characters, and the
    value points at the characters.
  - `dup`/`drop` of a null pointer do nothing (a global before it's set, `[]`).
- **Arrays** stay `{ ptr data, i64 len }` values; `data` points past the header of a
  buffer with room for `capacity` elements. Copying an array value shares the buffer, so
  the count lives on the buffer. `[]` keeps a null `data` (nothing to count).
- **Objects and closures** stay by-value structs. They have no count of their own;
  copying one means `dup`-ing its pointer fields (captures), dropping one means
  `drop`-ing them.
- **Boxes.** An instance of a struct that holds itself through its fields' types
  (`List::Cons { tail: List }`, `Json::Array { items: [Json] }`) can nest to a depth only
  known when the program runs, which no by-value layout can hold. Its value is a pointer
  to a counted block holding the struct's object (`Kind::Boxed`), so a field of the same
  type is a pointer. Every instance of such a struct is boxed, whatever its depth; reading
  a field loads the object first (`Unbox`), and type tests, patterns and trait calls look
  through the box to the struct in it. Two boxes are `==` when what they hold is.
  A struct can hold itself inside another type's argument (`next: Option<Node>`), which
  counts too. (**Fixed after:** it didn't, so such a struct had no kind of its own, and a
  recursive function giving one, as `Node::decode` is, didn't build.) One whose argument
  grows each time (`next: P<[T]>`) would need boxes without end, so after a few it's left
  without a kind, and its values' own decide.

### `dup` and `drop` per kind

Generated on demand, one LLVM function per kind (like function versions), called from
compiled code. Numbers and booleans need nothing.

| Kind | `dup` | `drop` |
|---|---|---|
| `Str` | count += 1 (unless static) | count -= 1; at 0, `free` |
| `Array(elem)` | count += 1 on the buffer | count -= 1; at 0, `drop` each of `len` elements (if `elem` needs it), then `free` |
| `Object(shape)` | `dup` each field that needs it | `drop` each field |
| `Func(shape)` | `dup` each capture | `drop` each capture |
| `Boxed(id)` | count += 1 | count -= 1; at 0, `drop` the object it holds, then `free` |

Counts are plain loads and stores, but in a program that starts threads: those share values, so
there every count is changed atomically ([sharing.md](sharing.md)).

### Ownership rules

Every expression produces an **owned** reference (+1) that its consumer must use up.

- **Variables** (`let`, parameters, loop bindings) own their value. A use that is the
  variable's **last use** on its path moves it; any earlier use `dup`s. A variable never
  used again is dropped where it goes out of scope, and a branch that doesn't use a
  variable the other branch moves drops it at its start.
- **Function parameters** are owned by the callee (Perceus), unless *borrowed* (Lean 4):
  ones only read and never stored, returned or captured, where the caller keeps
  ownership and nothing is counted (stage 6).
- **What's read out of a borrowed parameter** is *lent* where it's only read itself, at any depth, so it
  isn't counted either (stage 6).
- **Closure captures** are owned by the closure value, if it's kept. Creating one moves or
  `dup`s each captured variable. One that's only borrowed owns nothing: what it captured
  counts as used wherever it is (`Views` in `ownership.rs`, [sharing.md](sharing.md)).
  Calling a closure borrows its captures struct when the body only reads captures (the
  struct is the version's first parameter, so this is borrowed-parameter inference); the
  body `dup`s anything it moves out of it.
- **Loops:** the iterable is borrowed for the loop; each element is `dup`ed when bound
  (or borrowed, if the body never moves it). Outer variables used in the body are never
  a last use inside the body (it repeats), so they're `dup`ed there and dropped after the
  loop if this was their last use. The accumulator is moved into each iteration and the
  body's result is moved back into the slot.
- **Globals** are owned by the program and never dropped. One that's only set once is *lent* to whatever
  reads it, so it isn't counted; one that's set again (a test's `with let`) is `dup`ed.

How each operation treats its operands:

| Operation | Operands | Result |
|---|---|---|
| `print(x)` | borrows | — |
| string `==`, `<`, ... | borrow both | number/bool |
| string `a + b` | consumes `a` (reused in place if unique and big enough), borrows `b` | owned |
| `xs.length()` | borrows | number |
| `xs.push(v)` | consumes `xs` (reused in place if unique and `len < cap`), consumes `v` | owned |
| `xs.set(i, v)` | consumes `xs` (reused in place if unique: see [array-set.md](array-set.md)), consumes `v` | owned |
| `o.field` | borrows `o`, `dup`s the field unless it's lent | owned, or lent |
| array / object literal | consumes elements / fields | owned |
| user function call | consumes arguments for owned parameters, borrows them for borrowed ones | owned |

### The ownership pass

A pass over a function's typed body, before codegen. Its results depend only on the
body's shape, not on argument kinds, so they're computed once per function definition
and shared by all its versions. Codegen then emits `dup`/`drop` for kinds that need them
(no-ops for numbers and booleans).

It computes, for each variable use, whether it's a last use, and for each branch, block
end and loop exit, which variables to drop there. It walks the body backwards, keeping
the set of variables still live afterwards, the standard liveness formulation:

- A use is a last use if the variable isn't live after it.
- In `if`/`else`, variables live into one branch but not the other are dropped at the
  start of the other.
- At the end of a block, its `let`s that aren't live afterwards are dropped (normally
  they were moved by their last use already).

It runs on the [mid-level IR](mid-level-ir.md), where every value is an SSA variable and
control flow is explicit blocks, so liveness is the standard per-block analysis and every
use is already distinct. (Run on the typed HIR, it would first have needed a separate node
for each use of a parameter: every reference to a parameter shares one
`FunctionParameter` node there.)

### Interactions to handle

- **Constant folding** replaces pure expressions with literals: those are static, so
  nothing to count.
- **Versions lowered twice** (a recursive function whose return kind is learned from its
  body) get their `dup`/`drop` from the ownership pass, which runs on the final lowering
  only.
- **Short-circuit `&&`/`||`, `where`, and early-exit paths** each need their own drops,
  like `if`/`else` branches.
- **`main`'s top-level `let`s** are globals (never dropped); top-level expressions' results
  are dropped after evaluation.

## Stages

Each stage ends with all host and Docker LLVM tests passing and adds its own tests.

1. **Leak counting.** Done. Every allocation goes through the runtime's `ds_alloc` (and
   every free will go through `ds_free`), generated in `llvm/runtime.rs`. With the memory
   report on (`LlvmGenerator::with_memory_report`, `Compiler::with_memory_report`), they
   count, and the program prints `ds-memory: live=... allocations=... bytes=...` to stderr
   at exit. The measuring sticks, as snapshots rather than tests expected to fail:
   - `programs_llvm` (`tests/programs.rs`) records every program's counts, in the
     `programs_llvm_memory` snapshot. Today
     nothing is freed, so `live` equals `allocations` everywhere; each later stage should
     lower `live` in this snapshot, until it's 0.
   - `llvm_push_loop_copies_the_whole_array_each_time` records the bytes a loop pushing n
     numbers allocates (bytes rather than time, which is deterministic): quadratic today,
     linear after stage 5.
2. **The mid-level IR**, following [mid-level-ir.md](mid-level-ir.md). Done: the LLVM
   backend goes through it.
3. **Headers, `dup`/`drop` and the ownership pass for strings and arrays.** Done.
   - Strings, array buffers and `read` results are counted blocks from the runtime's
     `ds_alloc_rc`; string literals (and `read`'s failure result) are static blocks.
   - `dup`/`drop` per kind are generated in `llvm/rc.rs`.
   - The ownership pass (`llvm/mir/ownership.rs`) runs on every function after lowering.
     It first splits branch edges so no branch passes block arguments and every branch
     target has one predecessor, giving each edge a block to drop in.
   - Until reuse (stage 5), `+` borrows both operands and `.push` borrows the array
     (`dup`ing the elements it copies into the new buffer) instead of consuming them.
   - Objects and function values weren't counted yet in this stage: reading a field or
     capture `dup`ed it, and dropping one did nothing, so what they held leaked instead of
     being freed while still in use.
   - In memory-report mode, `main` drops the globals before reporting, so `live` counts
     only leaks. `llvm_strings_and_arrays_are_freed` checks string- and array-only
     programs (loops, branches, `&&`/`||`, `where`, destructuring, nested arrays) end
     with nothing live.
4. **Objects and closures.** Done. An object or function value is counted when it holds
   something counted (`LlvmGenerator::is_counted`); its `dup`/`drop` `dup`/`drop` each
   counted field or capture. The ownership pass takes which kinds are counted from the
   generator. Every LLVM test program (`run_program`) and every program in
   `tests/programs` now must end with nothing live.
   - Calling a closure *consumes* its value (the version drops its captures when done),
     rather than borrowing the captures struct as planned: simpler, at the cost of a
     `dup` when the closure is called again. Borrowing can come with borrowed parameters
     (stage 6).
   - A call through a variable holding a closure calls that closure value (the type
     checker records such calls in `calls_through_variables`), so a closure is built
     once however often it's called.
5. **Reuse.** Done. `.push` and string `+` are generated helpers (`llvm/updates.rs`,
   `ds_push_<kind>` and `ds_concat`) that consume their receiver (the array, the left
   string) and take one of three paths: count 1 with room, write in place; count 1 and
   full, grow the block to double its capacity with the runtime's `ds_realloc` (which may
   move it), then write; shared, static or null, copy (`dup`ing copied elements) and give
   up the receiver's reference. A new `[]` gets room for 4 elements on its first push. In
   the ownership pass both now consume the receiver, so a receiver still used afterwards is
   `dup`ed first and the update copies; an operand both consumed and borrowed by one
   operation (`s + s`) is `dup`ed too, so the update never changes what it reads. String
   lengths come from the header, not `strlen`. The memory report counts growth in `bytes`
   (one allocation, `live` unchanged). `llvm_push_loop_grows_in_place` shows the push loop
   at 2 allocations and linear bytes (was quadratic), and
   `llvm_updates_leave_shared_values_alone` checks shared arrays and strings are copied.
6. **Borrowed parameters.** Done. `infer_borrowed` (in `ownership.rs`) decides, for every
   function version in the program at once, which counted parameters are borrowed: those
   no use consumes (by the same operand roles the pass uses; returning a value or passing
   it to a join consumes it). A parameter passed to a call consumes it only when the
   callee's parameter is owned, so this is a fixpoint: start with every counted parameter
   borrowed and mark one owned when a use consumes it, until nothing changes (recursion
   settles this way). In the pass, a call borrows the arguments of borrowed parameters,
   and a function's borrowed parameters count as live throughout, so it never drops them
   (and would `dup` one for a consuming use, though by construction there are none). Every
   call is a direct call to a known version (calls through function values included), so
   the whole program is visible. Closure versions take their captures struct as their
   first parameter, so a closure whose body only reads its captures borrows them, and
   calling it no longer consumes the closure value (`ownership_of_a_closure_holding_a_string`).
   `ownership_infers_borrowed_parameters` shows a recursive borrower and owned parameters.

   **What's lent.** The caller holds all of a borrowed parameter for as long as the function runs, so what's
   read out of it needs no counting, if it's only read (`lent`, in `ownership.rs`). That goes for what's
   read out of that in turn, and for the parameter of a block that's only ever given such values:
   in `1 + count(left) + count(right)`, `recursion.rs` makes the last call a loop, which goes on with
   `right`. Before, a value given to a block was always consumed, so the whole tree was owned there, and each node
   was counted up and down several times to be looked at. It's found by starting with all that
   might be lent and leaving out what turns out to be consumed, or to come from what isn't lent. Something that's
   taken out to be consumed isn't lent, nor is anything it was taken out of: an update in place needs the
   only reference.

   What a function owns itself isn't covered: in `let b = all[i]`, with `all` made in the same function,
   `b` is counted, as `all` might be updated or dropped while `b` is still read. Nor is a parameter that
   something's taken out of to be kept: it's still owned, and all that's read out of it counted.

   So is a top-level value that's only set once, as the program has it from then on: `names[i]` counts what it
   gives, if that's kept, and not `names`. That holds even where something's taken out of it to be
   consumed, as owning it wouldn't leave that with only one reference.

   **What's taken from what's dropped.** `Counting { seed: next, counts: c.counts.set(key, n) }` reads both of
   `c`'s fields, and is done with it. `counts` was `dup`ed, as `c` holds it too, and dropping `c`
   took that back, each time round a loop. Where the `dup`s are just before the `drop`, the fields are taken
   from the object instead, with neither, and only the ones that weren't read are dropped
   (`take_fields`, in `fields.rs`). It's only done just before: an update in between would find a field held
   once while the object still has it, and change it for both.

   **What a `match` takes apart.** `match place_of(id).await { Result::Ok(Option::Some(place)) => place, … }` goes
   through a task, a `Result` and an `Option`. At each, all that `place` holds was counted up, as it was to be
   kept, and then down again, as what it was in was dropped. But dropping a variant is dropping what it holds, so that `dup` and
   that `drop` are both left out (`take_whole`, in `fields.rs`). A task can be held by others. So its `drop` becomes a
   `take_result`, which asks: if it's only held here, just its block is freed, and otherwise the result is counted as before.

   For a struct with four counted fields, in a `Place` in an `Option` in a `Result` in a task, that's 519 instructions for
   a call and its `match`, which were 969. In dgit, which passes the results of most functions this way, 20% of
   what counting a history's commits took was reference counting, and then 8%.

   **On the side of an `if` that needs it.** In `if w.seen[at] { w } else { Walk { seen: w.seen.set(at, true),
   best: with(w.best, at) } }`, every field is read ahead of the `if`, so that each can be changed in place. Each was
   `dup`ed there too, and dropped again where `w` is given back as it was. Now a `dup` goes on past what only
   reads, and into both sides of a branch, to where there's a `drop` of the same value or of its object
   (`dup_late`). With the first they're both left out, and at the second the field is taken. The walk of
   `examples/vector-db`, which meets most vectors more than once, has no counting left for those it has met:
   its searches take 7 to 10% less.

   Those two took `map_text` from 0.91x to 0.85x of what it was, after what [map-speed.md](map-speed.md) did for
   the last bytes of its keys, and left 122 optimized programs 5% smaller.

   | | Before | Now | Rust |
   |---|--:|--:|--:|
   | A tree of 260,000 nodes walked 40 times | 199 ms | 90 ms | 82 ms |
   | An array of 2,000 structs read 40,000 times | 744 ms | 480 ms | |
   | `expressions` | 1,979 ms | 450 ms | 350 ms |
   | `binary_trees` | 205 ms | 153 ms | 337 ms |

   **Freeing long lists.** A list that was counted by a loop used to be freed by it, an element at a time. Now its
   owner frees it all, which would have been a call for each element, and ran out of stack at some
   hundreds of thousands. So a box's `drop` is a loop: it frees the box, drops all it held but the
   next box, and goes on with that. Where two kinds hold each other it ends with a call instead, which an
   optimized build jumps to. Other children (a tree's left side) are still calls.
7. **Small blocks.** Done. Blocks of up to 1024 bytes come from the runtime's own pool
   (`runtime::define_pool`) rather than `malloc`: `split` on a 16,000-word string spent 40%
   of its instructions in `malloc`. Blocks come in sizes of multiples of 16 bytes, and
   each has 16 bytes before it, the last 8 saying its size. (For a block of `malloc`'s,
   which bigger blocks are, how far it is from that one's start: see
   [aligned-arrays.md](aligned-arrays.md).) A freed block goes on a list of free blocks of its size, which
   the next allocation of that size takes: a few loads and stores. When the list is empty,
   a block is cut from a 64KB chunk taken from `malloc`. Chunks aren't given back, but
   their blocks are used again. The lists and the chunk being cut are thread-local, so the
   file helper thread needs no lock (a block freed on another thread joins that thread's
   lists), and are reached through `llvm.threadlocal.address`, so a coroutine doesn't keep
   one thread's address past a wait. Every block `ds_free` and `ds_realloc` are given
   comes from `ds_alloc`; nothing else may be passed to them, nor a pool block to libc's
   `free`. The pool is left out under AddressSanitizer, which sees memory used after it's
   freed only in `malloc`'s blocks. The memory report counts the same as before; bytes of
   programs with tasks can move a little, as coroutine frames are laid out around the
   code, which is different. On the 16,000-word `split`, instructions went from 7.3M to
   4.7M. `pool_sizes` (in `tests/programs`) makes, frees and grows blocks of many sizes,
   past the pool's to `malloc`'s.
8. **Fields of one object.** Done. In `Made { a: m.a.push(i), b: m.b.push(i) }`, `m` is still
   to be read for `b` when `a` is pushed to, and an object holds its fields until its own
   last use, so every push but the last copied its array: quadratic in a loop. Just before
   counting is inserted, `mir/fields.rs` reads the fields of such an object once each, all
   together, ahead of the first use: just before the first read, or, for ones read in several
   branches, where those part. The object is dropped there, and each field after its own last
   use. Objects are by-value structs that never change, so a read can move. It's
   only done where something read out of the object is consumed. An enum's payload is an
   object too, once read out of it; elements of an array aren't fields, and stay shared with
   the array. `ownership_reads_the_fields_an_update_takes_first` shows the loop, and
   `object_fields_updated` (in `tests/programs`) what it allocates.

## Testing

- **Leak checks:** the `programs_llvm_memory` snapshot (of `programs_llvm`) tracks outstanding allocations
  per program. Once stages 3 and 4 bring them to zero, every `run_program` test also
  asserts zero outstanding allocations, so the whole existing suite checks memory.
- **Use-after-free and double-free:** every program the LLVM backend tests run
  (`run_program`) is instrumented for AddressSanitizer
  (`LlvmGenerator::with_address_sanitizer`: the `asan` pass after the optimizer) and
  linked with `clang-22 -fsanitize=address` where installed (the Docker test image has
  it), so a wrong `drop` fails the test with a report. LeakSanitizer stays off; the
  memory report counts leaks. (`llvm_address_sanitizer_instruments_objects` checks the
  instrumentation is there; deliberately dropping borrowed values too early makes the
  tests fail with heap-use-after-free.) The `tests/programs` set doesn't run under it.
- **Reuse:** the push-loop snapshot (allocations and bytes, which are deterministic, rather
  than a timing test) and tests that shared arrays and strings are copied, not updated.

## Open questions

- **Strings from `file::read` failing:** today they return a pointer to an empty literal
  on failure, which must become a static string so it's never freed.
