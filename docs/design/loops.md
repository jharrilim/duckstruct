# Leaving a loop early: `break`, and array methods built on it

## Goal

A `for` loop always runs to the end. Its `where` clause skips an element (like
`continue`), and `?` leaves the whole function on an error, but nothing stops a loop
once it has what it needs: the first match, whether any element passes, a limit
reached. Arrays have only `length` and `push`, so there's no `find` or `any` to do it
either.

Rather than adding those methods to each backend by hand, this adds the general
mechanism first, `break` with a value, and then writes the methods in Duckstruct with
it, in the prelude. They need no code in either backend, they test `break` on both, and
programs can add their own array methods the same way.

Guards (`docs/design/guards.md`) are separate: they end a function's body early, and
aren't allowed inside a loop.

## `break`

```duckstruct
let first_big = for x in xs |Option::None| |acc, i| if x > 100 { break Option::Some { value: x } } else { acc }
let capped = for x in xs |0| |acc, i| if acc > 1000 { break } else { acc + x }
```

1. **`break v` ends a fold, and `v` is its value.** A fold is already an expression
   whose value is its accumulator; `break v` gives it early. A plain loop's value is an
   array of its body's values (it maps), so a `break` there can't give one of its own.
2. **A bare `break` keeps the value so far**: the accumulator in a fold, the array built
   so far in a plain loop, so "stop once I have enough" is one word.
3. **It ends the innermost `for` around it, in the same function.** No labels: a nested
   loop can hand its result to the outer one as its value.
4. **Only in a loop's body.** A `break` outside any loop, in a function value inside a
   loop (it never leaves a function value, so there's no question of what it ends), or in
   a loop's iterable, starting value or `where` clause is an error.
5. **`break` is a new keyword.** No program, test or doc uses it as a name. Its value
   is the expression after it on the same line; a `{` there is a value only when it
   starts an object (`break { found: x }`), so in `where break { x }` the block is the
   loop's body.

### Types

6. **A new type, `never`, for an expression that doesn't finish**: a `break`. It joins
   with anything to that thing, so `if c { break v } else { acc }` has `acc`'s type. It
   appears in messages only where nothing else would make sense ("this `if` never gives a
   value"). `?` and a program-ending top-level `?` could use it later; they don't need to.
7. **The loop's type is the union of its normal value and every `break` value.** A fold's
   rule stays: the body's type (without the `never` from its breaks) must be its starting
   value's.
8. **Loops worked out at compile time stop at a `break`.** The checker types a loop over
   a constant array element by element. An iteration whose body is known to `break` (its
   type is `never`, with the condition before it known) ends that: the loop's type is the
   break's value, and the rest of the array isn't looked at. An iteration that might
   break, depending on something not known until run time, makes the loop's type the
   union in decision 7, as for any loop not worked out at compile time.

   A constant array is one whose type lists its elements: written in the loop, or reached
   through a variable or parameter (`let xs = [3, 12, 40]`, then `xs.any(big)`). The
   element-by-element passes only work out types, and don't warn: a warning about one
   element (`x == "a"` is always false for `true`) isn't true of the loop, which is
   checked for all of them at once.

   Each element is another check of the body, calls in it included, and loops nest: two
   over 64 elements, in a function called for a few constant arrays, would be tens of
   thousands of checks for one statement. So a top-level statement works out loops
   element by element only while it has checked no more than 4,096 bodies, each element
   counted as one; past that, a loop's type is the one its body gives for any element,
   as for an array that isn't constant.

### Backends

9. **JavaScript: a thrown object, as for `?`.** A loop's body is generated inside nested
   functions (blocks and `match`es are functions of their own), so a JavaScript `break`
   can't reach it. `?` already escapes these by throwing `{ __ds_bail: value }`, caught
   by its function; `break` throws `{ __ds_break: true, value }`, caught by its loop and
   rethrown by anything else. No id is needed: a `break` ends the innermost loop, whose
   `catch` is the first one the throw reaches. A bare `break` throws no `value`, and the
   loop gives its value so far. It's slower than a JavaScript `break`, but happens at
   most once per loop.
10. **LLVM: a jump to the loop's exit.** The loop already ends in an exit block that takes
    its value as a block parameter, so `break v` is `jump exit(v)`, and lowering goes on in
    a fresh block nothing jumps to. The ownership pass places drops from liveness on the
    control-flow graph and gives each branch edge a block of its own, so what the loop
    holds is released on the `break` edge with no new reference-counting code; the
    memory snapshot (`live=0`) checks it. A `break` in an async function's loop is a jump
    within its coroutine like any other. The loop's value may be a union of its normal
    value's kind and its `break`s' (`Option::None` and `Option::Some`); a function version
    returns that union, and a call the checker worked out to one member (a loop over
    constant elements) is narrowed to it, since other calls with the same argument kinds
    share the version.

## `while`

`while condition |init| |state| body` is a fold with no array: the state starts as
`init`, and while `condition` holds (reading the state, named after it), the body's
value replaces it. `while condition body` has no state and gives nothing; with no way
to give a name a new value, it's for loops driven by what they do (`while true` and a
`break`, or a condition calling a function).

- **Never worked out while checking.** A `for` loop over known elements is run by the
  checker, since it ends. A `while` loop may not, so the checker checks the condition
  and body once, with the state's value unknown (`TyCheck::infer_while`). It isn't
  pure (`purity.rs`), so nothing folds it away.
- **The state's type** is the starting value's, without its value, then what the body
  gives where that's more: `|[]|` with `xs.push(1)` is `[number]`, and from one variant
  of an enum, the enum. So is a state known to be some of an enum's variants (a parameter
  declared as the enum, given one or another), or with that in a part of it, once the body
  gives a variant that isn't among them (`TyCheck::grown`, for folds too). And a state that's
  declared to be more than it's known to be (`x: i32 | string`, given `1`) is all of that
  once the body gives another of them (`TyCheck::start_held`). An object keeps its fields,
  and each its type (`TyCheck::parts_fit`). The body is checked again with what's learned (at most a few
  times, keeping only the last check's errors). `break` values end the loop, so they
  add to its type, not the state's.
- **JavaScript:** a `while (true)` in a function, naming the state afresh each time round
  (`const n = __ds_state`), so a function made in the body keeps that round's value.
  `break` is the thrown object a `for` loop catches, and pushes onto the state append in
  place, as in a fold.
- **LLVM:** a header block taking the state as its parameter, branching on the condition
  to the body (which jumps back with the new state) or to the exit, as `for` without
  the index.

## Loops of known length, on LLVM

Most `for` loops go round a number of times known before they start, and one that gives an
array (with no `where`, accumulator or `break`) gives exactly that many elements. LLVM can
work on several numbers at once in such a loop (vectorize it), but only if the loop is
plain, which lowering sees to (`mir/lower.rs`):

- **A range written in the loop is counted.** `for i in 0..n` doesn't make an array of the
  numbers first. The counter is an integer (`Elements::Counted`), and the number the body
  sees is made from it. The range has to start at a whole number the compiler can see is
  one (`Lowerer::whole`): a constant, a length, a loop's counter, or one of those plus or
  minus another, as in `for j in i + 1..n`. From any other start the numbers are made one
  from another, `x + 1`, which rounds differently from `start + i`, so that range is still an
  array, as is one that isn't written in the loop (`let r = 0..n`).
- **A counter stays an integer as an index.** `xs[i]`, and `xs[i - 1]`, are one integer
  comparison with the length (`Op::IntWithin`). Other numbers are checked to be in range
  and whole as floats. LLVM can move the integer one out of the loop.
- **The array a loop gives is made its whole size** (`Op::ArrayReserve`) and each element
  stored in its place (`Op::ArrayInit`), where `.push` checks every time whether the array is
  shared or full. A loop that may `break` still pushes, as it can end long before. A `?` in
  the body can leave the array partly written, so where its elements are counted, its
  header says how many are there to be released.

`loops_over_numbers_are_vectorized` (`tests/programs.rs`) checks that LLVM does.

**Sums aren't vectorized.** Adding several numbers at once adds them in another order, which
rounds differently, and a fold gives the same number on both backends and in the checker.
A method that defines its own order (`sum`, say) could be.

## Array methods in the prelude

11. **`impl ... for array`.** An `impl` names its type with an identifier
    (`impl Describe for number`); `array` becomes the name for arrays there, as it is in
    `match` cases (`array xs`). It parses already; the checker needs to look up
    an array's methods in such impls, after the built-in `length` and `push`. Programs can
    use it too.
12. **The methods are written in Duckstruct**, without annotations: a call is checked
    against the body with that call's types, so `xs.find(f(x) = x > 2)` on numbers gives
    `Option<number>`, and a call on a constant array may be worked out at compile time.

```duckstruct
trait Search {
  f find(self, keep)
  f any(self, test)
  f all(self, test)
  f position(self, keep)
}
impl Search for array {
  f find(self, keep) =
    for x in self |Option::None| |acc, i| if keep(x) { break Option::Some { value: x } } else { acc }
  f any(self, test) = for x in self |false| |acc, i| if test(x) { break true } else { acc }
  f all(self, test) = for x in self |true| |acc, i| if test(x) { acc } else { break false }
  f position(self, keep) =
    for x in self |Option::None| |acc, i| if keep(x) { break Option::Some { value: i } } else { acc }
}
```

13. **The trait is the prelude's**, always there like `Option` and `Error`. A program
    that defines its own `Search` keeps its own (as for the other prelude items), and its
    arrays then don't have these methods unless it implements them. The same goes for a
    program that defines its own `Option`: the methods give the prelude's, and the
    prelude is checked before the program's own definitions (`prelude::USES` lists what
    each prelude item is written with).
14. **Only what's used is generated.** A call on a value known to be an array calls the
    method directly. JavaScript registers a prelude trait and its impls with the trait
    runtime only when a call dispatched at run time (on an unannotated parameter, say)
    or an `is` test needs them, so other programs' output doesn't grow. LLVM lowers a
    function only where it's called.

## Questions to settle

- **`break` in a plain loop's value.** Settled later: a plain loop maps, giving an
  array of its body's values, so its `break` is bare and ends it with the array so far.
  A loop that ends with a value of its own is a fold, `|Option::None|` saying "found or
  not". (This first said a plain loop gave its last body value, a misreading of the
  rule that a block's value is its last expression.)
- **Should the prelude trait have a visible name?** It shows in messages ("`[number]`
  has no method `find`" doesn't need it, but a clash would). Recommended: `Search`, as
  above, so a program can name it.
- **More methods.** `map` and `filter` are already a loop each
  (`for x in xs |[]| |acc, i| acc.push(f(x))`, and `where`); `take_while`, `first` and
  `last` are small. Recommended: the four above, then add methods as programs need them.

## Steps

1. `never`, and `break` through the parser (with parser tests in
   `crates/parser/src/lib.rs`, and the tree-sitter grammar), HIR and the type checker,
   including compile-time loops (decision 8) and the errors in decision 4.
2. Both backends; a program (`tests/programs/loop_break.ds`) run on both, with a
   `break` from a fold, from a plain loop, from a nested loop, in an async function and
   with counted values in flight (the memory snapshot).
3. `impl ... for array`, and the `Search` methods in the prelude; a program using each,
   on constant and run-time arrays; error snapshots; docs (`break` in the syntax page's
   loops section, the methods in core types).
