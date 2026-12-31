# Modules: linking

Status: done (steps 1 to 7). The Modules and Imports page describes it for users.
- Errors can point into other files.
- The linker, `hir::link`.
- The checker on linked programs, `compile::check_linked`. Errors in module code are
  reported at the program's call, with the calls on the way.
- Both backends compile the one linked program. Each module is loaded once and has one
  name in it: the path that first named it (`shapes`), or its path from the project
  root (or the entry's directory) when that's taken (`geometry::shapes`). Each file's
  `use` paths are mapped to those names, since a path means the module beside the file.
  What's wrong in a module is said by a check of it on its own, linked with the modules it uses, so its own
  mistakes are reported once, against it. The program's check finds out which modules need one
  ([modules-at-once.md](modules-at-once.md)). (Not the standard library's, which are the same
  in every program: the `duckstruct-std` tests check those.)
- A trait method can be called where its trait is in scope: the file's own traits, the
  prelude's, and those it imports (`type::trait_not_in_scope` otherwise, naming the
  import to add). Two traits in scope giving a type the same method is an error at the
  call (`type::method_clash`). A call the checker resolves to a trait but whose impl is
  picked when the program runs (an enum's variants, a trait-typed parameter) is
  dispatched within that trait on both backends. A call on a value whose type nothing
  says is still dispatched by the method's name alone.
- The language server and `ds check --json` check the open file linked with its
  modules (`compile::check_file`). An error in a module's code shows at the file's call,
  with related locations in the module; a module that can't be loaded is an error on
  its `use`. Hover shows an imported item with the module it's from and its types by
  their own names; hover and go to definition work on method calls, going to the impl's
  method in whichever file it's in.
- Left over: the checker still threads the old per-module `ModuleMap` through its
  functions, though nothing passes one any more.

## Goal

A module's functions, values, types, traits and `impl`s work in the files that use it,
the same on both backends:

```duckstruct
// lib/shapes.ds
pub struct Circle { r: number }
pub trait Area { f area(self) }
impl Area for Circle { f area(self) = self.r * self.r * 3 }
f square(x) = x * x
pub f ring(outer, inner) = square(outer) - square(inner)

// src/main.ds
use root::lib::shapes::{ Circle, Area, ring }
print(Circle { r: 2 }.area())   // 12, worked out when compiling
print(ring(3, 2))               // 5
```

Today:

- the `area` call is an error, because `impl`s don't cross modules;
- `ring(3, 2)` is typed only from `ring`'s signature, so it isn't worked out when
  compiling;
- LLVM refuses projects with their own modules ("does not support multi-module projects
  yet"). It accepts standard library modules only because their functions are built-ins
  it links by name.

## Why linking happens before checking

duckstruct can't compile a module once and link the result in, the way C or Rust does.
An unannotated function is checked again at every call with that call's argument types,
and LLVM compiles one version of it per combination of argument kinds (see
[generics.md](generics.md)). Which versions `ring` needs depends on the files that call
it. So linking has to happen *before* checking: each program is checked and compiled as
one whole, with the items it uses from its modules.

The prelude already works this way. Its source is lowered into every program before
checking (`hir::prelude`), which is why `Search`'s `impl` for arrays works everywhere,
on both backends, and is worked out when compiling.

## Design

1. **Each module is still checked on its own, for its own errors.** A mistake in
   `lib/shapes.ds` is reported once, against that file, as now. (Since [modules-at-once.md](modules-at-once.md), only one that
   may have some.)
2. **The linker lowers a program's modules into its HIR.** Before the program is checked,
   each module it uses (and the modules those use) is lowered into the program's own HIR
   database.
3. **Qualified internal names.** A module's items are given qualified internal names,
   such as `lib/shapes/square`. The separator is `/`, not `::`: nobody can write a `/` in
   a name, and the checker already splits names on `::` to find an enum from its variant
   (`lib/shapes/Shape::Circle` is a variant of `lib/shapes/Shape`). A renaming pass, aware of local bindings, rewrites the
   module's references to its own items, so a local `x` that shadows a top-level `x`
   stays as it is. `use` binds the short name to the qualified one.
   - Names in messages and output show the item's own name (`Circle`, `square`), not the
     qualified one.
   - Two modules can each have a private `square` without clashing.
4. **Privacy is checked at `use`.** Only `pub` items can be imported, as now. A module's
   private items are linked in when its public items use them, but nothing outside the
   module can name them.
5. **`impl`s come with their trait.** A module's `impl`s are linked into a program with
   the rest of the module. Their methods can be called where the trait is in scope: the
   trait has been imported, or it's a prelude trait. This is Rust's rule. If two traits
   in scope give the same type the same method name, calling it is an error.
6. **Errors caused by a call point at the call.** If a call gives a module's function an
   argument its body can't use, the error is reported at the call. A note points to the
   line in the module that failed. This needs spans that know their file, which is the
   groundwork step below.
7. **Only what's used is emitted.** The program is generated as a single program, so
   items nothing reaches aren't emitted.
   - JavaScript output changes shape: one program instead of one block per module with
     `__module__` prefixes.
   - LLVM gets multi-module projects.
   - The standard library's built-ins (`file`'s reading and writing) stay functions each
     backend supplies.

## Steps

1. **Spans know their file.** Diagnostics can point into more than one file, and the
   error renderer, CLI and language server show each one against its own source.
2. **The linker.** It lowers modules into the program under qualified names, with the
   renaming pass, `use` bindings and the privacy check.
3. **The checker follows linked items.** Calls into modules are checked through their
   bodies instead of only their signatures, so calls with known arguments are worked out
   when compiling.
4. **Backends.**
   - JavaScript generates the one linked program.
   - LLVM drops its refusal of multi-module projects.
5. **`impl`s across modules,** with the trait-in-scope rule and the error for method
   names that clash.
6. **The language server.** Hover and go to definition work across files.
7. **Docs.** Update the Modules and imports page and add the `impl` rule.

## Open questions

- **Type names that clash.** Two modules might each define a type called `Point`, both
  of them visible to the program. Qualified names keep them apart internally, but
  messages and printed values would show `Point` for both. The program would only see
  both if it imports both, which needs an alias, so this may be rare enough to leave.
  **Fixed after:** `use module` (no list) brings in the module itself, its items written
  `module::item` (a longer path's module by its last part, `units` for `use
  geometry::units`), and `use module::{ item as other }` renames one. The linker binds
  each name to the qualified one as before: a whole module's name to its module path, and
  a renamed item's new name to the item. A path into a standard library module the file
  doesn't `use` is `module::not_used`. One into another module says nothing without a `use` of it in the
  same file, though another file of the program has one.
- **Large programs.** Programs are checked whole, so a big project's check time grows
  with everything it uses. Per-call checking already costs this within one file, but
  it's worth measuring once the standard library is larger.
