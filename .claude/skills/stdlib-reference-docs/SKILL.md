---
name: stdlib-reference-docs
description: The shape every standard library reference page follows - overview, index, one linkable entry per function, type, method and constant in alphabetical order, then notes - and how to write and check an entry. Use when writing, restructuring or reviewing a page under site/src/content/docs/docs/reference/, documenting a new or changed std function, method, type or module, or when asked to make the reference docs consistent.
---

# Standard library reference pages

The pages in `site/src/content/docs/docs/reference/` are API reference, shaped like rustdoc,
godoc or MDN: a reader looking up one function should find it in the same place on every page,
with its signature, what it returns, when it fails, and an example. `url.md`, `random.md` and
`strings.md` are the models; read one before writing.

Reference pages are not tutorials. A walkthrough that builds something across several
functions (a server with middleware, a login, a pipeline of programs) goes in a guide under
`site/src/content/docs/guide/` (added to the sidebar's Guides group in `site/astro.config.mjs`), and the
reference links to it from **See also**. Short usage examples per entry stay on the page.

## Page shape

Sections in this order, leaving out any that would be empty:

````markdown
---
title: url                               # the module's name, or the type's ("Strings")
description: One sentence, used by search and link previews.
tableOfContents:
  maxHeadingLevel: 4                     # so methods of types (h4) are in the page's contents
---

What it's for, in one to three sentences.

```duckstruct nocheck
use url                                  # how to import it; left out for built-in types
```

**Backends:** both.                      # or: native only. See [Targets](../../cli/#targets).
<anything a reader must know before calling anything: how functions are called, async, Results>

```duckstruct
<one short example of typical use, with // result comments>
```

## Index
### Functions                            # one subsection per kind that the page has:
### Types                                # Functions, Methods, Types, Constants
### Constants                            # (and e.g. "Methods on numbers" for a related group)

## Methods                               # first, on a built-in type's page (strings, arrays, bytes, maps, sets)
## Functions                             # entries, alphabetical
## Functions on your own types           # e.g. `Type::from_json`, `Type::from_row`, when the module adds them
## Types                                 # entries, alphabetical, error types included
## Constants
## Notes                                 # rules that span several entries, as ### subsections
## See also                              # related pages and guides, as a list
````

### The index

One table per kind, headed by the kind, with the columns `Name | Description`:

```markdown
| Name | Description |
| --- | --- |
| [`parse`](#parse) | Takes a URL apart. |
```

- **Name** links to the entry. Write the bare name, without parameters.
- **Description** is the entry's first sentence, word for word. It may stop at a comma or
  colon, and it may drop the sentence's links. So keep first sentences short: put the
  qualifications in the next sentence.
- Rows are alphabetical. Types' methods aren't listed, only the types.

## Entries

Every function, method, type and constant has its own entry, so it can be linked to. An entry:

````markdown
### `parse`

```duckstruct nocheck
f parse(text: string): Result<Url, UrlError>
```

Takes a URL apart into a [`Url`](#url).          ← summary: one sentence, also the index's description

Details, as short paragraphs: how it decides, what each parameter means when
the name doesn't say, edge cases, how it compares to a neighbour.

**Errors:** when it returns `Err`, as a sentence or a list.
**Stops the program** when it does, e.g. when `n` is below 0.

```duckstruct
<example with // result comments>
```
````

- **Headings.** A function or method is `` ### `name` ``. A type is `` ### `Name` ``, and
  its methods and fields that need explaining are `` #### `Type.method` ``, so that `close`
  on two types gets two anchors (`#connectionclose`, `#listenerclose`). On a page with
  methods of another type, name it: `` ### `number.to_fixed` ``. A type's associated
  functions use `::`: `` #### `DateTime::parse` ``, `` #### `Set::of` `` (anchor `#datetimeparse`).
- **Name clashes.** Anchors ignore case, so a function and a type with the same name
  (`histogram` and `Histogram`, `info` and `Info`) would collide, and the second would get a
  fragile `-1`. Write the type's heading as `` ### `Histogram` (type) ``, anchor
  `#histogram-type`.
- **Order.** Entries are alphabetical within each section. So are the methods under a type.
- **Signature.** Each entry starts with a `duckstruct nocheck` block, in duckstruct's syntax,
  with every parameter's type and the return type. Copy it from the source (see below), not
  from memory.
  - Methods take `self`: `f slice(self, start: number): string`.
  - Generics as declared: `f choice<T>(xs: [T]): Option<T>`.
  - An optional parameter with a plain default shows it: `fill: string = " "`. When the
    default isn't a value you could write (`split` without a limit), give one line per form:
    ```
    f split(self, sep: string): [string]
    f split(self, sep: string, times: number): [string]
    ```
  - Async functions return their `Task`: `f connect(address: string): Task<Result<Connection, NetError>>`.
  - A function whose source declares no return type, because it returns no value, is written
    as the source has it (`f exit(status: number)`), and the prose says it returns nothing.
    When it returns a value the source doesn't spell out, ask the compiler with `ds ide`
    hover and write that type.
  - Function-typed parameters are written as the prelude writes them: `keep: f(T): boolean`,
    `key: f(T): K`.
  - On a built-in type's page, one line before the entries says what the generic letters
    mean ("`T` is the type of the array's elements, so `self` is a `[T]`"; maps use `K` and
    `V`). Letters only a method uses are declared on it:
    `f group_by<K>(self, key: f(T): K): Map<K, [T]>`. When `self` must be narrower, say so
    in a comment: `f join(self, sep: string): string   // self: [string]`.
  - A type's signature is its declaration, with a comment on each field that needs one. A
    type whose fields a program can't read is written `pub opaque struct File`. Internal
    `pub` helper types that a program never names get no entry.
- **Summary.** One sentence, starting with a verb: "Returns …", "Takes …", "Reads …",
  "Draws …". It must make sense in the index on its own.
- **Returns.** The signature already shows the type, so the prose says what the value means:
  "Returns where the first `t` starts, or `-1` when there's none." Say "returns", never
  "gives".
- **Failure.** `**Errors:**` lists when a `Result` is `Err` (an error type's entry lists its
  reasons or variants). `**Stops the program**` says when it ends the program instead. The
  docs say "stops the program", never "panics".
- **Example.** Add one wherever it shows something the sentence doesn't, with each line's
  output as a `// result` comment. Values that vary from run to run are written `// e.g. …`.
  Every example must compile on its own: add its `use`. Mark one that needs other files
  `nocheck`, and one that shows a compile error `fails`.
- **Links.** Link to other entries by their anchor (`[`join`](#join)`,
  `[position](#positions)`) and to other pages relatively (`../stats/#distributions`). Before
  renaming or removing a heading, search the docs and the code for links to its anchor and
  update them.

## Notes, and where things go

| What | Where |
| --- | --- |
| A rule for one item | Its entry |
| A rule shared by several (how positions are clamped, what counts as whitespace, where random bytes come from, what's built in and what's from the prelude) | A `### ` subsection of **Notes**, linked from each entry |
| A table of cases (`join`'s references, regex syntax) | The entry it belongs to, or Notes when several use it |
| A walkthrough across several items | A guide, linked from **See also** |

## Where the signatures are

- **Modules written in duckstruct:** `crates/std/ds/<module>.ds`. The `pub f` and
  `pub struct` declarations are the signatures. Error reasons are the strings in their
  `Err` values.
- **Built-in methods:** `crates/std/src/primitive_methods/{string,array,bytes,map}.rs`, in
  each `*_signature` function: the `vec![...]` is the parameters, and the last argument is
  the return type. Arguments that can be left out are described in the module's doc comment
  at the top of the file.
- **Prelude methods and functions:** `crates/hir/ds/prelude/*.ds`, the `trait` declarations
  and their `impl ... for string` (or `array`, `bytes`, `number`).
- **Native leaves (`__name`):** never documented; describe the public function that calls
  them.

## Checks

The scripts in this skill's `scripts/` folder do most of the checking. Run them from the
repository's root.

1. **Run every example and compare its output with its `// result` comments.**
   `tests/docs_examples.rs` compiles and runs them, but doesn't read the comments:
   ```bash
   cargo test --test docs_examples
   ```
   Then build `ds` (`cargo build`) and print each example next to its output, to compare by
   eye:
   ```bash
   python3 .claude/skills/stdlib-reference-docs/scripts/run_examples.py site/src/content/docs/docs/reference/url.md
   ```
   It compiles to JavaScript. Native-only modules (`file`, `os`, `net`, `http`, `sqlite`, `window`)
   need `ds` built with `--features llvm` (LLVM 22): it then runs them natively instead.
2. **Check the links.** Build the site, then check every link and `#anchor` on every page:
   ```bash
   cd site && npx astro build
   ```
   ```bash
   python3 .claude/skills/stdlib-reference-docs/scripts/check_links.py
   ```
   The playground needs `site/src/wasm/duckstruct_wasm.js`, which is git-ignored. Build it
   with `runt wasm` (needs wasm-pack), or for a docs-only build put a temporary
   stub there and delete it afterwards:
   `export default async function init() {}; export function compile() { return "" }`.
3. **Search for links to anchors you removed** in `docs/` and `crates/` too, which the site
   build doesn't see.
4. **Check the shape:** the front matter, an index whose descriptions match their entries'
   first sentences, alphabetical entries, and a signature at the top of each entry:
   ```bash
   python3 .claude/skills/stdlib-reference-docs/scripts/check_format.py
   ```
   It also flags "gives" and "panic" near a value. Most hits are ordinary English ("give it a
   timeout") and can stay.
