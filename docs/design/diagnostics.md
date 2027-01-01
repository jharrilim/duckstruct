# Diagnostics: how errors look and how to write them

Status: done. Parse errors and the type checker's errors both follow the format below.

## Goal

Errors that read like rustc's: one clear title, the source with the exact spot marked,
where the expectation came from, and what to do about it.

```text
error[type::mismatch]: field `x` of `P` has the wrong type
 --> main.ds:2:12
  |
1 | struct P { x: number }
  |            --------- `x` is declared here
2 | P { x: "a" }
  |            ^^^ expected `number`, found `string`
  |
  = note: struct fields keep the type they're declared with
  = help: give `x` a number, like `x: 1`

error: could not compile `main.ds` due to 1 error
```

## Anatomy

A `Diagnostic` (`crates/diagnostics`) has up to five parts, each with one job:

| Part | Field | Shown as | Job |
|---|---|---|---|
| Title | `message`, `code`, `severity` | `error[code]: ...` | What's wrong, in one line. |
| Primary label | `span`, `label` | `^^^` and its text | The specific fact at that spot. Never the title again. |
| Secondary labels | `labels` | `---` and their text | Where an expectation came from: a declaration, an annotation, the other branch, an earlier case. |
| Notes | `notes` | `= note: ...` | Background that explains the error. |
| Help | `help` | `= help: ...` | What to do about it. |

Build one with `Diagnostic::error(code, title, span)` (or `warning`), then
`.with_primary_label(..)`, `.with_label(span, ..)`, `.with_note(..)` and `.with_help(..)`.

After all diagnostics, in source order, comes a summary: `error: could not compile
`main.ds` due to 2 errors; 1 warning emitted` (or `warning: `main.ds` generated 1
warning` when there are only warnings).

## Writing rules

- **Titles** state the problem: lowercase, no trailing period, specific
  (`field `x` of `P` has the wrong type`, not `type error`).
- **Labels** are short phrases about their spot: `expected `number`, found `string``,
  `declared here`, `this branch is a `string``.
- **Mismatches** say `expected `X`, found `Y``.
- **Types are written as in source** (`Ty::written`): `number`, `string`, `[number]`,
  `number | string`, `{ x: number }`, `f(number): string`, struct and trait names. Never a
  value as a type (`'a'`), and never internal names (`generic`, `Error`,
  `() => generic`). A part the checker doesn't know is `_` (`f(_): number`); the result
  of `print` is "no value".
- **Names and code go in backticks**: `` `x` ``, `` `P { ... }` ``.
- **One mistake, one error**: an expression whose type is already an error reports
  nothing more.
- **Help says what to do**, concretely where possible: `add a case for `boolean`, or `_``.
- **Warnings** follow the same rules, with `warning[code]`.

## Codes

Readable names, `phase::name`. Each names one kind of mistake, so it can be looked up and
filtered. A `ds explain <code>` command could come later. The type checker's:

| Code | Mistake |
|---|---|
| `type::undefined` | A name, function, struct, trait or module that doesn't exist. |
| `type::used_before_definition` | Code that runs before a function's definition using it (function bodies may). |
| `type::unknown_type` | A type name in an annotation that isn't a type. |
| `type::mismatch` | A value of the wrong type: an annotation, a struct field, a return type, a condition. |
| `type::argument` | An argument without what the function uses from it. |
| `type::endless_type` | Calling a function that calls itself with a new type each time (`f nest(x) = nest([x])`), so there's no end to its versions. Or one that returns what it returns itself in something more (`f nest(n) = if n > 0 { [nest(n - 1)] } else { [] }`), so there's no end to the type of that. |
| `type::trait_bound` | An argument whose type doesn't implement the parameter's trait. |
| `type::arity` | A call (or an impl method) with the wrong number of arguments. |
| `type::not_callable` | Calling something that isn't a function. |
| `type::operand` | An operator on values it doesn't take (`1 - "a"`, `1 + true`, `-"a"`, `1 && true`, `"a" % 2`). |
| `type::never_equal` | (warning) `==` or `!=` between values that can never be equal. |
| `type::not_iterable` | A `for` loop over something that isn't an array. |
| `type::index` | An index that isn't a number, or a written one that can't be an element's: past the end of an array of known length, negative, or not a whole number. |
| `type::dot_lengths` | `a.dot(b)` of arrays known not to be of the same length. |
| `type::not_indexable` | `x[i]` on something that isn't an array. |
| `type::interpolation` | A `${...}` in a string holding something other than a string, number or boolean. |
| `type::range` | A range whose start or end isn't a number (`"a".."z"`). |
| `type::no_value` | Using the result of `print` (and the like) as a value: an argument, a `let` value, a literal's contents, a `match` subject, an operand. |
| `type::unknown_field` | Reading a field the value doesn't have: a struct, an object literal, a number, string or boolean (which have only trait methods). |
| `type::unknown_method` | Calling a method the value doesn't have. |
| `type::uncalled_method` | Reading a method as if it were a field (`duck.age` for `duck.age()`), or taking it out with a pattern. It was only found by the LLVM backend, and gave `undefined` in JavaScript. |
| `type::missing_field` | `Struct { ... }` without one of its fields. |
| `type::duplicate_field` | A struct declaring a field twice. |
| `type::duplicate_type` | A struct, enum or trait with the name of another in the same block (or at the top level), or a top-level one with the name of a `let` or function before it. |
| `type::duplicate_parameter` | A function naming two parameters the same, reported at the second. |
| `type::recursive_struct` | A struct that contains itself. |
| `type::not_a_struct` | A struct literal (`Name { ... }`) whose name isn't a struct. |
| `type::unknown_variant` | `Enum::X` where the enum has no variant `X`. |
| `type::type_param` | A call where one type parameter would stand for two types (`same(1, "x")` for `f same<T>(a: T, b: T)`). |
| `type::type_arguments` | A type written with the wrong number of type arguments (`Pair<number>` for `Pair<A, B>`), or with some for a type that takes none. |
| `type::variant_fields` | An enum variant with fields written without them (`E::A` rather than `E::A { ... }`). |
| `type::not_a_task` | (warning) `await` on something that can't be a `Task`, or `sync` on a call that isn't async. |
| `type::sync` | `sync` on something that isn't a call. |
| `type::private` | A private struct used from another module. |
| `type::destructure` | A pattern the value doesn't have the parts for. |
| `type::loop_fold` | A fold without a starting value. |
| `type::type_test` | `is` or a `match` case with a type that can't be checked at runtime. |
| `type::non_exhaustive` | A `match` that doesn't cover every type the value can have. |
| `type::unreachable_case` | (warning) A `match` case that can never be taken. |
| `bench::known` | (warning) A benchmark whose body the compiler has worked out already, so there's no work to time. |
| `type::missing_method`, `type::duplicate_impl`, `type::impl_target` | An impl without a trait's method; a second impl; an impl for something that isn't a struct or primitive. |

Each mistake reports once. An argument that doesn't fit its parameter stops the call from
being checked further, and a field read already reported doesn't report again when
called.

The parser's (`ParseError::code`, `message_body`, `label`, `help`):

| Code | Mistake |
|---|---|
| `parse::expected` | Something other than what can come next: `expected `)`, found `;``. Expected lists name each token once, without `::` and `|` (which only continue a type) when there are others. |
| `parse::unmatched_delimiter` | A closing `)`, `]`, `}` or `*/` that closes nothing. |
| `parse::unclosed_delimiter` | A `(`, `[` or `{` the file ends without closing, reported at it: each one once. |
| `parse::unterminated_string` | A string missing its closing `"`. |
| `parse::unterminated_comment` | A `/*` comment missing its `*/`, often because a `/*` inside it opened another. |
| `parse::unknown_character` | A character the language doesn't use, like `@`. |
| `parse::missing_semicolon` | Two statements on one line without `;` between them (`let x = 1 print(x)`), or two trait methods. A newline, `;` or `}` ends a statement; the second one still parses, so only this is reported. |
| `parse::missing_comma` | Two fields of a struct or object literal on one line without `,` between them (`P { x: 1 y: 2 }`). On their own lines, fields need none. |
| `parse::new` | `new` before an object or struct literal, which isn't written any more. |
| `parse::struct_literal_in_header` | A struct literal right in an `if`, `match` or `for` header, where its `{` would start the body; it needs brackets. |
| `parse::struct_base` | A `...` in a struct literal or an object after a field (it goes first), a second one, or one with nothing after it. |

Tokens are named as written (`` `let` ``, `` `)` ``, `` `1` ``), and running out of input
is "end of file". Only the first parse error on each line is reported: the parser
recovers by skipping ahead, and what it finds after that on the same line is usually the
same mistake again.

## Rendering

`emit_human` renders with `annotate-snippets` (rust-lang's crate for rustc-style
snippets): ASCII decoration, rustc's colors, `NO_COLOR` respected. The CLI prints
compile failures through `render_failure`: rendered diagnostics as they are, any other
failure (a missing linker, an unreadable file) as an `error:` line.

The editor (LSP) gets the same parts: the title, then the primary label, notes and help
on lines of their own in the message, and secondary labels as `relatedInformation`.

## Steps

1. **Format and renderer.** Done: `annotate-snippets` replaces `ariadne`; the model gains
   a primary label and help; the summary line; `render_failure` in the CLI.
2. **The type checker's messages.** Done: rewritten to these rules, with the codes above,
   secondary labels where a declaration is at hand (the annotation, the first declaration
   of a field, the case that covers everything), and no follow-on errors.
   `tests/error_messages.rs` renders 42 common mistakes into one snapshot, the reference
   for how errors read.
3. **Parse errors.** Done: codes, titles naming tokens as written, a label on every error,
   help for an unterminated string, one error per line. `tests/error_messages.rs` has a
   second snapshot of 16 common syntax mistakes. (A dangling `else` with nothing after
   it is now an error; it used to pass silently.)
