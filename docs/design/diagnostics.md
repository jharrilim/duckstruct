# Diagnostics: how errors look and how to write them

Status: the format and renderer are done (step 1). Rewriting the type checker's messages
to these rules (step 2) and parse errors (step 3) come next.

## Goal

Errors that read like rustc's: one clear title, the source with the exact spot marked,
where the expectation came from, and what to do about it.

```text
error[type::mismatch]: field `x` of `P` has the wrong type
 --> main.ds:2:12
  |
1 | struct P { x: number }
  |            --------- `x` is declared here
2 | new P { x: "a" }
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
- **Types are written as in source**: `number`, `string`, `[number]`, `number | string`,
  `{ x: number }`, `f(number): string`, struct and trait names. Never a value as a type
  (`'a'`), and never internal names (`generic`, `Error`, `() => generic`). A type the
  checker doesn't know reads as "a value of unknown type".
- **Names and code go in backticks**: `` `x` ``, `` `new P { ... }` ``.
- **One mistake, one error**: an expression whose type is already an error reports
  nothing more.
- **Help says what to do**, concretely where possible: `add a case for `boolean`, or `_``.
- **Warnings** follow the same rules, with `warning[code]`.

## Codes

Readable names, `phase::name`: `type::mismatch`, `type::arity`, `type::not_callable`,
`type::unknown_field`, `type::unknown_method`, `type::non_exhaustive`, `parse::expected`,
and so on. Each code names one kind of mistake, so it can be looked up and filtered; the
catch-all `type::error` goes away in step 2. A `ds explain <code>` command could come
later.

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
2. **The type checker's messages** rewritten to these rules, with specific codes,
   secondary labels where there's a declaration to point at, and no follow-on errors.
3. **Parse errors** in the same style.
