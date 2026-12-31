# Checking a program's modules with the program

Status: built.

## Why

Each module is checked by itself for its own mistakes, linked with what's loaded before it ([modules.md](modules.md)). A
function's body is checked again for each call of it, so a module's check goes through everything it uses, and the module after
it does that again. With many modules that's nearly all the work there is.

The `git` package of `duckstruct-packages` is 189 modules, 58,000 lines. Building it with the dev profile after a comment changed took
about a minute on 4 processors, with this for the modules' own checks:

| | Processor time |
|---|--:|
| Statements of the module itself | 11.8 s |
| Statements of other modules, which nothing was made of | 127.8 s |
| Linking | 21.4 s |

Checking the program as a whole was 17 s, and went through nearly all the same statements. Four such checks at a time also made for
the most memory a build used, 7.3 GB.

## Design

**The program's check finds out which modules have something wrong. Only those are checked by themselves**, for what to say. Most of the
time that's none. What's reported stays word for word as it was, as the same check says it.

1. **The program's check looks into the modules' statements** (`TyCheck::looks_into`). It went through them before too, but let go of
   what it found. It now checks each as if it were the program's, and if there was anything, a mistake or a warning, the module is a
   suspect (`tycheck/src/inference/suspects.rs`).
2. **What the program doesn't reach is checked beside it**, on another thread. The linker leaves those statements out of the program
   ([reachable-modules.md](reachable-modules.md)), and that stays so: nothing of them gets into what's compiled. It notes which they were
   (`hir::Unreached`), and they're linked and checked with no program (`hir::link_unreached`). The program is linked in a small
   part of the time it's checked in, so both start at nearly the same time.
3. **The suspects are checked by themselves**, on as many threads as there are processors. The first with mistakes, in the order
   they're loaded, is the error. If none has any, their warnings are printed. If a file can't be loaded, there's no program to check, and all
   the statements of the modules loaded before it are the second check's.

### A suspect too many is fine, one too few isn't

A module that's fine in a program can have mistakes by itself, where the program has something that the module doesn't. It's the
module's own check that counts, so these make a suspect too:

- **A name that only a file after it has.** Names of modules are qualified when they're linked, but one that means nothing in a
  module stays as it's written. If the program has a function of that name, the module's code would call it. The linker notes the names it
  couldn't resolve. A module is a suspect if one of them is an item of the program's, of a part of the prelude that came with a
  later module (`NetError`), or a built-in of one.
- **An implementation in a file after it.** That a type has `ToString`, an operator, or a method that an `impl` beside it calls is known
  ahead, wherever it's implemented. What's known has the place of its file now (`Database::place_of`), and a statement notes the last place that it
  went by (`TyCheck::note_place`). What a kept check went by counts for each call it stands for.
- **A mistake that nothing was said of.** A call of something that isn't defined is only reported if nothing has its name, as it's
  then taken to have been reported. In a program something can: the prelude's `Result::Err`, for a module with a `Result` of its own. So a
  statement with a mistake left in it is enough.

And what's found from a file alone (a bad escape, two modules of one name, a library nothing describes) is looked for in each file, or noted
while it's lowered.

**`DS_CHECK_MODULES=1`** checks each module by itself anyway, and stops the compiler if one that isn't a suspect has something wrong.

## What it gives

Before and after, in turns. The builds of `git` are after a comment changed, two of each, and the checks the middle of 9:

| | | Before | After |
|---|---|--:|--:|
| `git`, `--dev`, 4 processors | Time | 57 to 60 s | 20 to 21 s |
| | Processor time | 195 s | 27 s |
| | Memory | 7.3 GB | 4.3 GB |
| `examples/vector-db` (13 files), `ds check --json` | 4 processors | 227 ms | 168 ms |
| | 2 | 355 ms | 165 ms |
| | 1 | 589 ms | 256 ms |
| The `vector-db` package (12 modules, which its entry only names) | 4 processors | 99 ms | 92 ms |
| | 1 | 275 ms | 133 ms |

(About 1.5 s of the builds' gain is from remembering each type's layout natively, which was built with this.) What's left of `git`'s is 14 s for
checking the program, during which the 7 s for the rest go by, and 6 s for its code.

With few modules there's little to gain where there are processors to spare, and more with one or two, as the modules' checks had been
taking turns.

## What was compared

- **The code.** Nothing that isn't reached gets into the program's check, so it's as it was: the LLVM IR of `git` is the same byte for byte,
  as is that of the 662 programs of `tests/programs`, 13 of which have modules, and those 13's JavaScript.
- **What's said.** 1,014 random edits to modules of those 13, `examples/vector-db` and the `vector-db` package: a token or a line gone,
  a name, a number or a string changed for another, a statement moved, or one put in that's wrong in a way of its own. 774 had mistakes. `ds check`
  said the same for each as `ds` from before, but for the first of the bugs below, and with `DS_CHECK_MODULES` no module with something wrong wasn't a
  suspect. (An earlier round found the third kind of suspect.)
- `own_check_tests` in `modules.rs` has a case for each way that the rest of a program hides a mistake, 30 kinds of mistakes in what the
  program reaches and what it doesn't, and modules that nothing's wrong with, which aren't suspects whatever names the program has.

## Bugs found on the way

- What was wrong in a module's strings, numbers and `unsafe` blocks, and an unused `Result` at its top level, was also said to be in the
  program, or in each module after it, wherever that had something at the same place.
- In a module, `x: number` meant the module's function `number` if it had one, or imported one.

## Not done

- **Reporting from the program's check directly.** It'd save checking a module with mistakes or warnings again. But it's one or a few, and what's
  said would have to be made the same: a mistake that follows from one in another module, say, isn't reported now.
- **Remembering which modules were fine**, in the cache. There's little left to gain.
