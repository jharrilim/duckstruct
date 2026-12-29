---
name: branching
description: Which branch to work on in this repository - build off `dev`, and finish with a pull request into `dev`, never a direct merge into `main`. Use before starting any change (a feature, a fix, docs), and whenever creating a branch or worktree, committing, merging, pushing, opening a pull request, or releasing to `main`.
---

# Branches

| Branch | What it's for |
|---|---|
| `main` | What's released. A push to it that touches `crates/`, `site/` or the Cargo files redeploys the public site. |
| `dev` | Where finished work collects. Everything starts from it and merges back into it. |
| `<who>/<topic>` (`claude/http-timeouts`) | One piece of work. |

**By default, finished work goes into `dev` through a pull request.** Never commit to `main`,
start a branch from it, merge into it or push to it directly, and don't open a pull request
against it except to [release](#releasing-to-main).

## Starting work

With a clean working tree:

```bash
git fetch origin
git switch dev
git merge --ff-only origin/dev
git switch -c claude/<topic>
```

A new worktree starts from `dev` too: `git worktree add -b claude/<topic> <folder> dev`. If a
branch was already made from `main`, rebase it onto `dev` before its first commit. If `dev` is
missing locally, `git switch dev` makes it from `origin/dev`.

## Finishing work

1. Run the tests that [what changed](#which-tests-to-run) calls for, locally. There's no CI test run, on purpose.
2. Commit and push the work branch.
3. Open a pull request against `dev`. Say `dev` every time, as GitHub's default is `main`:
   ```bash
   gh pr create --base dev
   ```
   Where `gh pr` isn't available (a cloud session), use
   `gh api repos/{owner}/{repo}/pulls -f base=dev -f head=claude/<topic> -f title=... -f body=...`.
4. Leave merging it to the user, unless they ask. "Merge" without a target means into `dev`.
5. Once it's merged, delete the local branch.

## Which tests to run

All of them take a long while, and most say nothing about most changes. Go by what the change touches, taking the lowest row that fits any part of it:

| What changed | What to run | Takes about |
|---|---|--:|
| Docs only | `docs_examples`, and the site's build and links | 2 min |
| A standard library module in Duckstruct | Its programs and those of the modules that use it, on both backends; `docs_examples`; `-p duckstruct-std` | 3 min |
| The parser, the checker, `hir`, the prelude, or JavaScript output | The host suite; every program natively, once (`--exact programs_llvm`); `-p codegen` with LLVM | 10 min |
| `crates/codegen/src/llvm/`, the C runtimes, or linking | Everything | 20 min |
| `llvm/{parts,units,pieces,names,backtrace,module}.rs`, or a release to `main` | Everything, with `--all`, on `dev` as it is for a release | 40 min |

- **Which modules use one:** `grep -l 'use dataframe' crates/std/ds/*.ds`, and then those that use them. A module that many use (`time`, `json`) is a row further down.
- **Some of the programs,** by the start of their names. Their lines of the memory snapshot are checked, and a new program's is added:
  ```bash
  DS_PROGRAMS=dataframe cargo test --test programs -- programs_javascript
  ```
  ```bash
  runt docker test --llvm -- sh -c "DS_PROGRAMS=dataframe cargo test --features llvm --test programs -- --exact programs_llvm"
  ```
- **Everything** is the host suite and `runt docker test --llvm`. That builds every program as `ds compile` does, and the few in `BUILT_OTHER_WAYS` (`tests/programs.rs`) in parts, incrementally, and with the dev profile too. `--all` builds every program those ways: they only say something about how native code is cut up, which is when it's worth it.
- **When in doubt, the row below.** Nothing else runs these, so what a smaller run misses stays on `dev` until someone runs more.
- **After merging `dev` in,** run again what both sides touch, not all of it.
- **Say in the pull request what was run,** and what wasn't.

## Releasing to `main`

Only when the user asks for it by name ("release", "merge dev into main"): approval to merge
into `dev` isn't approval for this. Say that it redeploys the site.

A release is a pull request too, from `dev` into `main`:

```bash
gh pr create --base main --head dev
```

Merge it with a merge commit, not by squashing or rebasing. Those leave `main` with commits that
`dev` doesn't have, and the next release then conflicts with its own history.
