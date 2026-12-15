---
name: branching
description: Which branch to work on in this repository - build off `dev`, never directly on `main`. Use before starting any change (a feature, a fix, docs), and whenever creating a branch or worktree, committing, merging, pushing, opening a pull request, or releasing to `main`.
---

# Branches

| Branch | What it's for |
|---|---|
| `main` | What's released. A push to it that touches `crates/`, `site/` or the Cargo files redeploys the public site. |
| `dev` | Where finished work collects. Everything starts from it and merges back into it. |
| `<who>/<topic>` (`claude/http-timeouts`) | One piece of work. |

Never commit to `main`, and never start a branch from it.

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

1. Run the host and LLVM suites locally. There's no CI test run, on purpose.
2. Commit and push the work branch when the user asks.
3. Merge it into `dev` when the user says to, then push `dev`. "Merge" without a target means
   `dev`. If `dev` has moved on, rebase the work branch first:
   ```bash
   git switch dev
   git merge --ff-only claude/<topic>
   ```
4. Delete the merged local branch with `git branch -d`, never `-D`.

Pull requests are against `dev` too: `gh pr create --base dev` (GitHub's default is `main`).

## Releasing to `main`

Only when the user asks for it by name ("release", "merge dev into main"): approval to merge
into `dev` isn't approval for this. Say that it redeploys the site.

```bash
git switch main
git merge --ff-only origin/main
git merge --ff-only dev
git push origin main
git switch dev
```

`main` only moves forward to commits already on `dev`. If `--ff-only` refuses, something was
committed to `main` directly: show the user, and don't force it.
