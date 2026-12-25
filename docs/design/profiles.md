# Build profiles: dev and release

Status: built.

## Goal

`ds run` and `ds test` build a native program quickly, and `ds compile` builds one that runs
quickly. Each is a profile: `dev` and `release`.

## Why

Every native build ran LLVM's `default<O2>` pipeline and its full instruction selector. On
`examples/api-server` a warm build took 4.0 s, of which 2.1 s was optimizing and 1.5 s was
emitting the object file, almost all of it for the standard library's code. That's the wait
on every `ds run` while working on a program.

Measured on `dev` at `1f92311` (LLVM 21.1.8), api-server, front end and link included:

| IR pipeline | Instruction selection | Total |
|---|---|---|
| `default<O2>` (release) | Default | 4.03 s |
| `default<O1>` | Default | 3.38 s |
| `default<O0>` | Default | 1.46 s |
| `default<O0>` (dev) | None (fast) | 0.56 s |

The two settings only pay off together: unoptimized IR is larger, and the default
(SelectionDAG) selector spends longer on it than on optimized IR. The LLVM program suite
(`programs_llvm`) takes 170 s at O2 and 44 s at the dev level.

What dev costs when the program runs, in instructions (callgrind): 0 to 25% more on
programs that spend their time in the C runtime (sorting, number formatting), and about 2.9x
on code made of many small generated steps (a JSON round trip), as nothing inlines the
reference counting and access helpers. For a program being worked on that's a fair trade.

## Design

1. **Two profiles, picked by the command.** `ds run` and `ds test` build for `dev`,
   `--release` for `release`. `ds compile` builds for `release`, so nobody's shipped
   program gets slower without asking, and `--dev` for `dev`.
2. **Two levels, named in words.** `optimize = "none"` is `default<O0>` with the target
   machine at `OptimizationLevel::None` (fast instruction selection). `optimize = "full"`
   is `default<O2>` with `OptimizationLevel::Default`, as every build was before. O1 isn't
   offered: it saves under 20% of the build. Words rather than LLVM's numbers leave room for
   a level between (a light pipeline with the inliner measured 1.1 s and recovered 60% of
   the JSON gap) and read sensibly if JavaScript ever has a profile.
3. **`duckstruct.toml` can change a profile:**
   ```toml
   [profile.dev]
   optimize = "none"   # the default
   [profile.release]
   optimize = "full"   # the default
   ```
   A mistake in it (an unknown level, field or profile) fails a native build, not `ds fmt`.
   JavaScript builds don't read it.
4. **Builds of each profile are kept apart.** `ds run` builds in `output/run-dev` or
   `output/run-release`, `ds test` in `test-dev` or `test-release`, and `ds compile --dev`
   in `output/llvm-dev/`, leaving `output/llvm/` the release build. The resolved level is
   part of the build fingerprint's key (`compile_to` in `crates/compile/src/lib.rs`), so
   switching profiles keeps both builds warm and never reuses one for the other.
5. **The library default is `release`.** `Compiler::new()` builds as before;
   `Compiler::with_profile` picks another. The repository's program tests build with it, so
   their expectations, written against O2, stay as they are.

## What differs at the dev level

No program's output depends on the level: all 220 programs print the same and allocate as
often at both. What does differ:

- **Backtraces are fuller.** O2 inlines small functions into their callers, which leaves
  them no frame of their own. The function that failed always shows, inlined or not, as it
  gives its name to what stops the program (`ds_fail`); inlined ones between it and the
  frames that are left don't. `backtrace`, `csv_bad_separator` and `time_bad_format`, among
  others, print more frames at dev level. With debug info, both levels print the inlined
  frames too ([debug info](debug-info.md#frames-with-places)).
- **Async functions' frames are larger.** LLVM's coroutine passes lay them out, keeping
  what's alive across an `await`, and less is optimized away. `bytes=` in the memory
  report changes for async, http, net and file programs.
- **Coroutines are still lowered.** `default<O0>` runs the coroutine passes, which every
  level must; a bare `globaldce` pipeline wouldn't.
- **The runtime libraries linked can differ.** Which ones a program needs is read from the
  optimized module (`module::uses`), and at dev level a call O2 would have deleted still
  counts. api-server links the same ones at both.

## Debug info

Either profile can have DWARF debug info, with `--debug` or `debug = "lines"` or `"full"`
in its section: see [debug-info.md](debug-info.md).

## Later

- A pass of the program suite at the dev level, comparing output and status but not
  backtraces, to catch anything that only works when optimized.
- A cache of the standard library's compiled code, keyed by level. At the dev level it
  would save about 0.25 s of api-server's 0.56 s. For release builds it's there, with `--incremental`: see
  [optimized-builds.md](optimized-builds.md).
