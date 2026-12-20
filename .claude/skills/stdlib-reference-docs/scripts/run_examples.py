#!/usr/bin/env python3
"""Run each ```duckstruct example in the given pages and print it beside its output, to compare
with its `// result` comments by eye. `nocheck` and `fails` blocks are skipped.

Examples run with `ds run --target js`. One that needs a native-only module is run with
`--target llvm` instead, which needs `ds` built with `--features llvm`; otherwise it's reported
as skipped. Pass the `ds` to use with DS=path (default: target/debug/ds).

    python3 .claude/skills/stdlib-reference-docs/scripts/run_examples.py site/src/content/docs/docs/reference/url.md
"""
import os, re, subprocess, sys, tempfile

DS = os.environ.get("DS", "target/debug/ds")


def blocks(page):
    lines = open(page).read().split("\n")
    i = 0
    while i < len(lines):
        m = re.match(r"\s*```duckstruct(.*)$", lines[i])
        if m:
            start = j = i + 1
            while not lines[j].strip().startswith("```"):
                j += 1
            yield start, m.group(1).strip(), "\n".join(lines[start:j])
            i = j
        i += 1


def run(code, target):
    d = tempfile.mkdtemp(prefix="ds-example-")
    open(os.path.join(d, "main.ds"), "w").write(code)
    r = subprocess.run([os.path.abspath(DS), "run", "--target", target, "main.ds"],
                       capture_output=True, text=True, cwd=d, timeout=120)
    return r.returncode, r.stdout + r.stderr


for page in sys.argv[1:]:
    for line, marker, code in blocks(page):
        if marker in ("nocheck", "fails"):
            continue
        print(f"===== {page}:{line}\n{code}")
        status, out = run(code, "js")
        if status and "native_only" in out:
            status, out = run(code, "llvm")
        print(f"----- output{' (FAILED)' if status else ''}\n{out}")
