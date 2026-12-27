#!/usr/bin/env python3
"""Time the same programs written in Duckstruct and in Rust, both built as they're shipped.

    runt bench                       # everything, about a minute after building
    runt bench -- --only sort,fib    # some
    runt bench -- --rounds 15        # more careful

See README.md for what's compared and how to read it.
"""

import argparse
import json
import os
import platform
import re
import shutil
import statistics
import subprocess
import sys
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(HERE)
RUST = os.path.join(HERE, "rust")
BUILD = os.path.join(REPO, "target", "bench")

# Each benchmark, with the size it's given: enough that starting the program (about a
# millisecond) doesn't count.
SIZES = {
    "fib": 40,
    "collatz": 1_000_000,
    "mandelbrot": 1_500,
    "nqueens": 14,
    "nbody": 3_000_000,
    "spectral_norm": 1_500,
    "matmul": 800,
    "levenshtein": 10_000,
    "sort": 2_000_000,
    "map_counts": 5_000_000,
    "map_text": 5_000_000,
    "map_update": 10_000_000,
    "words": 1_500_000,
    "pipeline": 500_000,
    "tally": 200_000,
    "totals": 200_000,
    "prices": 5_000,
    "knapsack": 10_000,
    "binary_trees": 19,
    "expressions": 10_000,
    "rules": 120,
    "layers": 500,
    "weights": 15_000,
}

MANIFEST = """entrypoint = "{entry}"
name = "{name}"
output = "output"

[target]
backend = "llvm"
link = true
"""


def build_rust():
    """Rust's binaries as `cargo build --release` makes them, and with overflow checks."""
    folders = {}
    for column, profile in [("rust", "release"), ("checked", "checked")]:
        target = os.path.join(BUILD, "rust")
        subprocess.run(
            ["cargo", "build", "-q", "--locked", "--profile", profile, "--target-dir", target],
            cwd=RUST,
            check=True,
        )
        folders[column] = os.path.join(target, profile)
    return folders


def build_duckstruct(ds, name):
    """`name` built by `ds compile`, with its default profile: release."""
    project = os.path.join(BUILD, "duckstruct", name)
    # From nothing each time, so that a new `ds` is never measured by an old build.
    shutil.rmtree(project, ignore_errors=True)
    os.makedirs(os.path.join(project, "src"))
    shutil.copy(os.path.join(HERE, "duckstruct", name + ".ds"), os.path.join(project, "src", "main.ds"))
    with open(os.path.join(project, "duckstruct.toml"), "w") as f:
        f.write(MANIFEST.format(entry="src/main.ds", name=name))
    built = subprocess.run([ds, "compile", project], capture_output=True, text=True)
    binary = os.path.join(project, "output", "llvm", name)
    if built.returncode != 0 or not os.path.exists(binary):
        sys.exit(f"{name}.ds didn't build:\n{built.stdout}{built.stderr}")
    return binary


def run(binary, size):
    """One run: its seconds from start to exit, and what it printed."""
    with tempfile.TemporaryFile() as out:
        start = time.perf_counter()
        status = subprocess.run([binary, str(size)], stdout=out).returncode
        took = time.perf_counter() - start
        if status != 0:
            sys.exit(f"{binary} {size} failed: status {status}")
        out.seek(0)
        return took, out.read().decode()


def peak_memory(helper, binary, size):
    """The most memory a run holds at once, in MB. A small program (`peak.rs`) starts it, as
    Linux counts what started a program in the program's own peak, and Python is large."""
    ran = subprocess.run([helper, binary, str(size)], capture_output=True, text=True, check=True)
    # Linux counts it in kB, macOS in bytes.
    return int(ran.stderr.split()[-1]) / (1024 if sys.platform != "darwin" else 1024 * 1024)


def same(a, b):
    """Whether two programs printed the same: numbers may be written differently (`1e21`)."""
    a, b = a.split(), b.split()
    return len(a) == len(b) and all(x == y or float(x) == float(y) for x, y in zip(a, b))


def measure(binaries, helper, size, rounds):
    """Each binary's best time, middle time and peak memory. The binaries take turns, so that
    a slow spell of the machine falls on all of them."""
    times = {column: [] for column in binaries}
    # These also warm the caches.
    peaks = {column: peak_memory(helper, binary, size) for column, binary in binaries.items()}
    expected = None
    for _ in range(rounds):
        for column, binary in binaries.items():
            took, printed = run(binary, size)
            if expected is None:
                expected = printed
            elif not same(expected, printed):
                sys.exit(f"{binary} {size} printed\n{printed}\nrather than\n{expected}")
            times[column].append(took)
    return {
        c: {"best": min(t), "median": statistics.median(t), "peak_mb": peaks[c], "times": t}
        for c, t in times.items()
    }


def output_of(*command):
    return subprocess.run(command, capture_output=True, text=True, cwd=REPO).stdout


def machine():
    cpu = platform.processor() or platform.machine()
    if os.path.exists("/proc/cpuinfo"):
        found = re.search(r"model name\s*: (.*)", open("/proc/cpuinfo").read())
        cpu = found.group(1) if found else cpu
    rustc = output_of("rustc", "-vV")
    llvm = re.search(r"LLVM version: (.*)", rustc)
    return {
        "cpu": cpu,
        "system": f"{platform.system()} {platform.machine()}",
        "rustc": rustc.splitlines()[0] + (f", LLVM {llvm.group(1)}" if llvm else ""),
        "duckstruct": output_of("git", "describe", "--always", "--dirty").strip(),
    }


def times(x):
    return f"{x:.2f}x"


def table(results):
    """The results in Markdown."""
    lines = [
        "| Benchmark | Duckstruct | Rust | Rust, checked | vs Rust | vs checked | Memory: Duckstruct | Rust |",
        "|---|--:|--:|--:|--:|--:|--:|--:|",
    ]
    for name, r in results.items():
        ds = r["duckstruct"]

        def row(label, rust, checked):
            return (
                f"| {label} | {ds['best'] * 1000:.0f} ms | {rust['best'] * 1000:.0f} ms "
                f"| {checked['best'] * 1000:.0f} ms | {times(ds['best'] / rust['best'])} "
                f"| {times(ds['best'] / checked['best'])} "
                f"| {ds['peak_mb']:.0f} MB | {rust['peak_mb']:.0f} MB |"
            )

        lines.append(row(name, r["rust"], r["checked"]))
        if "rust_idiomatic" in r:
            lines.append(row("&nbsp;&nbsp;vs idiomatic", r["rust_idiomatic"], r["checked_idiomatic"]))
    for label, column in [("Rust", "rust"), ("Rust, checked", "checked")]:
        ratios = [r["duckstruct"]["best"] / r[column]["best"] for r in results.values()]
        lines.append(f"\nGeometric mean vs {label}: {times(statistics.geometric_mean(ratios))}")
    return "\n".join(lines)


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--ds", default=os.path.join(REPO, "target", "release", "ds"))
    parser.add_argument("--only", help="benchmarks to run, separated by commas")
    parser.add_argument("--rounds", type=int, default=5, help="timed runs of each program (default: 5)")
    parser.add_argument("--json", metavar="FILE", help="also write every time measured here")
    options = parser.parse_args()
    if options.rounds < 1:
        parser.error("--rounds must be at least 1")
    names = options.only.split(",") if options.only else list(SIZES)
    for name in names:
        if name not in SIZES:
            parser.error(f"no benchmark {name}: there are {', '.join(SIZES)}")

    print("building", file=sys.stderr)
    rust = build_rust()
    built = {name: build_duckstruct(os.path.abspath(options.ds), name) for name in names}

    results = {}
    for name in names:
        print(name, file=sys.stderr)
        binaries = {"duckstruct": built[name]}
        for column, folder in rust.items():
            binaries[column] = os.path.join(folder, name)
            if os.path.exists(os.path.join(RUST, "src", "bin", name + "_idiomatic.rs")):
                binaries[column + "_idiomatic"] = os.path.join(folder, name + "_idiomatic")
        results[name] = measure(binaries, os.path.join(rust["rust"], "peak"), SIZES[name], options.rounds)

    about = machine()
    for key, value in about.items():
        print(f"{key}: {value}")
    print(f"best of {options.rounds} runs each\n")
    print(table(results))
    noisy = [
        f"{name} ({column})"
        for name, r in results.items()
        for column, m in r.items()
        if m["median"] > 1.1 * m["best"]
    ]
    if noisy:
        print(f"\nNoisy, their middle run over 10% slower than their best: {', '.join(noisy)}")
    if options.json:
        with open(options.json, "w") as f:
            json.dump({"machine": about, "sizes": {n: SIZES[n] for n in names}, "results": results}, f, indent=2)


if __name__ == "__main__":
    main()
