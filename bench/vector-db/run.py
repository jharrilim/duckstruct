#!/usr/bin/env python3
"""Time examples/vector-db against the same program in Rust.

    runt bench-vector-db                     # about six minutes, once built
    runt bench-vector-db -- --count 100000   # more vectors

See README.md for what's compared and how to read it.
"""

import argparse
import os
import re
import shutil
import socket
import subprocess
import sys
import time

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
EXAMPLE = os.path.join(REPO, "examples", "vector-db", "src")
BUILD = os.path.join(REPO, "target", "bench", "vector-db")
PORT = 18231

MANIFEST = """entrypoint = "src/main.ds"
name = "{name}"

[target]
backend = "llvm"
link = true
"""


def build_duckstruct(ds, name, main=None):
    """The example, or with `main`, that program among the example's files. And how long it took."""
    project = os.path.join(BUILD, "duckstruct", name)
    # From nothing each time, so that a new `ds` is never measured by an old build.
    shutil.rmtree(project, ignore_errors=True)
    shutil.copytree(EXAMPLE, os.path.join(project, "src"))
    if main:
        shutil.copy(main, os.path.join(project, "src", "main.ds"))
    with open(os.path.join(project, "duckstruct.toml"), "w") as f:
        f.write(MANIFEST.format(name=name))
    start = time.perf_counter()
    built = subprocess.run([ds, "compile", project], capture_output=True, text=True)
    took = time.perf_counter() - start
    binary = os.path.join(project, "output", "llvm", name)
    if built.returncode != 0 or not os.path.exists(binary):
        sys.exit(f"{name} didn't build:\n{built.stdout}{built.stderr}")
    return binary, took


def build_rust():
    """The Rust programs, and how long the server took once its dependencies were built."""
    build = ["cargo", "build", "-q", "--release", "--locked", "--target-dir", BUILD]
    folder = os.path.join(HERE, "rust")
    subprocess.run(build, cwd=folder, check=True)
    for source in ("lib.rs", "main.rs"):
        os.utime(os.path.join(folder, "src", source))
    start = time.perf_counter()
    subprocess.run(build + ["--bin", "vector-db"], cwd=folder, check=True)
    return time.perf_counter() - start


def peak(pid):
    """The most memory a running program has held, in MB."""
    with open(f"/proc/{pid}/status") as f:
        return int(re.search(r"VmHWM:\s+(\d+)", f.read()).group(1)) / 1024


def engine(binary, count, dimensions, name):
    """A run of the index by itself: its times, and what else it printed."""
    path = os.path.join(BUILD, name + ".db")
    out = subprocess.run(
        [binary, str(count), str(dimensions), path], capture_output=True, text=True, check=True
    ).stdout
    with open(path, "rb") as f:
        saved = f.read()
    os.remove(path)
    return times(out), (others(out), saved)


def times(out):
    return {what: float(ms) for what, ms in re.findall(r"^(?:ms )?(\S+) ([\d.e-]+)$", out, re.M)}


def others(out):
    return re.findall(r"^(?:scores|found) .*$", out, re.M)


def server(binary, load, count, dimensions, connections, threads=1):
    """A run of the server: the times of its answers, its memory, and what it found."""
    env = {**os.environ, "PORT": str(PORT), "DIMENSIONS": str(dimensions), "THREADS": str(threads)}
    env.pop("DATA", None)
    running = subprocess.Popen([binary], env=env, stdout=subprocess.DEVNULL)
    try:
        for _ in range(200):
            with socket.socket() as probe:
                if probe.connect_ex(("127.0.0.1", PORT)) == 0:
                    break
            time.sleep(0.01)
        asked = [load, str(PORT), str(count), str(dimensions), str(connections)]
        out = subprocess.run(asked, capture_output=True, text=True, check=True).stdout
        return {**times(out), "memory": peak(running.pid)}, others(out)
    finally:
        running.kill()
        running.wait()


def best(rounds, runs):
    """The best of `rounds` of each of `runs`, taking turns. What they found has to be the same."""
    kept = {name: {} for name in runs}
    found = []
    for _ in range(rounds):
        for name, run in runs.items():
            measured, results = run()
            found.append(results)
            for what, value in measured.items():
                better = max if what.endswith("per-second") else min
                kept[name][what] = better(kept[name].get(what, value), value)
    if any(results != found[0] for results in found):
        sys.exit("they didn't find the same")
    return kept


def table(columns, rows, measured):
    print(f"\n| | {' | '.join(columns)} |")
    print(f"|---|{'--:|' * len(columns)}")
    for what, label, scale in rows:
        cells = [measured[column][what] * scale for column in columns]
        print(f"| {label} | {' | '.join(written(cell) for cell in cells)} |")


def written(number):
    return f"{number:,.0f}" if number >= 100 else f"{number:.3g}"


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--ds", default=os.path.join(REPO, "target", "release", "ds"))
    parser.add_argument("--count", type=int, default=20_000, help="how many vectors")
    parser.add_argument("--dimensions", type=int, default=128)
    parser.add_argument("--rounds", type=int, default=5)
    parser.add_argument("--connections", type=int, default=8)
    args = parser.parse_args()

    rust_took = build_rust()
    ds = os.path.abspath(args.ds)
    ds_engine, _ = build_duckstruct(ds, "engine", os.path.join(HERE, "engine.ds"))
    # Once ahead, as Rust's dependencies are: a new `ds` compiles the C it links programs with, and
    # checks its standard library, the first time.
    build_duckstruct(ds, "vector-db")
    ds_server, ds_took = build_duckstruct(ds, "vector-db")
    rust = os.path.join(BUILD, "release")
    size = (args.count, args.dimensions)

    print(f"{size[0]:,} vectors of {size[1]} numbers, best of {args.rounds}")
    measured = best(args.rounds, {
        "Duckstruct": lambda: engine(ds_engine, *size, "duckstruct"),
        "Rust": lambda: engine(os.path.join(rust, "engine"), *size, "rust"),
    })
    table(["Duckstruct", "Rust"], [
        ("build", "Building the index, ms", 1),
        ("graph", "A search, µs", 1000),
        ("graph-slow", "One in 100 takes longer than, µs", 1000),
        ("tagged", "A search for a tag 1 in 4 have, µs", 1000),
        ("exact", "An exact search, µs", 1000),
        ("save", "Saving, ms", 1),
        ("load", "Loading, ms", 1),
    ], measured)

    load = os.path.join(rust, "load")
    rust_server = os.path.join(rust, "vector-db")
    cores = os.cpu_count() or 1
    runs = {
        f"{name}, {threads} thread{'s' if threads > 1 else ''}":
            lambda binary=binary, threads=threads:
                server(binary, load, *size, args.connections, threads)
        for threads in dict.fromkeys((1, cores))
        for name, binary in (("Duckstruct", ds_server), ("Rust", rust_server))
    }
    measured = best(args.rounds, runs)
    table(list(runs), [
        ("put", "`PUT`, µs", 1000),
        ("put-slow", "One in 100 takes longer than, µs", 1000),
        ("search", "`POST /search`, µs", 1000),
        ("search-slow", "One in 100 takes longer than, µs", 1000),
        ("per-second", f"Searches a second, {args.connections} connections", 1),
        ("long-per-second", "The same, with numbers of 17 digits", 1),
        ("busy-per-second", "Searches a second, while vectors are replaced", 1),
        ("puts-per-second", "Vectors replaced a second meanwhile", 1),
        ("memory", "The most memory held, MB", 1),
    ], measured)
    print(f"\nCompiling the server: {ds_took:.1f} s, and {rust_took:.1f} s for Rust (dependencies built)")


if __name__ == "__main__":
    main()
