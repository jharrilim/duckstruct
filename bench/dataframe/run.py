#!/usr/bin/env python3
"""Time the `dataframe` module against pandas and Polars.

    runt bench-dataframe                      # a million rows, about two minutes once built
    runt bench-dataframe -- --rows 100000     # a quicker look

It needs `pandas`, `pyarrow` and `polars` for the Python it's run with; what's not there is left out. See README.md.
"""

import argparse
import importlib.util
import math
import os
import random
import shutil
import subprocess
import sys
import time

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
BUILD = os.path.join(REPO, "target", "bench", "dataframe")
ITEMS = 100_003

MANIFEST = """entrypoint = "src/main.ds"
name = "operations"

[target]
backend = "llvm"
link = true
"""

# What each operation is called in the table.
OPERATIONS = {
    "read_csv": "Read the file",
    "write_csv": "Write it",
    "filter": "`filter`, by a number",
    "with": "`with` a product of two columns",
    "fill_missing": "`fill_missing`",
    "group_text": "`sum`, by a string",
    "group_ids": "`sum`, by 100,003 ids",
    "group_two": "`sum`, `mean`, `min` and `max`, by two strings",
    "group_median": "`median`, by a string",
    "sort_number": "`sort_by` a number",
    "sort_text": "`sort_by` a string",
    "join_text": "`join`, by a string, with 40 rows",
    "join_ids": "`join`, by ids, with 100,003 rows",
}


def build(ds):
    """`operations.ds` built by `ds compile`, with its default profile: release."""
    # From nothing each time, so that a new `ds` is never measured by an old build.
    shutil.rmtree(BUILD, ignore_errors=True)
    os.makedirs(os.path.join(BUILD, "src"))
    shutil.copy(os.path.join(HERE, "operations.ds"), os.path.join(BUILD, "src", "main.ds"))
    with open(os.path.join(BUILD, "duckstruct.toml"), "w") as f:
        f.write(MANIFEST)
    built = subprocess.run([ds, "compile", BUILD], capture_output=True, text=True)
    binary = os.path.join(BUILD, "output", "llvm", "operations")
    if built.returncode != 0 or not os.path.exists(binary):
        sys.exit(f"operations.ds didn't build:\n{built.stdout}{built.stderr}")
    return binary


def write_files(rows):
    """Sales, the same each time; 40 of their 50 shops; and all of their items."""
    folder = os.path.join(BUILD, "files")
    os.makedirs(folder)
    rng = random.Random(1)
    kinds = ["toy", "food", "garden", "book", "music", "tool", "other"]
    with open(os.path.join(folder, "sales.csv"), "w") as f:
        f.write("shop,kind,item,price,count\n")
        for _ in range(rows):
            count = "" if rng.random() < 0.05 else rng.randint(1, 9)
            f.write(
                f"shop {rng.randrange(50)},{rng.choice(kinds)},{rng.randrange(ITEMS)},"
                f"{rng.randrange(10_000) / 100:.2f},{count}\n"
            )
    with open(os.path.join(folder, "shops.csv"), "w") as f:
        f.write("shop,region\n" + "".join(f"shop {i},region {i % 6}\n" for i in range(40)))
    with open(os.path.join(folder, "items.csv"), "w") as f:
        f.write("item,stock\n" + "".join(f"{i * 7919 % ITEMS},{rng.randrange(100)}\n" for i in range(ITEMS)))
    return folder


def operations(command, env):
    """Each operation's best time in ms, and what came out: how many rows, and what they add up to."""
    out = subprocess.run(command, env=env, capture_output=True, text=True)
    if out.returncode != 0:
        sys.exit(f"{command} failed:\n{out.stdout}{out.stderr}")
    lines = [line.split("\t") for line in out.stdout.splitlines()]
    return {name: (float(ms), int(rows), float(total)) for name, ms, rows, total in lines}


def whole(command, env, folder):
    """A run from start to exit: its seconds, the most memory it held in MB, and what it wrote."""
    start = time.perf_counter()
    child = subprocess.Popen(command, env=env)
    _, status, used = os.wait4(child.pid, 0)
    took = time.perf_counter() - start
    if status != 0:
        sys.exit(f"{command} failed: status {status}")
    with open(os.path.join(folder, "report.csv")) as f:
        rows = [line.strip().split(",") for line in f.readlines()[1:]]
    # Linux counts it in kB, macOS in bytes.
    peak = used.ru_maxrss / (1024 if sys.platform != "darwin" else 1024 * 1024)
    return took, peak, [(name, float(total), float(mean)) for name, total, mean in rows]


def close(a, b):
    return math.isclose(a, b, rel_tol=1e-9)


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--ds", default=os.path.join(REPO, "target", "release", "ds"))
    parser.add_argument("--rows", type=int, default=1_000_000)
    parser.add_argument("--rounds", type=int, default=7, help="of each operation, and of the whole program")
    args = parser.parse_args()

    binary = build(os.path.abspath(args.ds))
    folder = write_files(args.rows)
    peers = os.path.join(HERE, "peers.py")
    one = {**os.environ, "POLARS_MAX_THREADS": "1"}
    columns = {"Duckstruct": ([binary, folder], os.environ)}
    if importlib.util.find_spec("pandas"):
        columns["pandas"] = ([sys.executable, peers, "pandas", folder], os.environ)
    if importlib.util.find_spec("polars"):
        columns["Polars, one thread"] = ([sys.executable, peers, "polars", folder], one)
        columns[f"Polars, {os.cpu_count()} threads"] = ([sys.executable, peers, "polars", folder], os.environ)

    # One after the other: with threads, two at once would be in each other's way.
    found = {name: operations(command + [str(args.rounds)], env) for name, (command, env) in columns.items()}
    ours = found["Duckstruct"]
    for name, theirs in found.items():
        for operation, (_, rows, total) in theirs.items():
            if rows != ours[operation][1] or not close(total, ours[operation][2]):
                sys.exit(f"{name}'s {operation} gave {rows, total} and ours {ours[operation][1:]}")

    runs = {name: [] for name in columns}
    for _ in range(args.rounds):
        for name, (command, env) in columns.items():
            runs[name].append(whole(command + ["report"], env, folder))
    wrote = runs["Duckstruct"][0][2]
    for name, all_of_them in runs.items():
        for _, _, rows in all_of_them:
            same = len(rows) == len(wrote) and all(
                a[0] == b[0] and close(a[1], b[1]) and close(a[2], b[2]) for a, b in zip(rows, wrote)
            )
            if not same:
                sys.exit(f"{name}'s report was\n{rows}\nand ours\n{wrote}")

    def row(what, cells):
        print(f"| {what} | " + " | ".join(cells) + " |")

    row(f"{args.rows:,} rows, ms", columns)
    print("|---|" + "--:|" * len(columns))
    for operation, called in OPERATIONS.items():
        row(called, [f"{t[operation][0]:.1f}" for t in found.values()])
    print()
    row("A whole program", columns)
    print("|---|" + "--:|" * len(columns))
    row("From start to exit, ms", [f"{min(r[0] for r in all) * 1000:.0f}" for all in runs.values()])
    row("The most memory held, MB", [f"{min(r[1] for r in all):.0f}" for all in runs.values()])


if __name__ == "__main__":
    main()
