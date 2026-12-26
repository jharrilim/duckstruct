#!/usr/bin/env python3
"""Times the learning of `examples/language-model` against the same in Rust: see README.md."""

import argparse
import os
import re
import subprocess
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = ROOT / "examples/language-model"
OUT = ROOT / "target/bench/language-model"
# How far apart the losses may be: on the way, of a few names each, and at the end, of all those kept
# apart. The first is the same to every digit shown.
ON_THE_WAY = 0.1
AT_THE_END = 0.05


def build(ds):
    subprocess.run([ds, "compile", EXAMPLE], check=True, stdout=subprocess.DEVNULL)
    rust = ROOT / "bench/language-model/rust"
    subprocess.run(
        ["cargo", "build", "-q", "--release", "--target-dir", OUT], cwd=rust, check=True
    )


def run(command):
    """How long it took, the most memory it held in MB, and the losses it printed."""
    start = time.perf_counter()
    child = subprocess.Popen(command, stdout=subprocess.PIPE, text=True)
    printed = child.stdout.read()
    _, status, usage = os.wait4(child.pid, 0)
    took = time.perf_counter() - start
    if status != 0:
        sys.exit(f"{command[0]} failed:\n{printed}")
    return took, usage.ru_maxrss / 1024, [float(x) for x in re.findall(r"loss ([\d.]+)", printed)]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--ds", default=ROOT / "target/release/ds", help="the compiler to use")
    parser.add_argument("--rounds", type=int, default=5, help="how many times to run each")
    parser.add_argument("--steps", type=int, default=2000, help="how many steps to learn for")
    args = parser.parse_args()
    build(Path(args.ds).resolve())

    names, steps = EXAMPLE / "names.txt", str(args.steps)
    saved = OUT / "names.safetensors"
    commands = {
        "Duckstruct": [EXAMPLE / "output/llvm/language-model", "train", "-n", names, "-s", steps, "-m", saved],
        "Rust": [OUT / "release/language-model", names, steps],
    }
    best = {}
    for _ in range(args.rounds):
        losses = {}
        for language, command in commands.items():
            took, memory, losses[language] = run(command)
            before = best.get(language, (took, memory))
            best[language] = (min(before[0], took), min(before[1], memory))
        ours, theirs = losses["Duckstruct"], losses["Rust"]
        same = len(ours) == len(theirs) and ours[0] == theirs[0]
        apart = [abs(a - b) for a, b in zip(ours, theirs)]
        if not same or max(apart) > ON_THE_WAY or apart[-1] > AT_THE_END:
            sys.exit(f"they learned something else:\n{ours}\n{theirs}")

    print(f"| {args.steps:,} steps | Duckstruct | Rust |\n|---|--:|--:|")
    (ours, our_memory), (theirs, their_memory) = best["Duckstruct"], best["Rust"]
    print(f"| In all, s | {ours:.2f} | {theirs:.2f} |")
    print(f"| A step, ms | {ours / args.steps * 1000:.2f} | {theirs / args.steps * 1000:.2f} |")
    print(f"| The most memory held, MB | {our_memory:.0f} | {their_memory:.0f} |")
    print(f"| Loss at the end, of names kept apart | {losses['Duckstruct'][-1]:.3f} | {losses['Rust'][-1]:.3f} |")


if __name__ == "__main__":
    main()
