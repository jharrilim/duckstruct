#!/usr/bin/env python3
"""Run W3C's XML conformance test suite against the `xml` module, on both backends.

The suite isn't kept in this repository: this downloads it (once, into a cache folder), checks
its SHA-256, and runs every case in one Duckstruct program per backend. Run it by hand when
changing crates/std/ds/xml.ds:

    python3 tests/xml_conformance/run.py            # check against results.txt
    python3 tests/xml_conformance/run.py --update   # write results.txt from this run

Which cases apply, and what passing one means:

- XML 1.0 (fifth edition), with no external entities, read with namespaces (the module always
  reads them): a `valid` or `invalid` document must be read (the module doesn't validate), and
  when the suite gives its canonical form, what's read must print as exactly that; a `not-wf`
  document must be an error; an `error` case may be either.
- Cases that need an external entity or DTD, or that must be read without namespaces, are run
  too, but there's no single right outcome for them (the module never loads anything outside the
  text), so only what happened is recorded.

Every document read is also written with `stringify` and read again, and must be the same.
results.txt holds each case's outcome. A run fails if any case's outcome differs from it, or if
any case that applies doesn't pass, so a change that breaks a case is never missed.
"""

import argparse
import hashlib
import json
import os
import re
import subprocess
import sys
import tarfile
import tempfile

URL = "https://www.w3.org/XML/Test/xmlts20130923.tar.gz"
SHA256 = "9b61db9f5dbffa545f4b8d78422167083a8568c59bd1129f94138f936cf6fc1f"
HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
RESULTS = os.path.join(HERE, "results.txt")
PROGRAM = os.path.join(HERE, "canonical.ds")


def fetch(cache):
    """The suite's folder, downloaded and unpacked into `cache` if it isn't there yet."""
    root = os.path.join(cache, "xmlconf")
    if os.path.exists(os.path.join(root, "xmlconf.xml")):
        return root
    os.makedirs(cache, exist_ok=True)
    archive = os.path.join(cache, "xmlts.tar.gz")
    if not os.path.exists(archive):
        print(f"downloading {URL}", file=sys.stderr)
        subprocess.run(["curl", "-sSfL", "-o", archive, URL], check=True)
    digest = hashlib.sha256(open(archive, "rb").read()).hexdigest()
    if digest != SHA256:
        os.remove(archive)
        sys.exit(f"{archive}: SHA-256 is {digest}, not {SHA256}")
    with tarfile.open(archive) as tar:
        tar.extractall(cache, filter="data")
    return root


TOKEN = re.compile(r"<!--.*?-->|<TESTCASES\b([^>]*)>|</TESTCASES>|<TEST\b([^>]*)>|&([\w.-]+);", re.S)
ATTR = re.compile(r"""([\w:-]+)\s*=\s*(?:"([^"]*)"|'([^']*)')""")
ENTITY = re.compile(r"""<!ENTITY\s+([\w.-]+)\s+SYSTEM\s+["']([^"']+)["']\s*>""")


def attrs(text):
    return {k: a or b for k, a, b in ATTR.findall(text)}


def cases(path, out):
    """Every <TEST> in the catalog at `path` and those it includes. A test's file is found from
    the catalog that lists it, and that catalog's own xml:base (the top catalog's xml:base for
    the files it includes isn't always right)."""
    text = open(path, encoding="utf-8", errors="replace").read()
    entities = dict(ENTITY.findall(text))
    here = os.path.dirname(path)
    bases = [""]
    for m in TOKEN.finditer(text):
        token = m.group(0)
        if token.startswith("<!--"):
            continue
        if m.group(1) is not None:
            bases.append(os.path.join(bases[-1], attrs(m.group(1)).get("xml:base", "")))
        elif token == "</TESTCASES>":
            bases.pop()
        elif m.group(2) is not None:
            test = attrs(m.group(2))
            folder = os.path.join(here, bases[-1])
            test["file"] = os.path.normpath(os.path.join(folder, test["URI"]))
            if "OUTPUT" in test:
                test["output"] = os.path.normpath(os.path.join(folder, test["OUTPUT"]))
            out.append(test)
        elif m.group(3) in entities:
            cases(os.path.join(here, entities[m.group(3)]), out)
    return out


def kind(test):
    """`applies`, `other` (external entities, or read without namespaces), or None for a case
    outside XML 1.0's fifth edition."""
    version = test.get("VERSION", "1.0")
    recommendation = test.get("RECOMMENDATION", "XML1.0")
    if "1.1" in version or recommendation in ("XML1.1", "NS1.1"):
        return None
    if "EDITION" in test and "5" not in test["EDITION"].split():
        return None
    if test.get("ENTITIES", "none") != "none" or test.get("NAMESPACE") == "no":
        return "other"
    return "applies"


def expected_canonical(test):
    """The canonical form the suite gives, without the DOCTYPE some have: it has notations, and
    is put after processing instructions from the DTD's internal subset, neither of which the
    module keeps (the DTD's instructions aren't the document's nodes)."""
    text = open(test["output"], "rb").read().decode("utf-8")
    doctype = re.match(r"((?:<\?.*?\?>)*)<!DOCTYPE[^\[]*\[.*?\]>\n?", text, re.S)
    if not doctype:
        return text
    source = open(test["file"], "rb").read()
    before = len(re.findall(rb"<\?(?!xml\s)", source[:source.find(b"<!DOCTYPE")]))
    instructions = re.findall(r"<\?.*?\?>", doctype.group(1), re.S)
    return "".join(instructions[:before]) + text[doctype.end():]


def run(ds, target, chosen, work):
    """Each case's outcome on `target`: ("ok", canonical form) or ("error", message)."""
    # Hex for a native run and Latin-1 text for JavaScript: each backend has a way of
    # turning text into bytes that's slow on large cases (see canonical.ds).
    def given(data):
        if target == "llvm":
            return {"hex": data.hex(), "text": ""}
        return {"hex": "", "text": data.decode("latin-1")}
    payload = {"cases": [{"id": t["ID"], **given(open(t["file"], "rb").read())} for t in chosen]}
    literal = json.dumps(json.dumps(payload)).replace("$", "\\$")
    source = open(PROGRAM).read().replace("CASES_JSON", literal)
    program = os.path.join(work, f"conformance_{target}.ds")
    open(program, "w").write(source)
    done = subprocess.run([ds, "run", "--target", target, program], capture_output=True, text=True, cwd=work)
    if done.returncode != 0:
        sys.exit(f"the {target} run failed:\n{done.stdout[-2000:]}\n{done.stderr[-4000:]}")
    got, round_trips = {}, {}
    for line in done.stdout.splitlines():
        test_id, outcome, detail = line.split("\t", 2)
        if outcome == "round":
            round_trips[test_id] = detail
        else:
            got[test_id] = (outcome, json.loads(detail) if outcome == "ok" else detail)
    return got, round_trips


# Cases where the module deliberately does something the suite doesn't expect, and why. Each is
# listed in docs/design/data-formats.md too. One passes when the module does what's said here.
DELIBERATE = {
    "rmt-e3e-13": ("error", "refers to an entity that isn't declared, where a parameter entity "
                   "reference makes that only a validity error: the module refuses an entity it "
                   "can't expand rather than dropping it, as it does an external entity"),
}


def judge(test, outcome):
    """The case's result: `pass` or `FAIL ...` for a case that applies, else what happened."""
    status, detail = outcome
    if test["ID"] in DELIBERATE:
        return "deliberate" if status == DELIBERATE[test["ID"]][0] else f"FAIL (expected {DELIBERATE[test['ID']][0]})"
    if test["kind"] == "other":
        return status
    if test["TYPE"] == "not-wf":
        return "pass" if status == "error" else "FAIL (read, but isn't well-formed)"
    if test["TYPE"] == "error":
        return "pass"
    if status == "error":
        return f"FAIL ({detail})"
    if "output" in test and detail != expected_canonical(test):
        return "FAIL (read differently from the suite's canonical form)"
    return "pass"


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("--update", action="store_true", help="write results.txt from this run")
    parser.add_argument("--ds", default=os.path.join(REPO, "target", "debug", "ds"), help="the ds binary")
    parser.add_argument("--cache", default=os.path.join(os.path.expanduser("~"), ".cache", "duckstruct", "xmlts"))
    parser.add_argument("--target", choices=["js", "llvm", "both"], default="both")
    parser.add_argument("--only", metavar="REGEX", help="run only the cases whose ID matches REGEX (and don't check results.txt)")
    parser.add_argument("--outcomes", metavar="FILE", help="write each case's outcome and message (or canonical form) to FILE")
    parser.add_argument("-v", "--verbose", action="store_true", help="list every case that doesn't pass, with why")
    args = parser.parse_args()

    root = fetch(args.cache)
    chosen = []
    for test in cases(os.path.join(root, "xmlconf.xml"), []):
        test["kind"] = kind(test)
        if test["kind"] and (not args.only or re.search(args.only, test["ID"])):
            chosen.append(test)

    targets = ["js", "llvm"] if args.target == "both" else [args.target]
    ds = os.path.abspath(args.ds)
    with tempfile.TemporaryDirectory() as work:
        both = {target: run(ds, target, chosen, work) for target in targets}
    runs = {target: got for target, (got, _) in both.items()}

    if args.outcomes:
        with open(args.outcomes, "w") as out:
            for test in chosen:
                status, detail = runs[targets[0]][test["ID"]]
                out.write(f"{test['ID']}\t{test['kind']}\t{test['TYPE']}\t{status}\t{detail!r}\n")

    lines = []
    # Every document read, written with `stringify` and read again, is the same.
    problems = [f"{test_id} ({target}): {why}" for target, (_, rounds) in both.items() for test_id, why in rounds.items()]
    for test in chosen:
        results = {target: judge(test, runs[target][test["ID"]]) for target in targets}
        result = results[targets[0]]
        # The same document read the same way, error messages included.
        outcomes = {target: runs[target][test["ID"]] for target in targets}
        if len(set(outcomes.values())) > 1:
            problems.append(f"{test['ID']}: the backends differ: {outcomes}")
        if result.startswith("FAIL"):
            problems.append(f"{test['ID']} ({test['TYPE']}): {result}")
        recorded = "fail" if result.startswith("FAIL") else result
        lines.append(f"{test['ID']}\t{test['kind']}\t{test['TYPE']}\t{recorded}")

    applies = [t for t in chosen if t["kind"] == "applies"]
    passed = sum(1 for line in lines if line.split("\t")[1] == "applies" and line.endswith("\tpass"))
    deliberate = [t["ID"] for t in applies if t["ID"] in DELIBERATE]
    print(f"{passed} of {len(applies)} cases that apply pass, and {len(deliberate)} differ deliberately"
          f" ({', '.join(deliberate)}); {len(chosen) - len(applies)} others run ({', '.join(targets)})")
    read = sum(1 for test in chosen if runs[targets[0]][test["ID"]][0] == "ok")
    print(f"{read} documents read, each written with `stringify` and read back the same unless listed")

    if args.only:
        pass
    elif args.update:
        header = "# The W3C XML suite's outcome for each case: tests/xml_conformance/run.py --update writes this.\n"
        open(RESULTS, "w").write(header + "\n".join(lines) + "\n")
    else:
        old = [line for line in open(RESULTS).read().splitlines() if not line.startswith("#")] if os.path.exists(RESULTS) else []
        before = {line.split("\t")[0]: line for line in old}
        changed = [f"{line.split(chr(9))[0]}: was {before.get(line.split(chr(9))[0], 'missing')!r}, now {line!r}"
                   for line in lines if before.get(line.split("\t")[0]) != line]
        if changed:
            problems = [f"changed from results.txt: {c}" for c in changed] + problems

    shown = problems if args.verbose else problems[:40]
    for problem in shown:
        print(problem)
    if len(shown) < len(problems):
        print(f"... and {len(problems) - len(shown)} more (-v lists them all)")
    sys.exit(1 if problems and not args.update else 0)


if __name__ == "__main__":
    main()
