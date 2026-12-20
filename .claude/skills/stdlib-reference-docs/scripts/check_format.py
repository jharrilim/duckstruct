#!/usr/bin/env python3
"""Check the reference pages' shape, run from the repository's root:

    python3 .claude/skills/stdlib-reference-docs/scripts/check_format.py

For each page: the table-of-contents front matter, an Index, index descriptions that match
their entries' first sentences (they may stop at a comma or colon, and drop links), entries
and type methods in alphabetical order, a signature at the top of each entry, and "gives" or
"panic" near a value. Lines it prints are things to look at, not all of them wrong.
"""
import re, glob, os
for p in sorted(glob.glob("site/src/content/docs/docs/reference/*.md")):
    s = open(p).read(); name = os.path.basename(p); issues = []
    if "maxHeadingLevel: 4" not in s: issues.append("no toc front matter")
    if "\n## Index\n" not in s: issues.append("no Index")
    body = re.sub(r"```.*?```", "", s, flags=re.S)
    for w in re.findall(r"[^\n]*\b(?:gives?|giving|panics?)\b[^\n]*", body, flags=re.I):
        if re.search(r"\b(gives?|panics?)\b", w) and re.search(r"returns?|value|`", w): issues.append("word: " + w.strip()[:100])
    # sections
    secs = re.split(r"\n## ", s)
    idx = next((x for x in secs if x.startswith("Index")), "")
    rows = re.findall(r"^\| \[`([^`]+)`\]\(#([^)]+)\) \| (.*) \|$", idx, flags=re.M)
    # entries
    entries = {}
    for m in re.finditer(r"\n(###|####) `([^`]+)`[^\n]*\n(.*?)(?=\n#{2,4} |\Z)", s, flags=re.S):
        txt = m.group(3)
        txt2 = re.sub(r"```.*?```", "", txt, flags=re.S).strip()
        first = txt2.split("\n\n")[0].replace("\n", " ")
        entries.setdefault(m.group(2), (first, txt.lstrip().startswith("```duckstruct nocheck"), m.group(1)))
    for nm, anchor, desc in rows:
        if nm not in entries: issues.append(f"index row {nm} has no entry"); continue
        f = re.sub(r"\[([^\]]+)\]\([^)]+\)", r"\1", entries[nm][0]); d = re.sub(r"\[([^\]]+)\]\([^)]+\)", r"\1", desc).rstrip(".")
        if not (f.startswith(d) and (len(f) == len(d) or f[len(d)] in ".,:;(" or f[len(d):].startswith(" ("))):
            issues.append(f"desc mismatch {nm}: idx={desc[:60]!r} entry={f[:60]!r}")
    for nm,(f,sig,lvl) in entries.items():
        if not sig: issues.append(f"no signature first: {nm}")
    # alphabetical within each ## section
    for sec in secs[1:]:
        title = sec.split("\n")[0]
        if title in ("Index","Notes","See also"): continue
        h3 = [n for n in re.findall(r"^### `([^`]+)`", sec, flags=re.M)]
        key = lambda n: n.lower().split(".")[-1] if title.startswith("Methods on") else n.lower()
        if h3 != sorted(h3, key=key): issues.append(f"order in {title}: {h3}")
        for blk in re.split(r"\n### ", sec)[1:]:
            h4 = re.findall(r"^#### `[^`.]+[.:]+([^`]+)`", blk, flags=re.M)
            if h4 != sorted(h4, key=str.lower): issues.append(f"h4 order in {blk.split(chr(10))[0]}: {h4}")
    print(f"== {name}: {len(issues)}"); [print("   ", i) for i in issues]
