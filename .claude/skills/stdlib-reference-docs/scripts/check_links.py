#!/usr/bin/env python3
"""Check every link and #anchor between the built site's pages. Build the site first
(`cd site && npx astro build`), then run from the repository's root:

    python3 .claude/skills/stdlib-reference-docs/scripts/check_links.py

Prints each broken link, and exits 1 if there are any.
"""
import re, os, sys, glob
dist = "site/dist"
pages = {}
for f in glob.glob(dist + "/**/index.html", recursive=True):
    url = "/" + os.path.relpath(os.path.dirname(f), dist).strip(".") 
    url = url.rstrip("/") + "/"
    url = url.replace("//", "/")
    pages[url] = f
ids = {u: set(re.findall(r' id="([^"]+)"', open(f).read())) for u, f in pages.items()}
bad = 0
for u, f in sorted(pages.items()):
    html = open(f).read()
    for href in re.findall(r'href="([^"]+)"', html):
        if href.startswith(("http", "mailto", "//")) or href.endswith((".css", ".js", ".svg", ".png", ".ico", ".xml", ".webmanifest")): continue
        path, _, frag = href.partition("#")
        if path == "": target = u
        else:
            target = os.path.normpath(os.path.join(u, path)) if not path.startswith("/") else path
            target = target.rstrip("/") + "/"
            # strip base
        t2 = target
        for base in ("/duckstruct",):
            if t2.startswith(base + "/"): t2 = t2[len(base):]
        if t2 not in pages:
            print(f"{u}: missing page {href}"); bad += 1; continue
        if frag and frag not in ids[t2]:
            print(f"{u}: missing anchor {href}"); bad += 1
print("broken:", bad, "pages:", len(pages))
sys.exit(1 if bad else 0)
