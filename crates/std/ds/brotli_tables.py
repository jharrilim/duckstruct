"""Makes brotli_tables.ds from Google's sources (https://github.com/google/brotli): the words that Brotli's streams can
name without holding them, and how they're changed. RFC 7932 has the same in its appendices.

  python3 crates/std/ds/brotli_tables.py c/common > crates/std/ds/brotli_tables.ds
"""
import re, sys

from literal import literal

folder = sys.argv[1]
words = open(f"{folder}/dictionary.bin", "rb").read()
assert len(words) == 122784
transform = open(f"{folder}/transform.c").read()
context = open(f"{folder}/context.c").read()
kinds = """IDENTITY OMIT_LAST_1 OMIT_LAST_2 OMIT_LAST_3 OMIT_LAST_4 OMIT_LAST_5 OMIT_LAST_6 OMIT_LAST_7 OMIT_LAST_8 OMIT_LAST_9
UPPERCASE_FIRST UPPERCASE_ALL OMIT_FIRST_1 OMIT_FIRST_2 OMIT_FIRST_3 OMIT_FIRST_4 OMIT_FIRST_5 OMIT_FIRST_6 OMIT_FIRST_7 OMIT_FIRST_8 OMIT_FIRST_9""".split()

text = "".join(re.findall(r'"((?:[^"\\]|\\.)*)"', re.sub(r"/\*.*?\*/", "", transform[transform.index("kPrefixSuffix[217]"):transform.index("kPrefixSuffixMap")], flags=re.S)))
affixes = re.sub(r"\\(x[0-9a-f]{2}|[0-7]{1,3}|.)", lambda m: chr(int(m[1][1:], 16)) if m[1][0] == "x" else chr(int(m[1], 8)) if m[1].isdigit() else {"n": "\n", "t": "\t"}.get(m[1], m[1]), text)
affixes = affixes.encode("latin-1") + b"\0"
assert len(affixes) == 217, len(affixes)
starts = bytes(int(x, 16) for x in re.findall(r"0x([0-9A-F]{2})\b", transform[transform.index("kPrefixSuffixMap[50]"):transform.index("/* RFC 7932 transforms */")]))
assert len(starts) == 50
changes = bytes(int(x) for row in re.findall(r"(\d+), BROTLI_TRANSFORM_(\w+), (\d+)", transform) for x in (row[0], kinds.index(row[1]), row[2]))
assert len(changes) == 121 * 3, len(changes)
table = context[context.index("_kBrotliContextLookupTable[2048]"):]
contexts = bytes(int(x) for x in re.findall(r"\b\d+\b", re.sub(r"/\*.*?\*/", "", table[table.index("{"):table.index("}")], flags=re.S)))
assert len(contexts) == 2048, len(contexts)

print(f"""// Made by brotli_tables.py from Google's sources of Brotli.
// Copyright (c) 2009, 2010, 2013-2016 by the Brotli Authors, under the MIT license: see brotli_tables.NOTICE.

// The words, those of 4 letters first, then those of 5, up to 24.
let __WORDS = {literal(words)}

// What goes before and after a word: a length and that many bytes, one after another, and where each starts.
let __AFFIXES = {literal(affixes)}
let __AFFIX_STARTS = {literal(starts)}

// The ways a word is changed: what goes before it, what's done to it, and what goes after.
let __CHANGES = {literal(changes)}

// Which of 64 kinds a place is by the two bytes before it, in each of 4 ways: 256 for the last byte, and 256 for the one before it.
let __CONTEXTS = {literal(contexts)}""")
