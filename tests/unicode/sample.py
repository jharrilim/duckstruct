"""Makes tests/programs/unicode_samples.ds from a sample of Unicode's own tests.

  python3 tests/unicode/sample.py DIR [EVERY] > tests/programs/unicode_samples.ds

`DIR` has GraphemeBreakTest.txt, WordBreakTest.txt, LineBreakTest.txt, BidiCharacterTest.txt and
NormalizationTest.txt, of the version that crates/std/ds/unicode_tables.ds is of: from
https://www.unicode.org/Public/<version>/ucd/, or ICU's source/test/testdata. With `EVERY` 1, it's all of them, which
is what to run after changing `unicode` (the program that makes takes a minute to compile).
"""

import sys

folder = sys.argv[1]
every = int(sys.argv[2]) if len(sys.argv) > 2 else 0


def lines(name, step):
    with open(f"{folder}/{name}.txt", encoding="utf-8") as file:
        rows = [l.split("#")[0].strip() for l in file if not l.startswith(("#", "@"))]
    # (A surrogate alone isn't text.)
    rows = [r for r in rows if r and " D800" not in " " + r]
    return rows[:: every or step]


def breaks(name, step):
    # A space between what's together, and a bar between what isn't.
    out = []
    for row in lines(name, step):
        inside = row.split()[1:-1]
        out.append("".join({"÷": "|", "×": " "}.get(part, part) for part in inside))
    return out


def bidi(step):
    out = []
    for row in lines("BidiCharacterTest", step):
        codes, way, _, levels, order = row.split(";")
        out.append(";".join([codes, way, levels, order]))
    return out


def put(name, rows):
    print(f'let {name} = "' + "\\\n".join(r + "\\n" for r in rows).replace("\\\n", "") + '"\n')


print(
    """// Samples of Unicode's own tests of `unicode`, made by tests/unicode/sample.py.
// (Copyright Unicode, Inc., https://www.unicode.org/terms_of_use.html)
use unicode
use unicode::{ Direction }
"""
)
put("graphemes", breaks("GraphemeBreakTest", 2))
put("words", breaks("WordBreakTest", 5))
put("line_breaks", breaks("LineBreakTest", 40))
put("bidi", bidi(150))
put("normal", [";".join(r.split(";")[:5]) for r in lines("NormalizationTest", 50)])
print(
    """f code(hex: string): i32 = for c in hex.chars() |0| |n| n * 16 + { let k = c.code() as i32; if k < 58 { k - 48 } else { k - 55 } }
f text(codes: string): string = (for w in codes.words() { from_code(code(w) as u32) }).join("")
f shown(numbers: [i32]): string = (for n in numbers { "${n}" }).join(" ")

// Counts the lines that `check` says are right, and prints what it says of those that aren't.
f checked(name: string, all: string, check: f(string): string) = {
  let rows = for row in all.split("\\n") where row != "" { row }
  let wrong = for row in rows where check(row) != "" { print("${name}: ${row}: ${check(row)}"); row }
  print("${name}: ${rows.length()} tried, ${wrong.length()} wrong")
}

// `from` is 1 where the start of a text isn't said to be a break.
f breaks(find: f(string): [i32], from: i32): f(string): string = f(row: string): string = {
  let parts = row.split("|")
  let (want, _) = for part in parts |(if from == 0 { [0] } else { [] }, 0)| |(ends, at)| {
    let end = at + part.words().length()
    (ends.push(end), end)
  }
  let got = find(text(row.replace("|", " ")))
  if got == want { "" } else { shown(got) }
}

checked("characters", graphemes, breaks(f(s) = unicode::grapheme_breaks(s), 0))
checked("words", words, breaks(f(s) = unicode::word_breaks(s), 0))
checked("line breaks", line_breaks, breaks(f(s) = (for b in unicode::line_breaks(s) { b.at }), 1))
checked("directions", bidi, f(row: string): string = {
  let parts = row.split(";")
  let way = if parts[1] == "0" { Direction::LeftToRight } else if parts[1] == "1" { Direction::RightToLeft } else { Direction::Auto }
  let levels = unicode::levels(text(parts[0]), way)
  // (Those with an `x` aren't shown.)
  let want = parts[2].words()
  let kept = for (i, w) in want.enumerate() where w != "x" { i }
  let same = levels.length() == want.length() && (for i in kept |true| |same| same && "${levels[i]}" == want[i])
  let order = for i in unicode::visual_order(for i in kept { levels[i] }) { kept[i] }
  if same && shown(order) == parts[3].words().join(" ") { "" } else { "${shown(levels)}; ${shown(order)}" }
})
checked("normal forms", normal, f(row: string): string = {
  let c = for part in row.split(";") { text(part) }
  let composed = unicode::nfc(c[0]) == c[1] && unicode::nfc(c[1]) == c[1] && unicode::nfc(c[2]) == c[1] && unicode::nfc(c[3]) == c[3] && unicode::nfc(c[4]) == c[3]
  let apart = unicode::nfd(c[0]) == c[2] && unicode::nfd(c[1]) == c[2] && unicode::nfd(c[2]) == c[2] && unicode::nfd(c[3]) == c[4] && unicode::nfd(c[4]) == c[4]
  if composed && apart { "" } else { "nfc ${composed}, nfd ${apart}" }
})"""
)
