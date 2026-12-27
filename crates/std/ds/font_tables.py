"""Makes font_tables.ds, by which `font` finds the syllables of the scripts whose letters are put in another order.

  python3 crates/std/ds/font_tables.py ppucd.txt MS_USE > crates/std/ds/font_tables.ds

`MS_USE` is the folder of that name in HarfBuzz's sources (src/ms-use): Microsoft's changes to Unicode's data for its
Universal Shaping Engine. What each letter is and what a syllable is are HarfBuzz's own rules, from its gen-indic-table.py,
gen-use-table.py and hb-ot-shaper-*-machine.rl. Their notices are in font_tables.NOTICE.
"""
import sys

from unicode_data import at, literal, names, out, printed, table

folder = sys.argv[2]


def listed(name):
    for line in open(f"{folder}/{name}", encoding="utf-8"):
        fields = [f.strip() for f in line.split("#")[0].split(";")]
        if len(fields) > 1: yield fields


# ---- What each letter is, for the scripts of India, Khmer and Burmese ----

# (A few that only one of the three has go by another's name: IV is V, DB is N, GB is PLACEHOLDER and VD is A.)
KINDS = """X C V N H ZWNJ ZWJ M SM A PLACEHOLDER CIRCLE RS MPst Repha Ra CM Symbol CS SMPst VAbv VBlw VPre VPst
Robatic Xgroup Ygroup As MH MR MW MY PT VS ML""".split()
PLACES = "START REPH PRE_M PRE_C BASE AFTER_MAIN ABOVE BEFORE_SUB BELOW AFTER_SUB BEFORE_POST POST AFTER_POST SMVD END".split()
K, W = names("__K_", KINDS), names("__AT_", PLACES)
BLOCKS = dict(ASCII="", Latin_1_Sup="", Devanagari="Deva", Bengali="Beng", Gurmukhi="Guru", Gujarati="Gujr", Oriya="Orya", Tamil="Taml", Telugu="Telu",
    Kannada="Knda", Malayalam="Mlym", Myanmar="Mymr", Khmer="Khmr", Vedic_Ext="", Punctuation="", Super_And_Sub="", Devanagari_Ext="", Myanmar_Ext_A="Mymr",
    Myanmar_Ext_B="Mymr", Myanmar_Ext_C="Mymr")
kinds = dict(Other="X", Avagraha="Symbol", Bindu="SM", Brahmi_Joining_Number="PLACEHOLDER", Cantillation_Mark="A", Consonant="C", Consonant_Dead="C",
    Consonant_Final="CM", Consonant_Head_Letter="C", Consonant_Initial_Postfixed="C", Consonant_Killer="M", Consonant_Medial="CM", Consonant_Placeholder="PLACEHOLDER",
    Consonant_Preceding_Repha="Repha", Consonant_Prefixed="X", Consonant_Subjoined="CM", Consonant_Succeeding_Repha="CM", Consonant_With_Stacker="CS",
    Gemination_Mark="SM", Invisible_Stacker="H", Joiner="ZWJ", Modifying_Letter="X", Non_Joiner="ZWNJ", Nukta="N", Number="PLACEHOLDER", Number_Joiner="PLACEHOLDER",
    Pure_Killer="M", Register_Shifter="RS", Syllable_Modifier="SM", Tone_Letter="X", Tone_Mark="N", Virama="H", Visarga="SM", Vowel="V", Vowel_Dependent="M",
    Vowel_Independent="V")
sides = dict(NA="END", Left="PRE_C", Top="ABOVE", Bottom="BELOW", Right="POST", Bottom_And_Right="POST", Left_And_Right="POST", Top_And_Bottom="BELOW",
    Top_And_Bottom_And_Left="BELOW", Top_And_Bottom_And_Right="POST", Top_And_Left="ABOVE", Top_And_Left_And_Right="POST", Top_And_Right="POST",
    Overstruck="AFTER_MAIN", Visual_Order_Left="PRE_M")
own = {}
for kind, codes in dict(
    VS="FE00-FE0F", PLACEHOLDER="2015 2022 25FB-25FE 09FC 0C80 0D04 17D9 104A", Ra="0930 09B0 09F0 0A30 0AB0 0B30 0BB0 0C30 0CB0 0D30 179A 1004 101B 105A",
    SM="0953 0954 11301-11303 1038 1087-108D 108F 109A-109C", MPst="0A40", C="0A72 0A73 104E", A="1CE2-1CE8 1CED 1032 1036",
    Symbol="A8F2-A8F7 1CE9-1CEC 1CEE-1CF1", M="0A51", N="1133B 1133C 0AFB 0B55", CIRCLE="25CC", Robatic="17CC 17C9 17CA", Xgroup="17C6 17CB 17CD-17D1",
    Ygroup="17C7 17C8 17DD 17D3", As="103A", MH="103E", ML="1060", MR="103C", MW="103D 1082", MY="103B 105E 105F", PT="1063 1064 1069-106D AA7B",
).items():
    for part in codes.split():
        ends = [int(x, 16) for x in part.split("-")]
        for c in range(ends[0], ends[-1] + 1): own[c] = kind


# Where a vowel sign goes among what's round its letter, by which side it's on.
def beside(c, side, script):
    if side == "PRE_C": return "PRE_M"
    late = dict(POST="Beng Guru Gujr Orya Taml Mlym", ABOVE="Guru", BELOW="Guru Gujr Taml Mlym")[side]
    if script in late.split(): return "AFTER_POST"
    if side == "ABOVE" and script == "Orya": return "AFTER_MAIN"
    if script == "Telu" and (side != "POST" or c <= 0x0C42): return "BEFORE_SUB"
    if script == "Knda" and (side != "POST" or c < 0x0CC3 or c > 0x0CD6): return "BEFORE_SUB"
    return "AFTER_SUB"


def indic(c):
    script = BLOCKS.get(at(c, "blk")) if at(c, "gc", "Cn") != "Cn" else None
    if script is None and c not in own: return "X", "END"
    kind, place = kinds[at(c, "InSC", "Other")] if script is not None else "X", sides[at(c, "InPC", "NA")] if script is not None else "END"
    if kind == "SM" and place == "END": kind = "SMPst"
    kind = own.get(c, kind)
    if kind not in "CM SM RS H M MPst".split(): place = "END"
    if kind in "C CS Ra CM V PLACEHOLDER CIRCLE".split(): place = "BASE"
    elif kind in ("M", "MPst"):
        if script in ("Khmr", "Mymr"): kind = dict(PRE_C="VPre", ABOVE="VAbv", BELOW="VBlw", POST="VPst")[place]
        else: place = beside(c, place, script)
    elif kind in "SM SMPst A Symbol".split(): place = "SMVD"
    return kind, dict([(0x0A51, "BELOW"), (0x0B01, "BEFORE_SUB")]).get(c, place)


both = sorted({indic(c) for c in range(0x110000)}, key=lambda b: (K[b[0]], W[b[1]]))
table("__INDIC", lambda c: both.index(indic(c)), "Which of the next a letter of one of India's scripts, Khmer or Burmese is.")
out.append("// What it is in a syllable (`__K_`), and where that goes (`__AT_`).\npub let __INDIC_KINDS = %s\npub let __INDIC_PLACES = %s"
    % (literal(bytes(K[k] for k, _ in both)), literal(bytes(W[p] for _, p in both))))

# ---- And for the rest ----

USE = """O B N GB CGJ SUB H HN ZWNJ WJ R CS IS Sk G J SB SE HVM HM HR RK FAbv FBlw FPst MAbv MBlw MPst MPre CMAbv CMBlw VAbv VBlw VPst VPre
VMAbv VMBlw VMPst VMPre SMAbv SMBlw FMAbv FMBlw FMPst""".split()
U = names("__U_", USE)
syllabic, positional = {}, {}
for name, to in ("IndicSyllabicCategory-Additional.txt", syllabic), ("IndicPositionalCategory-Additional.txt", positional):
    for fields in listed(name):
        ends = [int(x, 16) for x in fields[0].split("..")]
        for c in range(ends[0], ends[-1] + 1): to[c] = fields[1]
ABOVE, BELOW, RIGHT = ("Top",), ("Bottom", "Overstruck"), ("Right",)
SIDES = dict(
    F=dict(Abv=ABOVE, Blw=BELOW, Pst=RIGHT), CM=dict(Abv=ABOVE, Blw=BELOW), SM=dict(Abv=ABOVE, Blw=BELOW), FM=dict(Abv=ABOVE, Blw=BELOW, Pst=("NA",)),
    M=dict(Abv=ABOVE, Blw=("Bottom", "Bottom_And_Left", "Bottom_And_Right"), Pst=RIGHT, Pre=("Left", "Top_And_Bottom_And_Left")),
    V=dict(Abv=("Top", "Top_And_Bottom", "Top_And_Bottom_And_Right", "Top_And_Right"), Blw=BELOW + ("Bottom_And_Right",), Pst=RIGHT,
        Pre=("Left", "Top_And_Left", "Top_And_Left_And_Right", "Left_And_Right")),
    VM=dict(Abv=ABOVE, Blw=BELOW, Pst=RIGHT, Pre=("Left",)),
)


def universal(c):
    if at(c, "gc", "Cn") == "Cn": return "WJ" if at(c, "DI", False) else "O"
    if at(c, "sc") in ("Arab", "Laoo", "Samr", "Syrc", "Thai"): return "O"
    is_, side, gc, joins, unseen = syllabic.get(c, at(c, "InSC", "Other")), positional.get(c, at(c, "InPC", "NA")), at(c, "gc", "Cn"), at(c, "jt", "U"), at(c, "DI", False)
    if is_ == "Consonant_Final_Modifier": is_ = "Syllable_Modifier"
    if side == "Not_Applicable": side = "NA"
    if 0x1CE2 <= c <= 0x1CE8: is_ = "Cantillation_Mark"
    if c in (0x0F18, 0x0F19, 0x0F3E, 0x0F3F): is_ = "Vowel_Dependent"
    if c == 0x1CED: is_ = "Tone_Mark"
    if c in (0x11302, 0x11303, 0x114C1): side = "Top"
    letter = gc == "Lo"
    simple = dict(Consonant_Placeholder="GB", Brahmi_Joining_Number="N", Consonant_Succeeding_Repha="F", Syllable_Modifier="FM", Consonant_Initial_Postfixed="M",
        Nukta="CM", Gemination_Mark="CM", Consonant_Killer="CM", Consonant_With_Stacker="CS", Virama="H", Number_Joiner="HN", Hieroglyph="G", Hieroglyph_Joiner="J",
        Hieroglyph_Mirror="HR", Hieroglyph_Modifier="HM", Hieroglyph_Mark_Begin="SB", Hieroglyph_Segment_Begin="SB", Hieroglyph_Mark_End="SE",
        Hieroglyph_Segment_End="SE", Invisible_Stacker="IS", Non_Joiner="ZWNJ", Reordering_Killer="RK", Consonant_Preceding_Repha="R", Consonant_Prefixed="R",
        Symbol_Modifier="SM", Pure_Killer="V", Tone_Mark="VM", Cantillation_Mark="VM", Register_Shifter="VM", Visarga="VM", Number="B", Consonant="B",
        Consonant_Head_Letter="B", Tone_Letter="B", Vowel_Independent="B")
    marks = dict(Consonant_Final="F", Consonant_Medial="M", Consonant_Subjoined="SUB", Vowel="V", Vowel_Dependent="V", Bindu="VM")
    if c == 0x0DCA: k = "HVM"
    elif c == 0x1A60: k = "Sk"
    elif is_ == "Joiner" or unseen and gc in ("Mc", "Me", "Mn"): k = "CGJ"
    elif joins in ("C", "D", "L", "R"): k = "B"
    elif is_ in simple: k = simple[is_]
    elif is_ in marks: k = "B" if letter else marks[is_]
    elif is_ == "Avagraha": k = "B" if letter else "O"
    elif unseen and is_ == "Other" and c not in (0x115F, 0x1160, 0x3164, 0xFFA0, 0x1BCA0, 0x1BCA1, 0x1BCA2, 0x1BCA3): k = "WJ"
    else: k = "O"
    if k in SIDES:
        ends = [end for end, all in SIDES[k].items() if side in all]
        assert len(ends) == 1, (hex(c), k, is_, side)
        k += ends[0]
    return k


table("__UNIVERSAL", lambda c: U[universal(c)], "What a letter of any other script is in a syllable (`__U_`).")

bad = bytearray()
for fields in sorted(listed("IndicShapingInvalidCluster.txt"), key=lambda f: [int(x, 16) for x in f[0].split()]):
    codes = [int(x, 16) for x in fields[0].split()]
    assert 2 <= len(codes) <= 3, codes
    for c in codes + [0] * (3 - len(codes)): bad += c.to_bytes(3, "big")
out.append("// Letters and signs that look like another letter together, two or three of them, and are kept apart by a dotted circle before the last.\npub let __APART = " + literal(bad))


# ---- What's a syllable ----

# Patterns: names, one after the other, with `|`, `*`, `+`, `?` and brackets. They're made into a table of what to go
# to from each state by each kind of letter.
def parsed(text, rules, letters):
    tokens = [t for t in "".join(f" {c} " if c in "()|*+?" else c for c in text).split()]
    def either():
        all = [row()]
        while tokens and tokens[0] == "|": tokens.pop(0); all.append(row())
        return ("or", all)
    def row():
        all = []
        while tokens and tokens[0] not in "|)":
            t = tokens.pop(0)
            if t == "(": one = either(); assert tokens.pop(0) == ")"
            elif t in rules: one = parsed(rules[t], rules, letters)
            else: one = ("letter", letters[t])
            while tokens and tokens[0] in "*+?": one = (tokens.pop(0), one)
            all.append(one)
        return ("row", all)
    tree = either(); assert not tokens, (text, tokens); return tree


def machine(name, comment, letters, rules, all):
    steps, skips = [], []
    def new(): steps.append([]); skips.append([]); return len(steps) - 1
    def built(tree, a):
        how, what = tree
        if how == "letter": b = new(); steps[a].append((what, b)); return b
        if how == "row":
            for one in what: a = built(one, a)
            return a
        if how == "or":
            end = new()
            for one in what: skips[built(one, a)].append(end) if one != ("row", []) else skips[a].append(end)
            return end
        start, end = new(), new()
        skips[a].append(start); skips[built(what, start)].append(end)
        if how in "*?": skips[start].append(end)
        if how in "*+": skips[end].append(start)
        # (So that nothing goes round into what a step before it goes on from.)
        out_ = new(); skips[end].append(out_); return out_
    start, ends = new(), {}
    for n, (kind, text) in enumerate(all):
        first = new(); skips[start].append(first); ends[built(parsed(text, rules, letters), first)] = (n, kind)
    def closed(states):
        seen, todo = set(states), list(states)
        while todo:
            for s in skips[todo.pop()]:
                if s not in seen: seen.add(s); todo.append(s)
        return frozenset(seen)
    count = max(letters.values()) + 1
    first = closed([start]); order, rows, k = {first: 0}, [], 0
    found = [first]
    while k < len(found):
        row = []
        for c in range(count):
            to = closed([b for s in found[k] for on, b in steps[s] if on == c])
            if not to: row.append(-1); continue
            if to not in order: order[to] = len(found); found.append(to)
            row.append(order[to])
        rows.append(row); k += 1
    accept = [min((ends[s] for s in states if s in ends), default=(0, 0))[1] for states in found]
    accept[0] = 0
    # States that do the same are one.
    group = accept[:]
    while True:
        keys = [(group[s], tuple(-1 if t < 0 else group[t] for t in rows[s])) for s in range(len(rows))]
        ids = {}
        for key in keys: ids.setdefault(key, len(ids))
        new_group = [ids[key] for key in keys]
        if len(ids) == len(set(group)): break
        group = new_group
    group = [ids[key] for key in keys]
    data = bytearray()
    for g in range(len(ids)):
        s = group.index(g)
        data += bytes([accept[s]] + [0 if t < 0 else group[t] + 1 for t in rows[s]])
    assert len(ids) < 255 and group[0] == 0
    out.append(f"// {comment}\npub let {name} = {literal(data)}")
    print(name, len(ids), "states of", count, file=sys.stderr)


APART, BROKEN, SYLLABLE, STILL = 1, 2, 3, 4
any_of = lambda letters: " | ".join(letters)
comment = "For each state a byte for whether what's been read is one (1 a letter by itself, 2 a syllable with no letter to be on, 3 a syllable, and\n// 4 one that's left in order), and then the state after each kind of letter, from 1, or 0 for none."
machine("__INDIC_SYLLABLES", "What a syllable is in the scripts of India. " + comment, K, dict(
    c="C | Ra", n="(ZWNJ? RS)? (N N?)?", z="ZWJ | ZWNJ", reph="Ra H | Repha", sm="SM | SMPst", cn="c ZWJ? n?", symbol="Symbol N?",
    matras="z* (M | sm? MPst) N? H?", tail="(z? sm sm? ZWNJ?)? A*", halant="z? H (ZWJ N?)?", last="halant | H ZWNJ", middle="CM?",
    either="last | matras*", rest="(halant cn)* middle either tail",
), [
    (SYLLABLE, "(Repha | CS)? cn rest"), (SYLLABLE, "reph? V n? (ZWJ | rest)"), (SYLLABLE, "((Repha | CS)? PLACEHOLDER | reph? CIRCLE) n? rest"),
    (STILL, "symbol tail"), (APART, "SMPst"), (BROKEN, "reph? n? rest"), (APART, any_of(K)),
])
machine("__KHMER_SYLLABLES", "The same for Khmer.", K, dict(
    c="C | Ra | V", cn="c ((ZWJ | ZWNJ)? Robatic)?", j="ZWJ | ZWNJ", x="(j* Xgroup)*", matras="VPre? x VBlw? x (j? VAbv)? x VPst?", tail="x matras x (H c)? Ygroup*",
    broken="Robatic? (H cn)* (H | tail)",
), [(SYLLABLE, "(cn | PLACEHOLDER | CIRCLE) broken"), (BROKEN, "broken"), (APART, any_of(K))])
machine("__BURMESE_SYLLABLES", "And for Burmese.", K, dict(
    j="ZWJ | ZWNJ", k="Ra As H", sm="SM | SMPst", c="C | Ra", medials="MY? As? MR? ((MW MH? ML? | MH ML? | ML) As?)?", vowels="(VPre VS?)* VAbv* VBlw* A* (N As?)?",
    after="VPst MH? ML? As* VAbv* A* (N As?)?", tones="sm | PT A* N? As?", rest="As* medials vowels after* tones* j?", tail="(H (c | V) VS?)* (H | rest)",
), [(SYLLABLE, "(k | CS)? (c | V | PLACEHOLDER | CIRCLE) VS? tail"), (APART, "j | SMPst"), (BROKEN, "k? VS? tail"), (APART, any_of(K))])
machine("__OTHER_SYLLABLES", "And for every other script.", U, dict(
    h="H | HVM | IS | Sk", modifiers="CMAbv* CMBlw* ((h B | SUB) CMAbv* CMBlw*)*", medials="MPre? MAbv? MBlw? MPst?", vowels="VPre* VAbv* VBlw* VPst* | H",
    signs="HVM? VMPre* VMAbv* VMBlw* VMPst*", finals="FAbv* FBlw* FPst*", ends="FMAbv* FMBlw* | FMPst?", start="(R | CS)? (B | GB)",
    middle="modifiers medials (vowels) signs (Sk B)*", rest="middle finals (ends)", joined="(HN N)* HN", numeral="(HN N)+", symbols="SMAbv+ SMBlw* | SMBlw+",
    killed="modifiers (IS | RK)", sakot="middle Sk", tail="rest | sakot | symbols | killed",
), [
    (SYLLABLE, "start killed ZWNJ?"), (SYLLABLE, "start sakot ZWNJ?"), (SYLLABLE, "start rest ZWNJ?"), (STILL, "N joined ZWNJ?"), (STILL, "N (numeral)? ZWNJ?"),
    (SYLLABLE, "(O | GB | SB) (tail)? ZWNJ?"), (APART, "SB* G HR? HM? SE* (J SB* (G HR? HM? SE*)?)* ZWNJ?"), (APART, "FMPst"),
    (BROKEN, "R? (tail | joined | numeral) ZWNJ?"), (APART, any_of(U)),
])

print("""// What letters and syllables are in the scripts whose letters are put in another order than they're written. The rules are
// HarfBuzz's, with Microsoft's data for its Universal Shaping Engine: their notices are in font_tables.NOTICE.
""")
out[:] = [text.replace("pub let ", "let ") for text in out]
printed("font_tables.py")
