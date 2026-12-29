# Duckstruct values, written as `print` writes them, for gdb and lldb (see
# docs/design/debug-info.md, "Printing values"). This part is the same for both: the
# debugger's own part, after it, gives `show` a `Debugger` that says how to look at a value.
#
# It goes by the names the program's debug info gives its types (`debug/variables.rs`):
# - `string` and `bytes`, pointers to the text after a header `{ count, length, capacity }`;
# - a struct named `[...]`, an array: `data` and `length`;
# - a struct named `a | b`, with a first field `tag`, a union: field `tag + 1` is what it holds;
# - a pointer to `Map<...> block`, a map: its pairs, then what `map_entries` reads;
# - a pointer to `Task<...>` or `Channel<...>`;
# - any other struct, as `print` writes it: by its name (`Color::Rgb`, `{}` for one without a
#   name, `()` for a tuple, `f(_)` for a closure, `Set` for a set), with `#2` after a name
#   given twice, and its fields in the order they're declared.

import math
import re

# The most elements of an array, a map or a set shown, and the most characters of a string,
# when the debugger doesn't say.
MOST = 200
# How deep a value is followed, so that one that holds itself ends.
DEEPEST = 24
# What a name given twice has after it.
REPEAT = re.compile(r"#\d+$")


def written_name(name):
    return REPEAT.sub("", name or "")


def number_text(x):
    """A number as `print` writes it: `3`, `2.5`, `1e+21`, `NaN`."""
    if math.isnan(x):
        return "NaN"
    if math.isinf(x):
        return "Infinity" if x > 0 else "-Infinity"
    if x == int(x) and abs(x) < 1e21:
        return str(int(x))
    text = repr(x)
    if "e" in text:
        mantissa, exponent = text.split("e")
        exponent = int(exponent)
        text = "%se%s%d" % (mantissa, "+" if exponent > 0 else "-", abs(exponent))
    return text


STRING_ESCAPES = {"\\": "\\\\", '"': '\\"', "\n": "\\n", "\t": "\\t", "\r": "\\r", "\0": "\\0"}


def quoted(text):
    """A string as `print` writes it inside a value, with control characters escaped."""
    out = []
    for i, c in enumerate(text):
        if c in STRING_ESCAPES:
            out.append(STRING_ESCAPES[c])
        elif c == "$" and text[i + 1 : i + 2] == "{":
            out.append("\\$")
        elif ord(c) < 0x20 or ord(c) == 0x7F:
            out.append("\\x%02x" % ord(c))
        else:
            out.append(c)
    return '"' + "".join(out) + '"'


BYTE_ESCAPES = {
    ord("\n"): "\\n",
    ord("\t"): "\\t",
    ord("\r"): "\\r",
    ord('"'): '\\"',
    ord("\\"): "\\\\",
    ord("$"): "\\$",
}


def bytes_text(data):
    """Bytes as `print` writes them: `b"hi\\x00"`."""
    out = []
    for byte in data:
        if byte in BYTE_ESCAPES:
            out.append(BYTE_ESCAPES[byte])
        elif byte < 0x20 or byte > 0x7E:
            out.append("\\x%02x" % byte)
        else:
            out.append(chr(byte))
    return 'b"' + "".join(out) + '"'


class Shown:
    """Writes values with the debugger `d`."""

    def __init__(self, d):
        self.d = d
        self.most = d.most() or MOST

    def header(self, address):
        """The length a counted block at `address` (a string's, a map's) has."""
        length = self.d.read_i64(address - 16)
        if length < 0 or length > 1 << 40:
            raise ValueError("not a Duckstruct value")
        return length

    def text(self, v):
        address = self.d.address(v)
        if address == 0:
            return b"", False
        length = self.header(address)
        cut = length > self.most
        return self.d.read(address, min(length, self.most)), cut

    def listed(self, open_, items, close, cut):
        return open_ + ", ".join(items) + (", ..." if cut else "") + close

    def map_entries(self, v, depth):
        """A map's live entries, as (key, value) text: and whether there were more."""
        address = self.d.address(v)
        if address == 0:
            return [], False
        added = self.header(address)
        block = self.d.deref(v)
        buckets = self.d.integer(self.d.field(block, "buckets"))
        emptied = self.d.integer(self.d.field(block, "emptied"))
        pairs = self.d.field(block, "pairs")
        # After the pairs, a tag for each bucket and 16 more, `0x80` where the key was removed.
        # Then the bucket of each key in the order they were added, 4 of every 8 bytes.
        tags = address + 24 + buckets * self.d.element_size(pairs)
        order = tags + buckets + 16
        out = []
        for i in range(added):
            if len(out) == self.most:
                return out, True
            bucket = int.from_bytes(self.d.read(order + 8 * i, 4), "little")
            if bucket == emptied or self.d.read(tags + bucket, 1) == b"\x80":
                continue
            entry = self.d.array_element(pairs, bucket)
            key = self.show(self.d.field(entry, "key"), depth + 1)
            value = self.show(self.d.field(entry, "value"), depth + 1)
            out.append((key, value))
        return out, False

    def show(self, v, depth=0):
        if depth > DEEPEST:
            return "..."
        kind, name = self.d.classify(v)
        if kind == "string":
            data, cut = self.text(v)
            text = quoted(data.decode("utf-8", errors="replace"))
            return text + ("..." if cut else "")
        if kind == "bytes":
            data, cut = self.text(v)
            return bytes_text(data) + ("..." if cut else "")
        if kind == "float":
            return number_text(self.d.number(v))
        if kind == "int":
            return str(self.d.integer(v))
        if kind == "bool":
            return "true" if self.d.integer(v) else "false"
        if kind == "pointer":
            return self.pointer(v, name or "", depth)
        if kind == "struct":
            return self.struct(v, name or "", depth)
        return self.d.fallback(v)

    def pointer(self, v, name, depth):
        if name.startswith("Map<"):
            entries, cut = self.map_entries(v, depth)
            if not entries:
                return "[:]"
            return self.listed("[", ["%s: %s" % kv for kv in entries], "]", cut)
        if name == "Map":
            return "[:]"
        if name.startswith("Task<"):
            return "Task"
        if name.startswith("Channel<"):
            return "Channel"
        if self.d.address(v) == 0:
            return "null"
        # A box: what it holds.
        return self.show(self.d.deref(v), depth + 1)

    def struct(self, v, name, depth):
        fields = self.d.fields(v)
        if name.startswith("["):
            data = self.d.field(v, "data")
            length = self.d.integer(self.d.field(v, "length"))
            shown = [
                self.show(self.d.element(data, i), depth + 1)
                for i in range(min(length, self.most))
            ]
            return self.listed("[", shown, "]", length > self.most)
        if " | " in name and fields and fields[0][0] == "tag":
            tag = self.d.integer(fields[0][1])
            if 0 <= tag < len(fields) - 1:
                return self.show(fields[tag + 1][1], depth + 1)
            return "<union with tag %d>" % tag
        written = written_name(name)
        if written.startswith("f("):
            return written
        if written == "()":
            shown = [self.show(f, depth + 1) for _, f in fields]
            return "(" + ", ".join(shown) + ("," if len(shown) == 1 else "") + ")"
        if written == "Set" and [n for n, _ in fields] == ["__elements"]:
            entries, cut = self.map_entries(fields[0][1], depth)
            return self.listed("Set {", [k for k, _ in entries], "}", cut)
        if not fields:
            if "::" in written or written == "{}":
                return written
            return written + " {}"
        if fields[0][0] == "0":
            return written + "(" + ", ".join(self.show(f, depth + 1) for _, f in fields) + ")"
        shown = ["%s: %s" % (n, self.show(f, depth + 1)) for n, f in fields]
        before = "" if written == "{}" else written + " "
        return before + "{ " + ", ".join(shown) + " }"


def show(d, v):
    """`v` as `print` writes it, or None if it isn't a Duckstruct value after all."""
    try:
        return Shown(d).show(v)
    except Exception:
        return None
