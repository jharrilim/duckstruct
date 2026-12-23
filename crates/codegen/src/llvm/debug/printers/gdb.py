
# gdb's part: a pretty-printer for each of the program's values that gdb wouldn't show as
# `print` writes them. `print/r` shows a value as it's laid out.

import gdb


class Gdb:
    def classify(self, v):
        t = v.type
        while t.code == gdb.TYPE_CODE_TYPEDEF:
            if t.name in ("string", "bytes"):
                return t.name, None
            t = t.target()
        code = t.code
        if code == gdb.TYPE_CODE_PTR:
            target = t.target().strip_typedefs()
            if target.code != gdb.TYPE_CODE_STRUCT:
                return "other", None
            return "pointer", target.name or target.tag
        if code == gdb.TYPE_CODE_STRUCT:
            return "struct", t.name or t.tag
        if code == gdb.TYPE_CODE_FLT:
            return "float", None
        if code == gdb.TYPE_CODE_BOOL:
            return "bool", None
        if code == gdb.TYPE_CODE_INT:
            return "int", None
        return "other", None

    def fields(self, v):
        return [(f.name, v[f]) for f in v.type.strip_typedefs().fields()]

    def field(self, v, name):
        return v[name]

    def address(self, v):
        return int(v.cast(gdb.lookup_type("unsigned long")))

    def read(self, address, n):
        return bytes(gdb.selected_inferior().read_memory(address, n)) if n else b""

    def read_i64(self, address):
        return int.from_bytes(self.read(address, 8), "little", signed=True)

    def deref(self, v):
        return v.dereference()

    def element(self, pointer, i):
        return (pointer + i).dereference()

    def array_element(self, array, i):
        element = array.type.strip_typedefs().target()
        return (array.address.cast(element.pointer()) + i).dereference()

    def element_size(self, array):
        return array.type.strip_typedefs().target().sizeof

    def integer(self, v):
        return int(v)

    def number(self, v):
        return float(v)

    def most(self):
        return gdb.parameter("print elements")

    def fallback(self, v):
        return str(v.format_string(raw=True))


class Printer:
    def __init__(self, v, text):
        self.text = text

    def to_string(self):
        return self.text


def duckstruct_printer(v):
    kind, name = Gdb().classify(v)
    if kind not in ("string", "bytes", "pointer", "struct"):
        return None
    text = show(Gdb(), v)
    return Printer(v, text) if text is not None else None


if not any(getattr(p, "__name__", "") == "duckstruct_printer" for p in gdb.pretty_printers):
    gdb.pretty_printers.append(duckstruct_printer)
