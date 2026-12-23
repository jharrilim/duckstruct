
# lldb's part: a summary for each of the program's values that lldb wouldn't show as `print`
# writes them, found by `is_duckstruct`. `frame variable --raw` shows a value as it's laid
# out. Loaded with `command script import <this file>`.

import lldb


class Lldb:
    def __init__(self, v):
        self.process = v.GetProcess()
        self.target = v.GetTarget()

    def classify(self, v):
        return classify_type(v.GetType())

    def fields(self, v):
        return [
            (v.GetChildAtIndex(i).GetName(), v.GetChildAtIndex(i))
            for i in range(v.GetNumChildren())
        ]

    def field(self, v, name):
        found = v.GetChildMemberWithName(name)
        if not found.IsValid():
            raise ValueError("no field " + name)
        return found

    def address(self, v):
        return v.GetValueAsUnsigned()

    def read(self, address, n):
        if n == 0:
            return b""
        error = lldb.SBError()
        data = self.process.ReadMemory(address, n, error)
        if not error.Success():
            raise ValueError(error.GetCString())
        return bytes(data)

    def read_i64(self, address):
        return int.from_bytes(self.read(address, 8), "little", signed=True)

    def deref(self, v):
        return v.Dereference()

    def at(self, address, t):
        return self.target.CreateValueFromAddress("v", lldb.SBAddress(address, self.target), t)

    def element(self, pointer, i):
        t = pointer.GetType().GetPointeeType()
        return self.at(pointer.GetValueAsUnsigned() + i * t.GetByteSize(), t)

    def array_element(self, array, i):
        t = array.GetType().GetArrayElementType()
        return self.at(array.GetLoadAddress() + i * t.GetByteSize(), t)

    def element_size(self, array):
        return array.GetType().GetArrayElementType().GetByteSize()

    def integer(self, v):
        if v.GetType().GetCanonicalType().GetTypeFlags() & lldb.eTypeIsSigned:
            return v.GetValueAsSigned()
        return v.GetValueAsUnsigned()

    def number(self, v):
        return float(v.GetValue())

    def most(self):
        return MOST

    def fallback(self, v):
        return v.GetValue() or ""


def classify_type(t):
    while t.IsTypedefType():
        if t.GetName() in ("string", "bytes"):
            return t.GetName(), None
        t = t.GetTypedefedType()
    t = t.GetCanonicalType()
    if t.IsPointerType():
        target = t.GetPointeeType().GetCanonicalType()
        if target.GetTypeClass() != lldb.eTypeClassStruct:
            return "other", None
        return "pointer", target.GetName()
    if t.GetTypeClass() == lldb.eTypeClassStruct:
        return "struct", t.GetName()
    flags = t.GetTypeFlags()
    if t.GetBasicType() == lldb.eBasicTypeBool:
        return "bool", None
    if flags & lldb.eTypeIsFloat:
        return "float", None
    if flags & lldb.eTypeIsInteger:
        return "int", None
    return "other", None


def is_duckstruct(t, internal_dict):
    kind, name = classify_type(t)
    if kind in ("string", "bytes", "struct"):
        return True
    # A box, a map, a task or a channel: not the C runtime's pointers to its own structs.
    return kind == "pointer" and bool(name) and (
        name.startswith(("Map<", "Task<", "Channel<")) or name == "Map" or name[0].isupper()
    )


def summary(v, internal_dict):
    v = v.GetNonSyntheticValue()
    text = show(Lldb(v), v)
    return text if text is not None else v.GetValue() or ""


def __lldb_init_module(debugger, internal_dict):
    module = __name__
    debugger.HandleCommand(
        "type summary add --category duckstruct --python-function %s.summary "
        "--recognizer-function %s.is_duckstruct" % (module, module)
    )
    debugger.HandleCommand("type category enable duckstruct")
