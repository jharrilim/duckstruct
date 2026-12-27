"""Bytes as Duckstruct writes them, for the scripts that make tables."""


def literal(data):
    text = "".join(chr(b) if 32 <= b < 127 and chr(b) not in '"\\' else "\\x%02x" % b for b in data)
    return 'b"' + text + '"'
