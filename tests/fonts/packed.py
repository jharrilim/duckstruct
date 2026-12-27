"""Makes what's unpacked in tests/programs/brotli.ds, as hex.

Needs Brotli: `pip install brotli`, then `python3 tests/fonts/packed.py`.
"""

import brotli

# Words of Brotli's own dictionary, some with their first letter or all of them in capitals.
WORDS = ("The quick brown fox jumps over the lazy dog. International development of the community, and "
         "information about the government: IMPORTANT, Different, available, possible. "
         "<div class=\"content\"><a href=\"http://www.example.com/\">Search the website</a></div> "
         "Привет, как дела? 中文 网站 العربية ").encode()


def numbers(n):
    """What the program makes too, to compare: some of it like what's before it, and some of it not."""
    out, seed = bytearray(), 7
    for i in range(n):
        seed = (seed * 1103 + 12345) % 65536
        out.append(seed >> 8 if i % 1000 < 200 else out[i - 200] if i % 7 else i // 1000 % 256)
    return bytes(out)


data = numbers(16000)
for name, packed in {
    "nothing": brotli.compress(b""),
    "words": brotli.compress(WORDS, mode=brotli.MODE_TEXT),
    "plain": brotli.compress(WORDS, quality=0),
    "again": brotli.compress(b"duck " * 60000, quality=9),
    "small": brotli.compress(data, quality=5, lgwin=10),
    "large": brotli.compress(data, quality=11, lgwin=22),
}.items():
    print(f'let {name} = "{packed.hex()}"')
