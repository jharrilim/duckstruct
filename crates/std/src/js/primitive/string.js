// Duckstruct string methods. Positions and lengths count characters (code points), not
// JavaScript's UTF-16 units, so they agree with the LLVM backend on any text. Loaded only
// when a program calls one at runtime. All assignments are idempotent so the same file may
// be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Primitive = Duckstruct.Lib.Primitive || {};
Duckstruct.Lib.Primitive.Str =
  Duckstruct.Lib.Primitive.Str ||
  (function () {
    // A position: rounded down and clamped to 0..len (NaN is 0).
    function position(x, len) {
      if (!(x > 0)) return 0;
      if (x >= len) return len;
      // (An `i64` is a `BigInt`, which `Math.floor` doesn't take.)
      return Math.floor(Number(x));
    }
    function isTrimmed(c) {
      return c === " " || c === "\t" || c === "\n" || c === "\r" || c === "\v" || c === "\f";
    }
    return {
      length: function (s) {
        var n = 0;
        for (var _ of s) n++;
        return n;
      },
      slice: function (s, start, end) {
        var chars = Array.from(s);
        var a = position(start, chars.length);
        var b = end === undefined ? chars.length : position(end, chars.length);
        return b > a ? chars.slice(a, b).join("") : "";
      },
      // Searched from character `from` (0 by default), which is a UTF-16 unit index there.
      index_of: function (s, t, from) {
        var chars = Array.from(s);
        var skip = from === undefined ? 0 : position(from, chars.length);
        var start = chars.slice(0, skip).join("").length;
        var at = s.indexOf(t, start);
        return at < 0 ? -1 : skip + Array.from(s.slice(start, at)).length;
      },
      // With `times`, cut at most that many times: the pieces after them are joined back.
      split: function (s, sep, times) {
        var pieces = sep === "" ? Array.from(s) : s.split(sep);
        if (times === undefined) return pieces;
        var cuts = position(times, pieces.length);
        if (pieces.length <= cuts + 1) return pieces;
        return pieces.slice(0, cuts).concat([pieces.slice(cuts).join(sep)]);
      },
      chars: function (s) {
        return Array.from(s);
      },
      trim: function (s) {
        var a = 0;
        var b = s.length;
        while (a < b && isTrimmed(s[a])) a++;
        while (b > a && isTrimmed(s[b - 1])) b--;
        return s.slice(a, b);
      },
      // The prelude's `to_fixed` of a finite `x`: its exact value, from the double's bits,
      // rounded half to even as C's `printf("%.*f")` rounds (JavaScript's `toFixed` rounds a
      // tie up, and writes an exponent from 1e21).
      __fixed: function (x, places) {
        var p = position(places, 100);
        var neg = x < 0;
        var view = new DataView(new ArrayBuffer(8));
        view.setFloat64(0, neg ? -x : x);
        var hi = view.getUint32(0);
        var bits = (hi >>> 20) & 0x7ff;
        var m = (BigInt(hi & 0xfffff) << 32n) | BigInt(view.getUint32(4));
        var e = bits === 0 ? -1074 : bits - 1075;
        if (bits !== 0) m |= 1n << 52n;
        // x * 10^p = num / den, exactly.
        var num = m * 10n ** BigInt(p);
        var den = 1n;
        if (e >= 0) num <<= BigInt(e);
        else den <<= BigInt(-e);
        var q = num / den;
        var twice = (num % den) * 2n;
        if (twice > den || (twice === den && (q & 1n) === 1n)) q += 1n;
        var digits = q.toString().padStart(p + 1, "0");
        var whole = digits.slice(0, digits.length - p);
        var text = p > 0 ? whole + "." + digits.slice(digits.length - p) : whole;
        return neg ? "-" + text : text;
      },
      trim_start: function (s) {
        var a = 0;
        while (a < s.length && isTrimmed(s[a])) a++;
        return s.slice(a);
      },
      trim_end: function (s) {
        var b = s.length;
        while (b > 0 && isTrimmed(s[b - 1])) b--;
        return s.slice(0, b);
      },
      // One character at a time, so `Σ` at a word's end is `σ` as on LLVM (JavaScript's
      // own whole-string conversion would make it `ς`).
      to_uppercase: function (s) {
        return Array.from(s, function (c) {
          return c.toUpperCase();
        }).join("");
      },
      to_lowercase: function (s) {
        return Array.from(s, function (c) {
          return c.toLowerCase();
        }).join("");
      },
      // Decimal notation only, as on LLVM: JavaScript's own `Number` also reads `""`,
      // spaces, `0x10` and `Infinity`.
      __is_decimal: function (s) {
        return /^[+-]?(\d+\.?\d*|\.\d+)([eE][+-]?\d+)?$/.test(s);
      },
      __to_number: function (s) {
        return Number(s);
      },
      repeat: function (s, n) {
        return n > 0 ? s.repeat(Math.floor(Number(n))) : "";
      },
    };
  })();
