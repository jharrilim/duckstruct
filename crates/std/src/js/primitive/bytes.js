// Duckstruct bytes methods, on `Uint8Array`s that are never changed once made: each
// method that gives bytes gives a new array (`slice()` copies, unlike `subarray()`).
// Loaded only when a program calls one at runtime. All assignments are idempotent so the
// same file may be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Primitive = Duckstruct.Lib.Primitive || {};
Duckstruct.Lib.Primitive.Bytes =
  Duckstruct.Lib.Primitive.Bytes ||
  (function () {
    // A position: rounded down and clamped to 0..len (NaN is 0).
    function position(x, len) {
      if (!(x > 0)) return 0;
      if (x >= len) return len;
      // (An `i64` is a `BigInt`, which `Math.floor` doesn't take.)
      return Math.floor(Number(x));
    }
    // Where `t` first starts in `b` at or after `from`, or -1.
    function find(b, t, from) {
      outer: for (var i = from; i + t.length <= b.length; i++) {
        for (var j = 0; j < t.length; j++) {
          if (b[i + j] !== t[j]) continue outer;
        }
        return i;
      }
      return -1;
    }
    // How many bytes the UTF-8 character at `i` takes, or minus how many bytes of a
    // character that isn't valid there are (its "maximal subpart", at least 1).
    function step(b, i) {
      var b0 = b[i];
      if (b0 < 0x80) return 1;
      var n = b0 < 0xc2 ? 0 : b0 < 0xe0 ? 2 : b0 < 0xf0 ? 3 : b0 < 0xf5 ? 4 : 0;
      if (n === 0) return -1;
      var lo = b0 === 0xe0 ? 0xa0 : b0 === 0xf0 ? 0x90 : 0x80;
      var hi = b0 === 0xed ? 0x9f : b0 === 0xf4 ? 0x8f : 0xbf;
      for (var k = 1; k < n; k++) {
        if (i + k >= b.length) return -k;
        var c = b[i + k];
        if (c < lo || c > hi) return -k;
        lo = 0x80;
        hi = 0xbf;
      }
      return n;
    }
    // The `n` bytes of `b` from `at`, as a number: the prelude has checked that they're there.
    function word(b, at, n, big) {
      var sum = 0;
      // (Not `<<`, which gives a signed one.)
      for (var k = 0; k < n; k++) sum = sum * 256 + b[big ? at + k : at + n - 1 - k];
      return sum;
    }
    // 8 of them are a `BigInt`, as every `u64` is.
    function wide(b, at, big) {
      var high = word(b, big ? at : at + 4, 4, big);
      var low = word(b, big ? at + 4 : at, 4, big);
      return (BigInt(high) << 32n) | BigInt(low);
    }
    return {
      __u16_le: function (b, at) {
        return word(b, at, 2, false);
      },
      __u16_be: function (b, at) {
        return word(b, at, 2, true);
      },
      __u32_le: function (b, at) {
        return word(b, at, 4, false);
      },
      __u32_be: function (b, at) {
        return word(b, at, 4, true);
      },
      __u64_le: function (b, at) {
        return wide(b, at, false);
      },
      __u64_be: function (b, at) {
        return wide(b, at, true);
      },
      // An array of bytes, with `sep` between each two; or one of strings, where that isn't known.
      join: function (parts, sep) {
        if (typeof sep === "string") return parts.join(sep);
        var total = parts.length > 1 ? sep.length * (parts.length - 1) : 0;
        for (var i = 0; i < parts.length; i++) total += parts[i].length;
        var out = new Uint8Array(total);
        for (var k = 0, at = 0; k < parts.length; k++) {
          if (k > 0) {
            out.set(sep, at);
            at += sep.length;
          }
          out.set(parts[k], at);
          at += parts[k].length;
        }
        return out;
      },
      slice: function (b, start, end) {
        var a = position(start, b.length);
        var z = end === undefined ? b.length : position(end, b.length);
        return b.slice(a, Math.max(a, z));
      },
      index_of: function (b, t) {
        return find(b, t, 0);
      },
      contains: function (b, t) {
        return find(b, t, 0) >= 0;
      },
      starts_with: function (b, t) {
        return t.length <= b.length && find(b.subarray(0, t.length), t, 0) === 0;
      },
      ends_with: function (b, t) {
        return t.length <= b.length && find(b.subarray(b.length - t.length), t, 0) === 0;
      },
      split: function (b, sep) {
        var out = [];
        if (sep.length === 0) {
          for (var i = 0; i < b.length; i++) out.push(b.slice(i, i + 1));
          return out;
        }
        var from = 0;
        for (var at = find(b, sep, 0); at >= 0; at = find(b, sep, from)) {
          out.push(b.slice(from, at));
          from = at + sep.length;
        }
        out.push(b.slice(from));
        return out;
      },
      to_text_lossy: function (b) {
        return new TextDecoder().decode(b);
      },
      __text_error_at: function (b) {
        for (var i = 0; i < b.length; ) {
          var n = step(b, i);
          if (n < 0) return i;
          i += n;
        }
        return -1;
      },
      to_array: function (b) {
        return Array.from(b);
      },
      // `b""` for what isn't pairs of digits.
      __from_hex: function (b) {
        if (b.length % 2 !== 0) return new Uint8Array(0);
        var out = new Uint8Array(b.length / 2);
        for (var i = 0; i < b.length; i++) {
          var c = b[i];
          var lower = c | 32;
          var digit = c >= 48 && c <= 57 ? c - 48 : lower >= 97 && lower <= 102 ? lower - 87 : -1;
          if (digit < 0) return new Uint8Array(0);
          out[i >> 1] = out[i >> 1] * 16 + digit;
        }
        return out;
      },
      to_hex: function (b) {
        var out = "";
        for (var i = 0; i < b.length; i++) out += (b[i] < 16 ? "0" : "") + b[i].toString(16);
        return out;
      },
      from_string: function (s) {
        return new TextEncoder().encode(s);
      },
      // `xs.to_bytes()`: each element must be a whole number from 0 to 255, or the program
      // stops saying which isn't.
      from_array: function (xs) {
        for (var i = 0; i < xs.length; i++) {
          var x = xs[i];
          if (!(x >= 0 && x <= 255 && Math.floor(x) === x)) {
            Duckstruct.Lib.stop(
              "index " + i + " holds " + x + ", which isn't a byte: a whole number from 0 to 255"
            );
          }
        }
        return Uint8Array.from(xs);
      },
    };
  })();
