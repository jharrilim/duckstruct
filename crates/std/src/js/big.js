// The `big` module's arithmetic in JavaScript (`Duckstruct.Lib.Big`), over its own `BigInt`: what a
// Duckstruct `BigInt` holds here. Loaded only when a program uses the module. All assignments are
// idempotent so the same file may be embedded multiple times. (See docs/design/big.md.)

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Big =
  Duckstruct.Lib.Big ||
  (function () {
    var MOST_BITS = 1073741824;
    var PREFIX = { 2: "0b", 8: "0o", 10: "", 16: "0x" };

    function tooLarge() {
      Duckstruct.Lib.stop("a BigInt can't have more than " + MOST_BITS + " bits");
    }

    // What `make` gives, which an engine may have no room for.
    function made(make) {
      try {
        return make();
      } catch (e) {
        if (!(e instanceof RangeError)) throw e;
        tooLarge();
      }
    }

    function magnitude(a) {
      return a < 0n ? -a : a;
    }

    function bits(a) {
      if (a === 0n) return 0;
      var hex = magnitude(a).toString(16);
      return hex.length * 4 - (Math.clz32(parseInt(hex[0], 16)) - 28);
    }

    function modulo(a, m) {
      var left = a % m;
      return left < 0n ? left + m : left;
    }

    function digitOf(code) {
      if (code >= 48 && code <= 57) return code - 48;
      if (code >= 97 && code <= 122) return code - 87;
      if (code >= 65 && code <= 90) return code - 55;
      return 99;
    }

    // The digits of `text` from `from` up to `to` in `base`, by halves.
    function digits(text, from, to, base) {
      if (to - from <= 10) return BigInt(parseInt(text.slice(from, to), base));
      var half = (to - from) >> 1;
      return digits(text, from, to - half, base) * BigInt(base) ** BigInt(half) + digits(text, to - half, to, base);
    }

    return {
      // (`i64`s and `u64`s are `BigInt`s already.)
      of: function (n) {
        return n;
      },
      of_u64: function (n) {
        return n;
      },
      add: function (a, b) {
        return a + b;
      },
      sub: function (a, b) {
        return a - b;
      },
      mul: function (a, b) {
        return made(function () {
          return a * b;
        });
      },
      div: function (a, b) {
        return a / b;
      },
      rem: function (a, b) {
        return a % b;
      },
      neg: function (a) {
        return -a;
      },
      compare: function (a, b) {
        return a < b ? -1 : a > b ? 1 : 0;
      },
      sign: function (a) {
        return a < 0n ? -1 : a > 0n ? 1 : 0;
      },
      bits: bits,
      shift: function (a, by) {
        if (by >= 0 && a !== 0n && by > MOST_BITS - bits(a)) tooLarge();
        return made(function () {
          return a === 0n ? a : by >= 0 ? a << BigInt(by) : a >> BigInt(-by);
        });
      },
      near: function (a, by) {
        var size = magnitude(a);
        var down = BigInt(by);
        var kept = size >> down;
        var left = size - (kept << down);
        var half = 1n << (down - 1n);
        if (left > half || (left === half && kept & 1n)) kept += 1n;
        return a < 0n ? -kept : kept;
      },
      pow: function (a, exponent) {
        var size = magnitude(a);
        if (size > 1n) {
          // How large it is, from the number's logarithm.
          var count = bits(a);
          var top = count > 53 ? Number(size >> BigInt(count - 53)) * 2 ** -52 : Number(size) / 2 ** (count - 1);
          if ((count - 1 + Math.log2(top)) * exponent > MOST_BITS + 1) tooLarge();
        }
        return made(function () {
          return a ** BigInt(exponent);
        });
      },
      pow_mod: function (a, exponent, m) {
        if (m === 1n) return 0n;
        a = modulo(a, m);
        // Four bits of the exponent at a time.
        var powers = [1n];
        for (var i = 1; i < 16; i++) powers.push((powers[i - 1] * a) % m);
        var result = 1n;
        for (var digit of exponent.toString(16)) {
          for (var j = 0; j < 4; j++) result = (result * result) % m;
          result = (result * powers[parseInt(digit, 16)]) % m;
        }
        return result;
      },
      gcd: function (a, b) {
        a = magnitude(a);
        b = magnitude(b);
        while (b !== 0n) {
          var left = a % b;
          a = b;
          b = left;
        }
        return a;
      },
      inverse: function (a, m) {
        var u = m;
        var v = modulo(a, m);
        var s = 0n;
        var t = 1n;
        while (v !== 0n) {
          var times = u / v;
          var left = u - times * v;
          u = v;
          v = left;
          left = s - times * t;
          s = t;
          t = left;
        }
        return u === 1n ? modulo(s, m) : 0n;
      },
      sqrt: function (a) {
        if (a === 0n) return a;
        var root = 1n << BigInt((bits(a) + 1) >> 1);
        for (;;) {
          var next = (root + a / root) >> 1n;
          if (next >= root) return root;
          root = next;
        }
      },
      misread: function (text, base) {
        var n = text.length;
        var i = text[0] === "-" ? 1 : 0;
        if (i === n) return n;
        for (; i < n; i++) if (digitOf(text.charCodeAt(i)) >= base) return i;
        return -1;
      },
      parse: function (text, base) {
        var negative = text[0] === "-";
        var own = negative ? text.slice(1) : text;
        return made(function () {
          var size = base in PREFIX ? BigInt(PREFIX[base] + own) : digits(own, 0, own.length, base);
          return negative ? -size : size;
        });
      },
      text: function (a, base) {
        return a.toString(base);
      },
      from_bytes: function (data, little) {
        if (data.length === 0) return 0n;
        var hex = "";
        for (var i = 0; i < data.length; i++) {
          var byte = data[little ? data.length - 1 - i : i];
          hex += (byte < 16 ? "0" : "") + byte.toString(16);
        }
        return made(function () {
          return BigInt("0x" + hex);
        });
      },
      to_bytes: function (a, length, little) {
        var hex = magnitude(a).toString(16);
        if (hex.length % 2) hex = "0" + hex;
        var data = new Uint8Array(length);
        for (var i = 0; i < length && 2 * i < hex.length; i++) {
          var end = hex.length - 2 * i;
          data[little ? i : length - 1 - i] = parseInt(hex.slice(end - 2, end), 16);
        }
        return data;
      },
      to_i64: function (a) {
        return a;
      },
      to_f64: function (a) {
        return Number(a);
      },
    };
  })();
