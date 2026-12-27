// What the `math` module has and JavaScript's `Math` doesn't (`Duckstruct.Lib.Math`). Loaded only when a
// program uses it. All assignments are idempotent so the same file may be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Math =
  Duckstruct.Lib.Math ||
  (function () {
    // The nearest whole number, the even one of two as near.
    function round_even(x) {
      var up = Math.round(x);
      return Math.abs(x % 1) === 0.5 && up % 2 !== 0 ? up - 1 : up;
    }

    var view = new DataView(new ArrayBuffer(8));

    // A finite `x` as a whole number (a `BigInt`) times a power of two.
    function parts(x) {
      view.setFloat64(0, x);
      var bits = view.getBigUint64(0);
      var exponent = Number((bits >> 52n) & 0x7ffn);
      var digits = bits & 0xfffffffffffffn;
      if (exponent) digits |= 0x10000000000000n;
      return { digits: x < 0 ? -digits : digits, exponent: (exponent || 1) - 1075 };
    }

    // `x * by + plus`, rounded once: worked out exactly, in whole numbers.
    function fma(x, by, plus) {
      if (!Number.isFinite(x) || !Number.isFinite(by)) return x * by + plus;
      if (!Number.isFinite(plus)) return plus;
      // (With nothing to add, one rounding is all there is, and with nothing times it, none.)
      if (x === 0 || by === 0) return x * by + plus;
      if (plus === 0) return x * by;
      var a = parts(x);
      var b = parts(by);
      var c = parts(plus);
      var digits = a.digits * b.digits;
      var exponent = a.exponent + b.exponent;
      if (exponent > c.exponent) {
        digits <<= BigInt(exponent - c.exponent);
        exponent = c.exponent;
      } else {
        c.digits <<= BigInt(c.exponent - exponent);
      }
      digits += c.digits;
      if (digits === 0n) return 0;
      var sign = digits < 0n ? -1 : 1;
      if (sign < 0) digits = -digits;
      // How many digits it has, and how many of them fit: 53, or fewer for the smallest numbers.
      var long = digits.toString(16).length * 4;
      while (!(digits >> BigInt(long - 1))) long--;
      var fit = Math.min(53, long + exponent + 1074);
      if (fit < 0) return sign * 0;
      var over = long - fit;
      if (over > 0) {
        var kept = digits >> BigInt(over);
        var left = digits - (kept << BigInt(over));
        var half = 1n << BigInt(over - 1);
        if (left > half || (left === half && kept & 1n)) kept += 1n;
        digits = kept;
        exponent += over;
      }
      return sign * Number(digits) * Math.pow(2, exponent);
    }

    return { round_even: round_even, fma: fma };
  })();
