// Duckstruct value runtime: `==` and `+` on values that may be arrays or objects, which
// JavaScript's own operators compare by identity and join as strings. Loaded only when a
// program needs it. All assignments are idempotent so the same file may be embedded
// multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Values =
  Duckstruct.Lib.Values ||
  (function () {
    function isObject(v) {
      return v !== null && typeof v === "object";
    }

    // Deep equality: arrays element by element, objects (and struct instances, including
    // which struct they are) field by field; anything else as `===`.
    function equals(a, b) {
      if (a === b) return true;
      if (!isObject(a) || !isObject(b)) return false;
      if (Array.isArray(a) !== Array.isArray(b)) return false;
      if (Array.isArray(a)) {
        if (a.length !== b.length) return false;
        for (var i = 0; i < a.length; i++) {
          if (!equals(a[i], b[i])) return false;
        }
        return true;
      }
      // A struct instance's type is kept under a symbol key.
      var sa = Object.getOwnPropertySymbols(a);
      var sb = Object.getOwnPropertySymbols(b);
      if (sa.length !== sb.length) return false;
      for (var s = 0; s < sa.length; s++) {
        if (a[sa[s]] !== b[sa[s]]) return false;
      }
      var ka = Object.keys(a);
      var kb = Object.keys(b);
      if (ka.length !== kb.length) return false;
      for (var k = 0; k < ka.length; k++) {
        if (!Object.prototype.hasOwnProperty.call(b, ka[k])) return false;
        if (!equals(a[ka[k]], b[ka[k]])) return false;
      }
      return true;
    }

    // `+`: two arrays join into a new array; anything else is JavaScript's `+`.
    function add(a, b) {
      if (Array.isArray(a) && Array.isArray(b)) return a.concat(b);
      return a + b;
    }

    return { equals: equals, add: add };
  })();
