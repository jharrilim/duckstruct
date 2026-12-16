// Duckstruct value runtime: `==` and `+` on values that may be arrays or objects, which
// JavaScript's own operators compare by identity and join as strings, `xs[i]`, which
// stops the program when `i` isn't an element's index, and ranges (`0..n`). Loaded only when a
// program needs it. All assignments are idempotent so the same file may be embedded
// multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Values =
  Duckstruct.Lib.Values ||
  (function () {
    // Where a map keeps the functions on maps (see `primitive/map.js`).
    var MAP = Symbol.for("duckstruct.map");

    function isObject(v) {
      return v !== null && typeof v === "object";
    }

    // Deep equality: arrays element by element, objects (and struct instances, including
    // which struct they are) field by field; anything else as `===`.
    function equals(a, b) {
      if (a === b) return true;
      if (!isObject(a) || !isObject(b)) return false;
      // Bytes, byte by byte.
      if (a instanceof Uint8Array || b instanceof Uint8Array) {
        if (!(a instanceof Uint8Array && b instanceof Uint8Array)) return false;
        if (a.length !== b.length) return false;
        for (var j = 0; j < a.length; j++) {
          if (a[j] !== b[j]) return false;
        }
        return true;
      }
      if (a[MAP] || b[MAP]) return !!(a[MAP] && b[MAP]) && a[MAP].equals(a, b, equals);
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

    // `+`: two arrays, or two bytes, join into a new one; anything else is JavaScript's `+`.
    function add(a, b) {
      if (Array.isArray(a) && Array.isArray(b)) return a.concat(b);
      if (a instanceof Uint8Array && b instanceof Uint8Array) {
        var out = new Uint8Array(a.length + b.length);
        out.set(a, 0);
        out.set(b, a.length);
        return out;
      }
      return a + b;
    }

    // `v`, which a function called with `sync` waits for: its value already, unless it's a
    // task that was running before the call, which only `await` can wait for.
    function finished(v) {
      function running(x) {
        if (x instanceof Promise) return true;
        if (Array.isArray(x)) return x.some(running);
        if (isObject(x) && x[MAP]) return x[MAP].values(x).some(running);
        return isObject(x) && !(x instanceof Uint8Array) && Object.values(x).some(running);
      }
      if (running(v)) {
        console.error("`sync` can't wait for a task that's already running");
        process.exit(1);
      }
      return v;
    }

    // `xs[i]`: the element, or else the program stops with why, as a failed `?` at the
    // top level does (the Playground stands in for `process`).
    // The range is checked first, as the LLVM backend does: `5.5` is out of range.
    // And `m[key]`.
    function index(xs, i) {
      if (xs[MAP]) return xs[MAP].at(xs, i);
      if (!(i >= 0 && i < xs.length)) {
        var whose = xs instanceof Uint8Array ? "the bytes' length" : "the array's length";
        console.error("index " + i + " is out of range: " + whose + " is " + xs.length);
        process.exit(1);
      }
      if (Math.floor(i) !== i) {
        console.error("index " + i + " isn't a whole number");
        process.exit(1);
      }
      return xs[i];
    }

    // `a..b` (`a..=b` when `inclusive`): the numbers from `a`, counting up by 1.
    function range(a, b, inclusive) {
      var out = [];
      for (var x = a; inclusive ? x <= b : x < b; x++) out.push(x);
      return out;
    }

    return { equals: equals, add: add, index: index, range: range, finished: finished };
  })();
