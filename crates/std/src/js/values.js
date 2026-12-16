// Duckstruct value runtime: `==` and `+` on values that may be arrays or objects, which
// JavaScript's own operators compare by identity and join as strings, `xs[i]`, which
// stops the program when `i` isn't an element's index, ranges (`0..n`), and what comes before
// what (`<` on strings, and sorting), and values as a program writes them. Loaded only when a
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

    // Below 0 when `a` comes before `b`, 0 when they're equal and above 0 when it comes after;
    // NaN, which is neither less than anything nor more, when either is. Strings are in the
    // order of their characters, not of JavaScript's UTF-16 units: those two differ where a
    // character written as two units (from 0xd800) meets one from 0xe000 on.
    function compare(a, b) {
      if (typeof a !== "string") return a < b ? -1 : a > b ? 1 : a == b ? 0 : NaN;
      var n = Math.min(a.length, b.length);
      for (var i = 0; i < n; i++) {
        var x = a.charCodeAt(i);
        var y = b.charCodeAt(i);
        if (x !== y) {
          if (x >= 0xd800 && y >= 0xd800) {
            if (x < 0xe000) x += 0x2800;
            if (y < 0xe000) y += 0x2800;
          }
          return x - y;
        }
      }
      return a.length - b.length;
    }

    // The positions of `xs`'s elements (numbers, or strings) in order, largest first if
    // `descending`: equal ones in the order they're in, and NaN last, either way.
    function order(xs, descending) {
      var way = descending ? -1 : 1;
      return xs
        .map(function (_, i) {
          return i;
        })
        .sort(function (i, j) {
          var by = compare(xs[i], xs[j]);
          if (by !== by) by = (xs[i] !== xs[i]) - (xs[j] !== xs[j]);
          else by *= way;
          return by || i - j;
        });
    }

    // Each struct's fields, in the order it declares them, for those with more than one.
    var declared = Object.create(null);
    function declare(structs) {
      for (var name of Object.keys(structs)) declared[name] = structs[name];
    }

    // `v` as it's written in a program: `Point { x: 1, y: 2 }`, `["a"]`, `["k": 1]`.
    function text(v) {
      if (typeof v === "string") return quoted(v);
      if (typeof v === "function") return "f(" + Array(v.length).fill("_").join(", ") + ")";
      if (!isObject(v)) return String(v);
      if (Array.isArray(v)) return "[" + v.map(text).join(", ") + "]";
      if (v instanceof Promise) return "Task";
      if (v instanceof Uint8Array) return bytes(v);
      if (v[MAP]) {
        var entries = v[MAP].entries(v).map(function (e) {
          return text(e.key) + ": " + text(e.value);
        });
        return entries.length ? "[" + entries.join(", ") + "]" : "[:]";
      }
      var name = v[Symbol.for("duckstruct.struct")];
      var keys = (name !== undefined && declared[name]) || Object.keys(v).sort();
      var own = name === undefined ? "" : name.slice(name.lastIndexOf("/") + 1);
      if (!keys.length) return own.indexOf("::") >= 0 ? own : own ? own + " {}" : "{}";
      var fields = keys.map(function (k) {
        return k + ": " + text(v[k]);
      });
      return (own ? own + " " : "") + "{ " + fields.join(", ") + " }";
    }

    function quoted(s) {
      return (
        '"' +
        s
          .replace(/[\\"]/g, "\\$&")
          .replace(/\n/g, "\\n")
          .replace(/\t/g, "\\t")
          .replace(/\r/g, "\\r")
          .replace(/\$\{/g, "\\${") +
        '"'
      );
    }

    function bytes(v) {
      var escapes = { 10: "\\n", 9: "\\t", 13: "\\r", 34: '\\"', 92: "\\\\", 36: "\\$" };
      var out = 'b"';
      for (var b of v) {
        if (escapes[b]) out += escapes[b];
        else if (b >= 0x20 && b <= 0x7e) out += String.fromCharCode(b);
        else out += "\\x" + (b < 16 ? "0" : "") + b.toString(16);
      }
      return out + '"';
    }

    // What `print` gives the console: a number, string or boolean as it is, and anything
    // else as `text`.
    function printed(v) {
      return typeof v === "object" || typeof v === "function" ? text(v) : v;
    }

    return {
      equals: equals,
      add: add,
      index: index,
      range: range,
      finished: finished,
      compare: compare,
      order: order,
      declare: declare,
      text: text,
      printed: printed,
    };
  })();
