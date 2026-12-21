// Duckstruct trait runtime: dispatches a trait method call on a value whose type isn't
// known at compile time (a function taking `shape: Area`). Loaded only when a program has
// trait impls. All assignments are idempotent so the same file may be embedded multiple
// times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Traits =
  Duckstruct.Lib.Traits ||
  (function () {
    // Which struct a value is, under a key that isn't a visible field.
    var structType = Symbol.for("duckstruct.struct");
    // impls[type][method] = { fn, takesReceiver }
    var impls = {};
    // byTrait[trait][type][method]: the same, by the trait each is from.
    var byTrait = {};
    // traits[name] = the trait's method names
    var traits = {};

    function typeKey(value) {
      switch (typeof value) {
        case "number":
        case "bigint":
          return "number";
        case "string":
          return "string";
        case "boolean":
          return "boolean";
        default:
          // An array's own JavaScript methods (`find`, ...) aren't its Duckstruct ones.
          if (Array.isArray(value)) return "array";
          if (value instanceof Uint8Array) return "bytes";
          if (value != null && value[Symbol.for("duckstruct.map")]) return "__ds_map";
          if (value != null && value[Symbol.for("duckstruct.channel")]) return "__ds_channel";
          return value == null ? undefined : value[structType];
      }
    }

    return {
      // Marks `value` as an instance of struct `name`.
      tag: function (value, name) {
        // An assignment, not `defineProperty`, which is several times slower: a symbol key
        // is left out of `Object.keys`, `for..in` and JSON either way.
        value[structType] = name;
        return value;
      },
      // Registers `fn` as `method` for values of `type` (a struct name, "number", ...).
      // `takesReceiver`: whether the value is passed as the first argument.
      // `trait`: the trait it's from, for calls that name it.
      impl: function (type, method, fn, takesReceiver, trait) {
        var found = { fn: fn, takesReceiver: takesReceiver };
        (impls[type] = impls[type] || {})[method] = found;
        var ofTrait = (byTrait[trait] = byTrait[trait] || {});
        (ofTrait[type] = ofTrait[type] || {})[method] = found;
      },
      // Registers `fn` as the blocking version (for `sync`) of `method`, registered before.
      blocking: function (type, method, fn, trait) {
        byTrait[trait][type][method].blocking = fn;
      },
      // What a method that uses names of the block its impl is in is until that block runs.
      unmade: function (method) {
        return function () {
          console.error(
            "`" + method + "` was called before the block its impl is in, whose names it uses, ran",
          );
          process.exit(1);
        };
      },
      // Records trait `name`'s methods, for `implements`.
      trait: function (name, methods) {
        traits[name] = methods;
      },
      // `value is Name` for struct `Name`.
      isStruct: function (value, name) {
        return value != null && typeof value === "object" && value[structType] === name;
      },
      // `value is Trait`: its type implements every method of the trait (an object, by
      // having them as its own methods).
      implements: function (value, name) {
        var methods = traits[name] || [];
        var forType = impls[typeKey(value)];
        if (forType) {
          return methods.every(function (m) {
            return m in forType;
          });
        }
        return (
          value != null &&
          typeof value === "object" &&
          methods.every(function (m) {
            return typeof value[m] === "function";
          })
        );
      },
      // Calls `method` on `recv`: the implementation for its type (`trait`'s, when given),
      // or else its own method. `blocking`: its blocking version, if it has one.
      call: function (recv, method, args, trait, blocking) {
        var table = trait === undefined ? impls : byTrait[trait] || {};
        var found = (table[typeKey(recv)] || {})[method];
        if (found) {
          var fn = (blocking && found.blocking) || found.fn;
          return fn.apply(null, found.takesReceiver ? [recv].concat(args) : args);
        }
        return recv[method].apply(recv, args);
      },
    };
  })();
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
    var CHANNEL = Symbol.for("duckstruct.channel");
    // What marks an array as a tuple, `(a, b)`: it's written so, and is otherwise an array.
    var TUPLE = Symbol.for("duckstruct.tuple");

    // The array `xs`, as a tuple.
    function tuple(xs) {
      // (Assigned, as a struct's type is: see `traits.js`.)
      xs[TUPLE] = true;
      return xs;
    }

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
      // A channel is itself: equal only to itself, which `===` said.
      if (a[CHANNEL] || b[CHANNEL]) return false;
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
      if (typeof i === "bigint") i = Number(i);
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

    // Integer types: what each holds, and stopping the program when a result doesn't
    // fit or an integer is divided by zero. `i64` and `u64` are `BigInt`s; the others,
    // plain numbers.
    var LIMITS = {
      i8: [-128, 127],
      i16: [-32768, 32767],
      i32: [-2147483648, 2147483647],
      u8: [0, 255],
      u16: [0, 65535],
      u32: [0, 4294967295],
      i64: [-(2n ** 63n), 2n ** 63n - 1n],
      u64: [0n, 2n ** 64n - 1n],
    };
    var BITS = { i8: 8, i16: 16, i32: 32, u8: 8, u16: 16, u32: 32, i64: 64, u64: 64 };

    function stopWith(message) {
      console.error(message);
      process.exit(1);
    }

    // `v`, the result of arithmetic on integers of type `t`, if it fits in one.
    function fit(v, t) {
      var l = LIMITS[t];
      if (!(v >= l[0] && v <= l[1])) {
        stopWith("integer overflow: the result doesn't fit in " + (t[0] === "i" ? "an " : "a ") + t);
      }
      // `-0` is `0` for integers.
      return typeof v === "number" ? v + 0 : v;
    }

    // `v` wrapped to the bits of integer type `t`, as a shift left gives it.
    function wrap(v, t) {
      switch (t) {
        case "i8": return (v << 24) >> 24;
        case "i16": return (v << 16) >> 16;
        case "i32": return v | 0;
        case "u8": return v & 0xff;
        case "u16": return v & 0xffff;
        case "u32": return v >>> 0;
        case "i64": return BigInt.asIntN(64, v);
        case "u64": return BigInt.asUintN(64, v);
      }
      return v;
    }

    // `n`, an amount to shift a value of type `t` by, as a plain number, if it's less
    // than the type's width in bits.
    function amount(n, t) {
      var bits = BITS[t];
      if (!(n >= 0 && n < bits)) {
        stopWith("shift amount is out of range: " + (t[0] === "i" ? "an " : "a ") + t + " shifts by 0 to " + (bits - 1));
      }
      return Number(n);
    }

    // `a << n` for `a` of integer type `t`: the bits shifted past its width dropped.
    function shl(a, n, t) {
      n = amount(n, t);
      return wrap(typeof a === "bigint" ? a << BigInt(n) : a << n, t);
    }

    // `a >> n` for `a` of integer type `t`: arithmetic for a signed type, logical for an
    // unsigned one.
    function shr(a, n, t) {
      n = amount(n, t);
      if (typeof a === "bigint") return a >> BigInt(n);
      return t === "u32" ? a >>> n : a >> n;
    }

    // `a / b` on integers: toward zero.
    function idiv(a, b, t) {
      if (typeof a === "bigint") {
        if (b === 0n) stopWith("division by zero");
        return fit(a / b, t);
      }
      if (b === 0) stopWith("division by zero");
      return fit(Math.trunc(a / b), t);
    }

    // `a % b` on integers: with the sign of `a`.
    function irem(a, b, t) {
      if (typeof a === "bigint") {
        if (b === 0n) stopWith("division by zero");
        return a % b;
      }
      if (b === 0) stopWith("division by zero");
      return (a % b) + 0;
    }

    // `v as to`, `v` of type `from`: a float to an integer truncates and saturates (`NaN`
    // is 0), an integer to a narrower one wraps.
    // A `from` of `null` is a number whose type isn't known when compiling: a `BigInt` is
    // an `i64` or a `u64`, and another is taken as a float.
    function cast(v, from, to) {
      var float =
        from === null
          ? typeof v !== "bigint"
          : from === "f16" || from === "bf16" || from === "f32" || from === "f64";
      if (to === "f64") return Number(v);
      if (to === "f32") return Math.fround(Number(v));
      if (to === "f16") return f16round(Number(v));
      if (to === "bf16") return bf16round(Number(v));
      var l = LIMITS[to];
      var big = to === "i64" || to === "u64";
      if (float) {
        if (v !== v) return big ? 0n : 0;
        v = Math.trunc(v);
        if (v <= Number(l[0])) return l[0];
        if (v >= Number(l[1])) return l[1];
        return big ? BigInt(v) : v;
      }
      var b = BigInt(v);
      var bits = BigInt(BITS[to]);
      var w = to[0] === "i" ? BigInt.asIntN(Number(bits), b) : BigInt.asUintN(Number(bits), b);
      return big ? w : Number(w);
    }

    // `x` rounded to a float with `precision` bits of significand and exponents from
    // `minExp` to `maxExp`: to the nearest, ties to even, once (see `round_float` in
    // `crates/ast/src/num.rs`, which the checker uses).
    function roundFloat(x, precision, minExp, maxExp) {
      if (x !== x || x === 0 || x === Infinity || x === -Infinity) return x;
      var a = Math.abs(x);
      var e = Math.floor(Math.log2(a));
      if (Math.pow(2, e) > a) e--;
      else if (Math.pow(2, e + 1) <= a) e++;
      if (e < minExp) e = minExp;
      var q = Math.pow(2, e - precision + 1);
      var r = a / q;
      var whole = Math.floor(r);
      var d = r - whole;
      var n = d < 0.5 ? whole : d > 0.5 ? whole + 1 : whole % 2 === 0 ? whole : whole + 1;
      var y = n * q;
      if (y >= Math.pow(2, maxExp + 1)) y = Infinity;
      return x < 0 ? -y : y;
    }
    function f16round(x) {
      return roundFloat(x, 11, -14, 15);
    }
    function bf16round(x) {
      return roundFloat(x, 8, -126, 127);
    }

    // An `f16`'s 16 bits, and the `f16` with these bits (every NaN's are `0x7e00`).
    function f16bits(x) {
      if (x !== x) return 0x7e00;
      var sign = x < 0 || (x === 0 && 1 / x < 0) ? 0x8000 : 0;
      var a = Math.abs(x);
      if (a === Infinity) return sign | 0x7c00;
      // Below the smallest normal one, a multiple of 2^-24.
      if (a < Math.pow(2, -14)) return sign | (a * Math.pow(2, 24));
      var e = Math.floor(Math.log2(a));
      if (Math.pow(2, e) > a) e--;
      else if (Math.pow(2, e + 1) <= a) e++;
      return sign | ((e + 15) << 10) | ((a / Math.pow(2, e) - 1) * 1024);
    }
    function f16ofBits(b) {
      var sign = b & 0x8000 ? -1 : 1;
      var e = (b >> 10) & 0x1f;
      var m = b & 0x3ff;
      if (e === 0) return sign * m * Math.pow(2, -24);
      if (e === 31) return m ? NaN : sign * Infinity;
      return sign * (1 + m / 1024) * Math.pow(2, e - 15);
    }
    // A `bf16`'s 16 bits, the top half of an `f32`'s (every NaN's are `0x7fc0`), and back.
    var view = new DataView(new ArrayBuffer(4));
    function bf16bits(x) {
      if (x !== x) return 0x7fc0;
      view.setFloat32(0, x);
      return view.getUint32(0) >>> 16;
    }
    function bf16ofBits(b) {
      view.setUint32(0, (b << 16) >>> 0);
      return view.getFloat32(0);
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
          return compareKeys(xs[i], xs[j], way) || i - j;
        });
    }

    // How key `a` goes with `b`, `way` being 1, or -1 for the other way round: a tuple's or
    // an array's part by part, the first that differs deciding, and one that runs out first
    // being less. NaN goes after any number either way.
    function compareKeys(a, b, way) {
      if (Array.isArray(a)) {
        var n = Math.min(a.length, b.length);
        for (var i = 0; i < n; i++) {
          var part = compareKeys(a[i], b[i], way);
          if (part) return part;
        }
        return (a.length - b.length) * way;
      }
      var by = compare(a, b);
      if (by !== by) return (a !== a) - (b !== b);
      return by * way;
    }

    // Each struct's fields, in the order it declares them, for those with more than one.
    var declared = Object.create(null);
    // The variants of enums none of whose variants have fields, which JSON writes as names.
    var namesOnly = Object.create(null);
    function declare(structs, names) {
      for (var name of Object.keys(structs)) declared[name] = structs[name];
      for (var variant of names || []) namesOnly[variant] = true;
    }

    // `v` as it's written in a program: `Point { x: 1, y: 2 }`, `["a"]`, `["k": 1]`.
    function text(v) {
      if (typeof v === "string") return quoted(v);
      if (typeof v === "function") return "f(" + Array(v.length).fill("_").join(", ") + ")";
      if (!isObject(v)) return String(v);
      if (Array.isArray(v) && v[TUPLE]) {
        return "(" + v.map(text).join(", ") + (v.length === 1 ? ",)" : ")");
      }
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
      // The prelude's `Set`: its elements alone.
      if (isSet(v, own)) {
        return "Set {" + v.__elements[MAP].entries(v.__elements).map(function (e) {
          return text(e.key);
        }).join(", ") + "}";
      }
      if (!keys.length) return own.indexOf("::") >= 0 ? own : own ? own + " {}" : "{}";
      var fields = keys.map(function (k) {
        return k + ": " + text(v[k]);
      });
      return (own ? own + " " : "") + "{ " + fields.join(", ") + " }";
    }

    // Whether `v`, a struct whose own name is `own`, is the prelude's `Set`, which keeps
    // its elements as the keys of the map in its one field, `__elements`.
    function isSet(v, own) {
      var held = v.__elements;
      return own === "Set" && held != null && held[MAP] !== undefined;
    }

    // `v` as JSON text, as `T::encode` writes it (see the json module): a struct's fields in
    // declared order, a plain object's by name, `None` as `null`, an enum's variant tagged
    // with `"type"`, or as its name when no variant of its enum has fields. The checker
    // keeps out what JSON can't hold.
    function json(v) {
      if (typeof v === "string") return JSON.stringify(v);
      if (typeof v === "number") return isFinite(v) ? String(v) : "null";
      if (typeof v === "bigint" || typeof v === "boolean") return String(v);
      if (!isObject(v)) return "null";
      if (Array.isArray(v)) return "[" + v.map(json).join(",") + "]";
      if (v[MAP]) {
        var entries = v[MAP].entries(v).map(function (e) {
          return JSON.stringify(String(e.key)) + ":" + json(e.value);
        });
        return "{" + entries.join(",") + "}";
      }
      var name = v[Symbol.for("duckstruct.struct")];
      var own = name === undefined ? "" : name.slice(name.lastIndexOf("/") + 1);
      if (own === "Option::None") return "null";
      // The prelude's `Set`: an array of its elements.
      if (isSet(v, own)) {
        return "[" + v.__elements[MAP].entries(v.__elements).map(function (e) {
          return json(e.key);
        }).join(",") + "]";
      }
      if (own === "Option::Some") return json(v.value);
      // A `Json` value is the JSON it holds.
      if (name !== undefined && name.indexOf("json/Json::") === 0) {
        if (own === "Json::Null") return "null";
        if (own === "Json::Array") return json(v.items);
        if (own === "Json::Object") {
          return "{" + v.fields.map(function (f) { return JSON.stringify(f.key) + ":" + json(f.value); }).join(",") + "}";
        }
        return json(v.value);
      }
      var cut = own.lastIndexOf("::");
      var variant = cut >= 0 ? own.slice(cut + 2) : "";
      if (cut >= 0 && namesOnly[name]) return JSON.stringify(variant);
      var keys = (name !== undefined && declared[name]) || Object.keys(v);
      if (name === undefined) keys = keys.slice().sort();
      var fields = keys.map(function (k) {
        return JSON.stringify(k) + ":" + json(v[k]);
      });
      if (cut >= 0) fields.unshift('"type":' + JSON.stringify(variant));
      return "{" + fields.join(",") + "}";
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
      if (typeof v === "bigint") return String(v);
      return typeof v === "object" || typeof v === "function" ? text(v) : v;
    }

    return {
      equals: equals,
      add: add,
      tuple: tuple,
      index: index,
      range: range,
      finished: finished,
      compare: compare,
      order: order,
      declare: declare,
      text: text,
      json: json,
      printed: printed,
      fit: fit,
      idiv: idiv,
      irem: irem,
      shl: shl,
      shr: shr,
      cast: cast,
      f16round: f16round,
      bf16round: bf16round,
      f16bits: f16bits,
      f16ofBits: f16ofBits,
      bf16bits: bf16bits,
      bf16ofBits: bf16ofBits,
    };
  })();
// Duckstruct primitive list runtime. Loaded only when a list primitive method is
// used in a way that defers to the runtime (e.g. non-constant `.push`).
// All assignments are idempotent so the same file may be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Primitive = Duckstruct.Lib.Primitive || {};
Duckstruct.Lib.Primitive.List = Duckstruct.Lib.Primitive.List || {
  // Returns a new array with `x` appended. Mirrors duckstruct's `.push` semantics
  // (returns the array, not the new length).
  push: function (arr, x) {
    return arr.concat([x]);
  },
  // `push` where nothing else can see `arr` once this run of a loop has made it (see
  // crates/codegen/src/js/owned.rs): appends in place to an array the run made, marked
  // with its `token`, and copies (and marks) any other, which may be shared.
  pushOwned: function (arr, x, token) {
    if (arr[Duckstruct.Lib.Primitive.List.owner] === token) {
      arr.push(x);
      return arr;
    }
    var copy = arr.concat([x]);
    copy[Duckstruct.Lib.Primitive.List.owner] = token;
    return copy;
  },
  // Which run of a loop made an array, out of sight of anything else.
  owner: Symbol("duckstruct.owner"),
};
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
      return Math.floor(x);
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
        return n > 0 ? s.repeat(Math.floor(n)) : "";
      },
    };
  })();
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
      return Math.floor(x);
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
    return {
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
      to_hex: function (b) {
        var out = "";
        for (var i = 0; i < b.length; i++) out += (b[i] < 16 ? "0" : "") + b[i].toString(16);
        return out;
      },
      from_string: function (s) {
        return new TextEncoder().encode(s);
      },
      // `xs.to_bytes()`: each element must be a whole number from 0 to 255, or the program
      // stops saying which isn't (the Playground stands in for `process`).
      from_array: function (xs) {
        for (var i = 0; i < xs.length; i++) {
          var x = xs[i];
          if (!(x >= 0 && x <= 255 && Math.floor(x) === x)) {
            console.error(
              "index " + i + " holds " + x + ", which isn't a byte: a whole number from 0 to 255"
            );
            process.exit(1);
          }
        }
        return Uint8Array.from(xs);
      },
    };
  })();
// Duckstruct's maps (docs/design/map.md): immutable, with their keys in the order they were
// added. Loaded only when a program has maps. All assignments are idempotent so the same
// file may be embedded multiple times.
//
// Copying a map to change it would take quadratic time to build one a key at a time, so the
// versions of a map share one store. The newest has it: a change is made there, and leaves
// on the version before it how to undo the change, and the version after. A version that's
// used again once there's a newer one copies the newest's store and undoes the changes back
// to itself, and from then on has a store of its own.
//
// Versions refer to newer ones and never to older, so the past of a map isn't kept alive.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Primitive = Duckstruct.Lib.Primitive || {};
Duckstruct.Lib.Primitive.Map =
  Duckstruct.Lib.Primitive.Map ||
  (function () {
    // What tells a map from an object, in the other runtime files too.
    var MAP = Symbol.for("duckstruct.map");

    // `store`: `{ entries, places, texts }`, or null once there's a newer version.
    // `entries` are `{ key, value }` in order, with null where one was removed; `places`
    // is where each key is, and `texts` the same for keys JavaScript would tell apart by which
    // they are, by their text (`textOf`), or null.
    function Version(store, size) {
      this.store = store;
      this.size = size;
      // For an older version: the newer one, and what was at `at` before its change
      // (undefined when there was nothing: the entry was added).
      this.next = null;
      this.at = 0;
      this.before = undefined;
    }

    // What struct a value is, where `traits.js` keeps it.
    var STRUCT = Symbol.for("duckstruct.struct");

    // A key as text that only an equal one has: each part says what it is, and how long.
    function textOf(key) {
      switch (typeof key) {
        case "number":
          return "n" + (key === 0 ? 0 : key) + ";";
        case "string":
          return "s" + key.length + ":" + key;
        case "boolean":
          return key ? "t" : "f";
      }
      var text;
      if (key instanceof Uint8Array) {
        text = "b" + key.length + ":";
        for (var i = 0; i < key.length; i++) text += String.fromCharCode(key[i]);
        return text;
      }
      text = "{" + key[STRUCT] + "{";
      var fields = Object.keys(key).sort();
      for (var f = 0; f < fields.length; f++) text += fields[f] + ":" + textOf(key[fields[f]]);
      return text + "}";
    }

    function placeOf(store, key) {
      if (typeof key === "object") {
        return store.texts === null ? undefined : store.texts.get(textOf(key));
      }
      return store.places.get(key);
    }

    function setPlace(store, key, at) {
      if (typeof key === "object") {
        if (store.texts === null) store.texts = new Map();
        store.texts.set(textOf(key), at);
      } else {
        store.places.set(key, at);
      }
    }

    function storeOf(entries) {
      var store = { entries: entries, places: new Map(), texts: null };
      for (var i = 0; i < entries.length; i++) {
        if (entries[i] !== null) setPlace(store, entries[i].key, i);
      }
      return store;
    }

    // `map`'s store, made for it if a newer version has the one it had.
    function own(map) {
      if (map.store !== null) return map.store;
      var older = [];
      var newest = map;
      while (newest.store === null) {
        older.push(newest);
        newest = newest.next;
      }
      var entries = newest.store.entries.slice();
      for (var i = older.length - 1; i >= 0; i--) {
        if (older[i].before === undefined) entries.length = older[i].at;
        else entries[older[i].at] = older[i].before;
      }
      // (Gaps stay: versions older still undo their changes by place.)
      map.store = storeOf(entries);
      map.next = null;
      map.before = undefined;
      return map.store;
    }

    // The version after `map`, its store changed at `at`, where `before` was.
    function changed(map, size, at, before) {
      var after = new Version(map.store, size);
      map.store = null;
      map.next = after;
      map.at = at;
      map.before = before;
      return after;
    }

    function isMap(v) {
      return v instanceof Version;
    }

    // A key as it's named in a message. `within`: in a struct, where text is in quotes.
    function shown(key, within) {
      if (typeof key !== "object") {
        return within && typeof key === "string" ? '"' + key + '"' : String(key);
      }
      if (key instanceof Uint8Array) {
        var hex = "";
        for (var i = 0; i < key.length; i++) hex += (key[i] < 16 ? "0" : "") + key[i].toString(16);
        return hex;
      }
      var name = String(key[STRUCT]).split("/").pop();
      // One in another may go on without end.
      if (within && Object.keys(key).length > 0) return name + " { ... }";
      var fields = Object.keys(key)
        .sort()
        .map(function (f) {
          return f + ": " + shown(key[f], true);
        });
      return fields.length === 0 ? name : name + " { " + fields.join(", ") + " }";
    }

    var Maps = {
      // `[k: v, ...]`, as `[[k, v], ...]`.
      of: function (pairs) {
        var map = new Version(storeOf([]), 0);
        for (var i = 0; i < pairs.length; i++) map = Maps.set(map, pairs[i][0], pairs[i][1]);
        return map;
      },
      length: function (map) {
        return map.size;
      },
      has: function (map, key) {
        return placeOf(own(map), key) !== undefined;
      },
      // `map[key]`: or else the program stops with why, as `xs[i]` does.
      at: function (map, key) {
        var store = own(map);
        var at = placeOf(store, key);
        if (at === undefined) {
          console.error("the map has no key " + shown(key, false));
          process.exit(1);
        }
        return store.entries[at].value;
      },
      get_or: function (map, key, other) {
        var store = own(map);
        var at = placeOf(store, key);
        return at === undefined ? other : store.entries[at].value;
      },
      set: function (map, key, value) {
        var store = own(map);
        var at = placeOf(store, key);
        if (at === undefined) {
          at = store.entries.length;
          // (`-0` is the key `0`.)
          store.entries.push({ key: key === 0 ? 0 : key, value: value });
          setPlace(store, key, at);
          return changed(map, map.size + 1, at, undefined);
        }
        var before = store.entries[at];
        store.entries[at] = { key: before.key, value: value };
        return changed(map, map.size, at, before);
      },
      remove: function (map, key) {
        var store = own(map);
        var at = placeOf(store, key);
        if (at === undefined) return map;
        // Mostly gaps: a new store without them, leaving `map` the one it has.
        if (store.entries.length > 16 && store.entries.length > 2 * map.size) {
          map = new Version(storeOf(Maps.entries(map)), map.size);
          store = map.store;
          at = placeOf(store, key);
        }
        var before = store.entries[at];
        store.entries[at] = null;
        if (typeof key === "object") store.texts.delete(textOf(key));
        else store.places.delete(key);
        return changed(map, map.size - 1, at, before);
      },
      // Nothing to let go of: what a value is held by isn't known here.
      __emptied: function (map) {
        return map;
      },
      keys: function (map) {
        return Maps.entries(map).map(function (entry) {
          return entry.key;
        });
      },
      values: function (map) {
        return Maps.entries(map).map(function (entry) {
          return entry.value;
        });
      },
      entries: function (map) {
        return own(map).entries.filter(function (entry) {
          return entry !== null;
        });
      },
      // What a loop over `v` goes through, when it isn't known to be a map or an array.
      items: function (v) {
        return isMap(v) ? Maps.entries(v) : v;
      },
      // The same keys, with values that are `equal`, in any order.
      equals: function (a, b, equal) {
        if (a === b) return true;
        if (a.size !== b.size) return false;
        // (Getting one's store may take the other's only while it's copied.)
        var entries = Maps.entries(a);
        var store = own(b);
        return entries.every(function (entry) {
          var at = placeOf(store, entry.key);
          return at !== undefined && equal(entry.value, store.entries[at].value);
        });
      },
    };
    Object.defineProperty(Version.prototype, MAP, { value: Maps });
    return Maps;
  })();
// The `time` module's timer. Loaded only when a program uses it. All assignments are
// idempotent so the same file may be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Time =
  Duckstruct.Lib.Time ||
  (function () {
    // The longest a timer can be set for: a longer one would go off at once.
    var longest = 2147483647;

    // Calls `done` after `ms` milliseconds. `timer.id` is what to clear to stop it.
    function after(timer, ms, done) {
      if (ms > longest) {
        timer.id = setTimeout(function () {
          after(timer, ms - longest, done);
        }, longest);
      } else {
        // A timer can go off a little early.
        timer.id = setTimeout(done, ms > 0 ? Math.ceil(ms) + 1 : 0);
      }
    }

    return {
      // A promise of nothing, kept after `ms` milliseconds.
      sleep: function (ms) {
        var timer = { id: null };
        var begin = function (done) {
          after(timer, ms, done);
        };
        // A task, in a program that can cancel one.
        if (!Duckstruct.Lib.Tasks) return new Promise(begin);
        return Duckstruct.Lib.Tasks.leaf(begin, function () {
          clearTimeout(timer.id);
        });
      },
      // For `sync`: nothing else runs meanwhile, and there's no way here to wait but to keep
      // looking at the time.
      sleepSync: function (ms) {
        var end = Date.now() + ms;
        while (Date.now() < end) {}
      },
    };
  })();
(async () => {
Duckstruct.Lib.Values.declare({ "TextError": ["at", "byte"], "json/Field": ["key", "value"], "json/JsonError": ["reason", "at", "path"], "json/Tok": ["kind", "text", "at"], "json/Lex": ["tokens", "mode", "text", "hex", "high", "start", "error", "at"], "json/Open": ["object", "items", "fields", "key"], "json/Parse": ["stack", "done", "want", "error", "at"] });
Duckstruct.Lib.Traits.trait("Members", ["has", "add", "remove", "length", "to_array", "union", "intersect", "difference", "is_subset"]);
Duckstruct.Lib.Traits.trait("json/Access", ["get", "at", "as_number", "as_string", "as_bool", "as_array", "as_object", "is_null"]);
Duckstruct.Lib.Traits.impl("Set", "add", Set$add$2, true, "Members");
Duckstruct.Lib.Traits.impl("Set", "difference", Set$difference$3, true, "Members");
Duckstruct.Lib.Traits.impl("Set", "has", Set$has$4, true, "Members");
Duckstruct.Lib.Traits.impl("Set", "intersect", Set$intersect$5, true, "Members");
Duckstruct.Lib.Traits.impl("Set", "is_subset", Set$is_subset$6, true, "Members");
Duckstruct.Lib.Traits.impl("Set", "length", Set$length$7, true, "Members");
Duckstruct.Lib.Traits.impl("Set", "remove", Set$remove$8, true, "Members");
Duckstruct.Lib.Traits.impl("Set", "to_array", Set$to_array$9, true, "Members");
Duckstruct.Lib.Traits.impl("Set", "union", Set$union$10, true, "Members");
Duckstruct.Lib.Traits.impl("json/Json::Array", "as_array", json$Json$as_array$11, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Array", "as_bool", json$Json$as_bool$12, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Array", "as_number", json$Json$as_number$13, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Array", "as_object", json$Json$as_object$14, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Array", "as_string", json$Json$as_string$15, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Array", "at", json$Json$at$16, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Array", "get", json$Json$get$17, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Array", "is_null", json$Json$is_null$18, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Bool", "as_array", json$Json$as_array$11, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Bool", "as_bool", json$Json$as_bool$12, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Bool", "as_number", json$Json$as_number$13, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Bool", "as_object", json$Json$as_object$14, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Bool", "as_string", json$Json$as_string$15, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Bool", "at", json$Json$at$16, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Bool", "get", json$Json$get$17, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Bool", "is_null", json$Json$is_null$18, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Null", "as_array", json$Json$as_array$11, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Null", "as_bool", json$Json$as_bool$12, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Null", "as_number", json$Json$as_number$13, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Null", "as_object", json$Json$as_object$14, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Null", "as_string", json$Json$as_string$15, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Null", "at", json$Json$at$16, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Null", "get", json$Json$get$17, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Null", "is_null", json$Json$is_null$18, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Number", "as_array", json$Json$as_array$11, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Number", "as_bool", json$Json$as_bool$12, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Number", "as_number", json$Json$as_number$13, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Number", "as_object", json$Json$as_object$14, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Number", "as_string", json$Json$as_string$15, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Number", "at", json$Json$at$16, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Number", "get", json$Json$get$17, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Number", "is_null", json$Json$is_null$18, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Object", "as_array", json$Json$as_array$11, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Object", "as_bool", json$Json$as_bool$12, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Object", "as_number", json$Json$as_number$13, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Object", "as_object", json$Json$as_object$14, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Object", "as_string", json$Json$as_string$15, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Object", "at", json$Json$at$16, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Object", "get", json$Json$get$17, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::Object", "is_null", json$Json$is_null$18, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::String", "as_array", json$Json$as_array$11, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::String", "as_bool", json$Json$as_bool$12, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::String", "as_number", json$Json$as_number$13, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::String", "as_object", json$Json$as_object$14, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::String", "as_string", json$Json$as_string$15, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::String", "at", json$Json$at$16, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::String", "get", json$Json$get$17, true, "json/Access");
Duckstruct.Lib.Traits.impl("json/Json::String", "is_null", json$Json$is_null$18, true, "json/Access");
Duckstruct.Lib.Traits.trait("Search", ["find", "any", "all", "position"]);
Duckstruct.Lib.Traits.impl("array", "all", array$all$19, true, "Search");
Duckstruct.Lib.Traits.impl("array", "any", array$any$20, true, "Search");
Duckstruct.Lib.Traits.impl("array", "find", array$find$21, true, "Search");
Duckstruct.Lib.Traits.impl("array", "position", array$position$22, true, "Search");
async function time$sleep(ms) { return (await (async () => { return (await Duckstruct.Lib.Time.sleep(ms)); })()); }
const time$__RANGE = 'a date and time must be from -271821-04-20T00:00Z to +275760-09-13T00:00Z';
function json$__digit(c) { return ((Duckstruct.Lib.Values.compare(c, '0') >= 0) && (Duckstruct.Lib.Values.compare(c, '9') <= 0)) && (Duckstruct.Lib.Primitive.Str.length(c) === 1); }
function json$__letter(c) { return ((Duckstruct.Lib.Values.compare(c, 'a') >= 0) && (Duckstruct.Lib.Values.compare(c, 'z') <= 0)) && (Duckstruct.Lib.Primitive.Str.length(c) === 1); }
function json$__number_char(c) { return ((((json$__digit(c) || (c === '-')) || (c === '+')) || (c === '.')) || (c === 'e')) || (c === 'E'); }
function json$__hex_value(c) { return json$__digit(c) ? (() => { return Duckstruct.Lib.Values.fit(((c).codePointAt(0) ?? -1) - 48, "i32"); })() : ((Duckstruct.Lib.Values.compare(c, 'a') >= 0) && (Duckstruct.Lib.Values.compare(c, 'f') <= 0)) && (Duckstruct.Lib.Primitive.Str.length(c) === 1) ? (() => { return Duckstruct.Lib.Values.fit(((c).codePointAt(0) ?? -1) - 87, "i32"); })() : ((Duckstruct.Lib.Values.compare(c, 'A') >= 0) && (Duckstruct.Lib.Values.compare(c, 'F') <= 0)) && (Duckstruct.Lib.Primitive.Str.length(c) === 1) ? (() => { return Duckstruct.Lib.Values.fit(((c).codePointAt(0) ?? -1) - 55, "i32"); })() : -1; }
function json$__hex_number(h) { return ((__ds_iter) => { 
        let __ds_acc = 0;
        for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++) {
          const c = __ds_iter[__ds_k];
          const n = __ds_acc;
          const i = __ds_k;
          __ds_acc = Duckstruct.Lib.Values.fit((Duckstruct.Lib.Values.fit(n * 16, "i32")) + json$__hex_value(c), "i32");
        }
        return __ds_acc;
       })(Duckstruct.Lib.Primitive.Str.chars(h)); }
function json$__number_state(s, c) { return (s === 0) && (c === '-') ? 1 : ((s === 0) || (s === 1)) && (c === '0') ? 2 : ((s === 0) || (s === 1)) && json$__digit(c) ? 3 : (s === 3) && json$__digit(c) ? 3 : ((s === 2) || (s === 3)) && (c === '.') ? 4 : ((s === 4) || (s === 5)) && json$__digit(c) ? 5 : (((s === 2) || (s === 3)) || (s === 5)) && ((c === 'e') || (c === 'E')) ? 6 : (s === 6) && ((c === '+') || (c === '-')) ? 7 : (((s === 6) || (s === 7)) || (s === 8)) && json$__digit(c) ? 8 : -1; }
function json$__is_number(t) { return (() => { const s = ((__ds_iter) => { 
        let __ds_acc = 0;
        for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++) {
          const c = __ds_iter[__ds_k];
          const s = __ds_acc;
          const i = __ds_k;
          __ds_acc = json$__number_state(s, c);
        }
        return __ds_acc;
       })(Duckstruct.Lib.Primitive.Str.chars(t)); return (((s === 2) || (s === 3)) || (s === 5)) || (s === 8); })(); }
function json$__lex_fail(l, why, at) { return Duckstruct.Lib.Traits.tag({ tokens: l.tokens, mode: l.mode, text: l.text, hex: l.hex, high: l.high, start: l.start, error: why, at: at }, "json/Lex"); }
function json$__append(l, mode, more) { return (() => { const __ds_destructure0 = l; const tokens = __ds_destructure0.tokens; const text = __ds_destructure0.text; const hex = __ds_destructure0.hex; const high = __ds_destructure0.high; const start = __ds_destructure0.start; return Duckstruct.Lib.Traits.tag({ tokens: tokens, mode: mode, text: text + more, hex: hex, high: high, start: start, error: '', at: 0 }, "json/Lex"); })(); }
function json$__lex_end(l, i) { return l.mode === 4 ? (() => { return json$__is_number(l.text) ? (() => { return Duckstruct.Lib.Traits.tag({ tokens: Duckstruct.Lib.Primitive.List.push(l.tokens, Duckstruct.Lib.Traits.tag({ kind: 'number', text: l.text, at: l.start }, "json/Tok")), mode: 0, text: '', hex: '', high: 0, start: i, error: '', at: 0 }, "json/Lex"); })() : (() => { return json$__lex_fail(l, ('malformed number `' + l.text) + '`', l.start); })(); })() : l.mode === 5 ? (() => { return ((l.text === 'true') || (l.text === 'false')) || (l.text === 'null') ? (() => { return Duckstruct.Lib.Traits.tag({ tokens: Duckstruct.Lib.Primitive.List.push(l.tokens, Duckstruct.Lib.Traits.tag({ kind: 'word', text: l.text, at: l.start }, "json/Tok")), mode: 0, text: '', hex: '', high: 0, start: i, error: '', at: 0 }, "json/Lex"); })() : (() => { return json$__lex_fail(l, ('unexpected `' + l.text) + '`', l.start); })(); })() : (() => { return l; })(); }
function json$__between(l, c, i) { return l.error !== '' ? (() => { return l; })() : (((c === ' ') || (c === '\t')) || (c === '\n')) || (c === '\r') ? (() => { return l; })() : (((((c === '{') || (c === '}')) || (c === '[')) || (c === ']')) || (c === ':')) || (c === ',') ? (() => { return Duckstruct.Lib.Traits.tag({ tokens: Duckstruct.Lib.Primitive.List.push(l.tokens, Duckstruct.Lib.Traits.tag({ kind: c, text: c, at: i }, "json/Tok")), mode: 0, text: '', hex: '', high: 0, start: i, error: '', at: 0 }, "json/Lex"); })() : c === '"' ? (() => { return Duckstruct.Lib.Traits.tag({ tokens: l.tokens, mode: 1, text: '', hex: '', high: 0, start: i, error: '', at: 0 }, "json/Lex"); })() : (c === '-') || json$__digit(c) ? (() => { return Duckstruct.Lib.Traits.tag({ tokens: l.tokens, mode: 4, text: c, hex: '', high: 0, start: i, error: '', at: 0 }, "json/Lex"); })() : json$__letter(c) ? (() => { return Duckstruct.Lib.Traits.tag({ tokens: l.tokens, mode: 5, text: c, hex: '', high: 0, start: i, error: '', at: 0 }, "json/Lex"); })() : (() => { return json$__lex_fail(l, ('unexpected `' + c) + '`', i); })(); }
function json$__in_string(l, c, i) { return (l.high !== 0) && (c !== '\\') ? (() => { return json$__lex_fail(l, 'lone surrogate in a \\u escape', i); })() : c === '"' ? (() => { return Duckstruct.Lib.Traits.tag({ tokens: Duckstruct.Lib.Primitive.List.push(l.tokens, Duckstruct.Lib.Traits.tag({ kind: 'string', text: l.text, at: l.start }, "json/Tok")), mode: 0, text: '', hex: '', high: 0, start: i, error: '', at: 0 }, "json/Lex"); })() : c === '\\' ? (() => { return json$__append(l, 2, ''); })() : ((c).codePointAt(0) ?? -1) < 32 ? (() => { return json$__lex_fail(l, 'control character in a string', i); })() : (() => { return json$__append(l, 1, c); })(); }
function json$__escape(l, c, i) { return c === 'u' ? (() => { return Duckstruct.Lib.Traits.tag({ tokens: l.tokens, mode: 3, text: l.text, hex: '', high: l.high, start: l.start, error: '', at: 0 }, "json/Lex"); })() : l.high !== 0 ? (() => { return json$__lex_fail(l, 'lone surrogate in a \\u escape', i); })() : ((c === '"') || (c === '\\')) || (c === '/') ? (() => { return json$__append(l, 1, c); })() : c === 'n' ? (() => { return json$__append(l, 1, '\n'); })() : c === 't' ? (() => { return json$__append(l, 1, '\t'); })() : c === 'r' ? (() => { return json$__append(l, 1, '\r'); })() : c === 'b' ? (() => { return json$__append(l, 1, String.fromCodePoint(8)); })() : c === 'f' ? (() => { return json$__append(l, 1, String.fromCodePoint(12)); })() : (() => { return json$__lex_fail(l, ('unknown escape `\\' + c) + '`', i); })(); }
function json$__unescaped(l) { return (() => { const __ds_destructure1 = l; const tokens = __ds_destructure1.tokens; const text = __ds_destructure1.text; const start = __ds_destructure1.start; return Duckstruct.Lib.Traits.tag({ tokens: tokens, mode: 1, text: text, hex: '', high: 0, start: start, error: '', at: 0 }, "json/Lex"); })(); }
function json$__hex_digit(l, c, i) { return (() => { const d = json$__hex_value(c); return d < 0 ? (() => { return json$__lex_fail(l, 'malformed \\u escape', i); })() : Duckstruct.Lib.Primitive.Str.length(l.hex) < 3 ? (() => { return Duckstruct.Lib.Traits.tag({ tokens: l.tokens, mode: 3, text: l.text, hex: l.hex + c, high: l.high, start: l.start, error: '', at: 0 }, "json/Lex"); })() : (() => { const code = json$__hex_number(l.hex + c); const high = l.high; return (code >= 55296) && (code < 56320) ? (() => { return high !== 0 ? (() => { return json$__lex_fail(l, 'lone surrogate in a \\u escape', i); })() : (() => { return Duckstruct.Lib.Traits.tag({ tokens: l.tokens, mode: 1, text: l.text, hex: '', high: code, start: l.start, error: '', at: 0 }, "json/Lex"); })(); })() : (code >= 56320) && (code < 57344) ? (() => { return high === 0 ? (() => { return json$__lex_fail(l, 'lone surrogate in a \\u escape', i); })() : (() => { return json$__append(json$__unescaped(l), 1, String.fromCodePoint((65536 + ((high - 55296) * 1024)) + (Duckstruct.Lib.Values.fit(code - 56320, "i32")))); })(); })() : high !== 0 ? (() => { return json$__lex_fail(l, 'lone surrogate in a \\u escape', i); })() : (() => { return json$__append(json$__unescaped(l), 1, String.fromCodePoint(code)); })(); })(); })(); }
function json$__lex_char(l, c, i) { return l.mode === 1 ? (() => { return json$__in_string(l, c, i); })() : l.mode === 2 ? (() => { return json$__escape(l, c, i); })() : l.mode === 3 ? (() => { return json$__hex_digit(l, c, i); })() : (l.mode === 4) && json$__number_char(c) ? (() => { return json$__append(l, 4, c); })() : (l.mode === 5) && json$__letter(c) ? (() => { return json$__append(l, 5, c); })() : (() => { return json$__between(json$__lex_end(l, i), c, i); })(); }
function json$__lex(text) { return (() => { const first = Duckstruct.Lib.Traits.tag({ tokens: [], mode: 0, text: '', hex: '', high: 0, start: 0, error: '', at: 0 }, "json/Lex"); const lexed = ((__ds_iter) => { 
        let __ds_acc = first;
        for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++) {
          const c = __ds_iter[__ds_k];
          const l = __ds_acc;
          const i = __ds_k;
          __ds_acc = l.error !== '' ? (() => { return l; })() : (() => { return json$__lex_char(l, c, i); })();
        }
        return __ds_acc;
       })(Duckstruct.Lib.Primitive.Str.chars(text)); return lexed.error !== '' ? (() => { return lexed; })() : ((lexed.mode === 1) || (lexed.mode === 2)) || (lexed.mode === 3) ? (() => { return json$__lex_fail(lexed, 'unterminated string', lexed.start); })() : (() => { return json$__lex_end(lexed, Duckstruct.Lib.Primitive.Str.length(text)); })(); })(); }
function json$__start() { return Duckstruct.Lib.Traits.tag({ stack: [], done: [], want: 'value', error: '', at: 0 }, "json/Parse"); }
function json$__wanted(want) { return want === 'value or ]' ? 'a value or `]`' : want === 'key' ? 'a string key' : want === 'key or }' ? 'a string key or `}`' : want === ':' ? '`:`' : want === ', or close' ? '`,` or a closing bracket' : want === 'end' ? 'the end of the text' : 'a value'; }
function json$__fail(p, t) { return (() => { const what = t.kind === 'end' ? 'end of text' : t.kind === 'string' ? 'a string' : t.kind === 'number' ? 'a number' : (() => { return ('`' + t.text) + '`'; })(); return Duckstruct.Lib.Traits.tag({ stack: p.stack, done: p.done, want: p.want, error: (('expected ' + json$__wanted(p.want)) + ', found ') + what, at: t.at }, "json/Parse"); })(); }
function json$__add(p, v) { return p.stack.length === 0 ? (() => { return Duckstruct.Lib.Traits.tag({ stack: [], done: [v], want: 'end', error: '', at: 0 }, "json/Parse"); })() : (() => { const __ds_destructure2 = p; const stack = __ds_destructure2.stack; const done = __ds_destructure2.done; const __ds_destructure3 = stack; const below = __ds_destructure3.slice(0, -1); const top = __ds_destructure3.at(-1); const __ds_destructure4 = top; const object = __ds_destructure4.object; const items = __ds_destructure4.items; const fields = __ds_destructure4.fields; const key = __ds_destructure4.key; return Duckstruct.Lib.Traits.tag({ stack: Duckstruct.Lib.Primitive.List.push(below, Duckstruct.Lib.Traits.tag({ object: object, items: object ? (() => { return items; })() : (() => { return Duckstruct.Lib.Primitive.List.push(items, v); })(), fields: object ? (() => { return Duckstruct.Lib.Primitive.List.push(fields, Duckstruct.Lib.Traits.tag({ key: key, value: v }, "json/Field")); })() : (() => { return fields; })(), key: '' }, "json/Open")), done: done, want: ', or close', error: '', at: 0 }, "json/Parse"); })(); }
function json$__open(p, object, want) { return (() => { const __ds_destructure5 = p; const stack = __ds_destructure5.stack; const done = __ds_destructure5.done; return Duckstruct.Lib.Traits.tag({ stack: Duckstruct.Lib.Primitive.List.push(stack, Duckstruct.Lib.Traits.tag({ object: object, items: [], fields: [], key: '' }, "json/Open")), done: done, want: want, error: '', at: 0 }, "json/Parse"); })(); }
function json$__set_key(p, key) { return (() => { const __ds_destructure6 = p; const stack = __ds_destructure6.stack; const done = __ds_destructure6.done; const __ds_destructure7 = stack; const below = __ds_destructure7.slice(0, -1); const top = __ds_destructure7.at(-1); const __ds_destructure8 = top; const object = __ds_destructure8.object; const items = __ds_destructure8.items; const fields = __ds_destructure8.fields; return Duckstruct.Lib.Traits.tag({ stack: Duckstruct.Lib.Primitive.List.push(below, Duckstruct.Lib.Traits.tag({ object: object, items: items, fields: fields, key: key }, "json/Open")), done: done, want: ':', error: '', at: 0 }, "json/Parse"); })(); }
function json$__close(p) { return (() => { const __ds_destructure9 = p.stack; const below = __ds_destructure9.slice(0, -1); const top = __ds_destructure9.at(-1); return json$__add(Duckstruct.Lib.Traits.tag({ stack: below, done: p.done, want: p.want, error: '', at: 0 }, "json/Parse"), top.object ? (() => { return Duckstruct.Lib.Traits.tag({ fields: top.fields }, "json/Json::Object"); })() : (() => { return Duckstruct.Lib.Traits.tag({ items: top.items }, "json/Json::Array"); })()); })(); }
function json$__step(p, t) { return p.error !== '' ? (() => { return p; })() : (p.want === 'value') || (p.want === 'value or ]') ? (() => { return t.kind === 'string' ? (() => { return json$__add(p, Duckstruct.Lib.Traits.tag({ value: t.text }, "json/Json::String")); })() : t.kind === 'number' ? (() => { return json$__add(p, Duckstruct.Lib.Traits.tag({ value: Number(t.text) }, "json/Json::Number")); })() : t.kind === 'word' ? (() => { return json$__add(p, t.text === 'null' ? (() => { return Duckstruct.Lib.Traits.tag({  }, "json/Json::Null"); })() : (() => { return Duckstruct.Lib.Traits.tag({ value: t.text === 'true' }, "json/Json::Bool"); })()); })() : t.kind === '[' ? (() => { return json$__open(p, false, 'value or ]'); })() : t.kind === '{' ? (() => { return json$__open(p, true, 'key or }'); })() : (t.kind === ']') && (p.want === 'value or ]') ? (() => { return json$__close(p); })() : (() => { return json$__fail(p, t); })(); })() : (p.want === 'key') || (p.want === 'key or }') ? (() => { return t.kind === 'string' ? (() => { return json$__set_key(p, t.text); })() : (t.kind === '}') && (p.want === 'key or }') ? (() => { return json$__close(p); })() : (() => { return json$__fail(p, t); })(); })() : p.want === ':' ? (() => { return t.kind === ':' ? (() => { return Duckstruct.Lib.Traits.tag({ stack: p.stack, done: p.done, want: 'value', error: '', at: 0 }, "json/Parse"); })() : (() => { return json$__fail(p, t); })(); })() : p.want === ', or close' ? (() => { const __ds_destructure10 = p.stack; const top = __ds_destructure10.at(-1); return t.kind === ',' ? (() => { return Duckstruct.Lib.Traits.tag({ stack: p.stack, done: p.done, want: top.object ? 'key' : 'value', error: '', at: 0 }, "json/Parse"); })() : ((t.kind === ']') && (!top.object)) || ((t.kind === '}') && top.object) ? (() => { return json$__close(p); })() : (() => { return json$__fail(p, t); })(); })() : t.kind === 'end' ? (() => { return p; })() : (() => { return json$__fail(p, t); })(); }
function json$__get(j, key) { return ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "json/Json::Object"))) { const __ds_match16 = __ds_m; const fields = __ds_match16.fields; return (() => { const last = ((__ds_iter) => { 
        let __ds_acc = -1;
        for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++) {
          const p = __ds_iter[__ds_k];
          const found = __ds_acc;
          const i = __ds_k;
          __ds_acc = p.key === key ? (() => { return i; })() : (() => { return found; })();
        }
        return __ds_acc;
       })(fields); return ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "Option::Some"))) { const __ds_match17 = __ds_m; const value = __ds_match17.value; return Duckstruct.Lib.Traits.tag({ value: value.value }, "Option::Some"); } if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "Option::None"))) { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); }  })(array$get$1__n1(fields, last)); })(); } { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); } })(j); }
function json$__at(j, index) { return ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "json/Json::Array"))) { const __ds_match18 = __ds_m; const items = __ds_match18.items; return array$get$1(items, index); } { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); } })(j); }
function json$__parse_text(text) { return (() => { const lexed = json$__lex(text); return lexed.error !== '' ? (() => { return Duckstruct.Lib.Traits.tag({ error: Duckstruct.Lib.Traits.tag({ reason: lexed.error, at: lexed.at, path: '' }, "json/JsonError") }, "Result::Err"); })() : (() => { const end = Duckstruct.Lib.Traits.tag({ kind: 'end', text: '', at: Duckstruct.Lib.Primitive.Str.length(text) }, "json/Tok"); const read = ((__ds_iter) => { 
        let __ds_acc = json$__start();
        for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++) {
          const t = __ds_iter[__ds_k];
          const p = __ds_acc;
          const i = __ds_k;
          __ds_acc = json$__step(p, t);
        }
        return __ds_acc;
       })(Duckstruct.Lib.Primitive.List.push(lexed.tokens, end)); return read.error !== '' ? (() => { return Duckstruct.Lib.Traits.tag({ error: Duckstruct.Lib.Traits.tag({ reason: read.error, at: read.at, path: '' }, "json/JsonError") }, "Result::Err"); })() : (() => { return ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "Option::Some"))) { const __ds_match24 = __ds_m; const value = __ds_match24.value; return Duckstruct.Lib.Traits.tag({ value: value }, "Result::Ok"); } if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "Option::None"))) { return Duckstruct.Lib.Traits.tag({ error: Duckstruct.Lib.Traits.tag({ reason: 'no value', at: 0, path: '' }, "json/JsonError") }, "Result::Err"); }  })(array$get$1(read.done, 0)); })(); })(); })(); }
function json$parse(text) { return json$__parse_text(text); }
function json$__ds_json_field(fields, key) { return ((__ds_iter) => { 
        let __ds_acc = Duckstruct.Lib.Traits.tag({  }, "Option::None");
        for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++) {
          const field = __ds_iter[__ds_k];
          const acc = __ds_acc;
          const i = __ds_k;
          __ds_acc = field.key === key ? (() => { return Duckstruct.Lib.Traits.tag({ value: field.value }, "Option::Some"); })() : (() => { return acc; })();
        }
        return __ds_acc;
       })(fields); }
function json$__ds_json_key(at, key) { return at === '' ? (() => { return key; })() : (() => { return (at + '.') + key; })(); }
function json$__ds_json_fail(reason, at) { return Duckstruct.Lib.Traits.tag({ error: Duckstruct.Lib.Traits.tag({ reason: reason, at: -1, path: at }, "json/JsonError") }, "Result::Err"); }
function json$__ds_json_decodedb1595f5c7(text) { try { return Duckstruct.Lib.Traits.tag({ value: ((__ds_v) => { if (Duckstruct.Lib.Traits.isStruct(__ds_v, "Result::Err")) { throw { __ds_bail: __ds_v }; } return __ds_v.value; })(json$__ds_json_fromdb1595f5c7(((__ds_v) => { if (Duckstruct.Lib.Traits.isStruct(__ds_v, "Result::Err")) { throw { __ds_bail: __ds_v }; } return __ds_v.value; })(json$parse(text)), '')) }, "Result::Ok"); } catch (__ds_e) { if (__ds_e && __ds_e.__ds_bail !== undefined) return __ds_e.__ds_bail; throw __ds_e; } }
function json$__ds_json_fromdb1595f5c7(j, at) { try { return Duckstruct.Lib.Traits.tag({ value: ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "json/Json::Object"))) { const __ds_match31 = __ds_m; const fields = __ds_match31.fields; return (() => { const __ds_f_start = ((__ds_v) => { if (Duckstruct.Lib.Traits.isStruct(__ds_v, "Result::Err")) { throw { __ds_bail: __ds_v }; } return __ds_v.value; })(((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "Option::Some"))) { const __ds_match32 = __ds_m; const __ds_v = __ds_match32.value; return ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "json/Json::Number"))) { const __ds_match33 = __ds_m; const __ds_n1 = __ds_match33.value; return Duckstruct.Lib.Traits.tag({ value: __ds_n1 }, "Result::Ok"); } { return json$__ds_json_fail('expected a number', json$__ds_json_key(at, 'start')); } })(__ds_v); } if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "Option::None"))) { return json$__ds_json_fail('missing field `start`', at); }  })(json$__ds_json_field(fields, 'start'))); return Duckstruct.Lib.Traits.tag({ start: __ds_f_start }, "Input"); })(); } { return ((__ds_v) => { if (Duckstruct.Lib.Traits.isStruct(__ds_v, "Result::Err")) { throw { __ds_bail: __ds_v }; } return __ds_v.value; })(json$__ds_json_fail('expected an object', at)); } })(j) }, "Result::Ok"); } catch (__ds_e) { if (__ds_e && __ds_e.__ds_bail !== undefined) return __ds_e.__ds_bail; throw __ds_e; } }
const input = ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "Result::Ok"))) { const __ds_match27 = __ds_m; const value = __ds_match27.value; return value; } if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "Result::Err"))) { const __ds_match28 = __ds_m; const error = __ds_match28.error; return Duckstruct.Lib.Traits.tag({ start: 0 }, "Input"); }  })(json$__ds_json_decodedb1595f5c7('{"start": 1}'));
function first_above(n) { return ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "Option::None"))) { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); }  })(count_up(n)); }
function count_up(n) { return ((__ds_m) => { if (__ds_m === 0) { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); } { return n > 3 ? (() => { return Duckstruct.Lib.Traits.tag({ value: n }, "Option::Some"); })() : (() => { return count_up(n + 1); })(); } })(n); }
console.log(Duckstruct.Lib.Values.printed(first_above(input.start)));
console.log(Duckstruct.Lib.Values.printed(first_above(input.start - 1)));
async function waited(n) { return (await (async (__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "Option::None"))) { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); }  })((await waited_count(n)))); }
async function waited_count(n) { return (await (async () => { (await time$sleep(1)); return (await (async (__ds_m) => { if (__ds_m === 0) { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); } { return n > 3 ? (() => { return Duckstruct.Lib.Traits.tag({ value: n }, "Option::Some"); })() : (await (async () => { return (await waited_count(n + 1)); })()); } })(n)); })()); }
console.log(Duckstruct.Lib.Values.printed((await waited(input.start))));
console.log(Duckstruct.Lib.Values.printed((await waited(input.start - 1))));
function array$get$1(self, i) { return (() => { const at = Duckstruct.Lib.Values.cast(i, null, "i32"); return ((at === Duckstruct.Lib.Values.cast(i, null, "f64")) && (at >= 0)) && (at < ((__ds_recv) => { return Array.isArray(__ds_recv) ? __ds_recv.length : typeof __ds_recv === "string" ? Duckstruct.Lib.Primitive.Str.length(__ds_recv) : __ds_recv instanceof Uint8Array ? __ds_recv.length : __ds_recv != null && __ds_recv[Symbol.for("duckstruct.map")] ? Duckstruct.Lib.Primitive.Map.length(__ds_recv) : Duckstruct.Lib.Traits.call(__ds_recv, "length", []); })(self)) ? (() => { return Duckstruct.Lib.Traits.tag({ value: Duckstruct.Lib.Values.index(self, at) }, "Option::Some"); })() : (() => { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); })(); })(); }
function array$get$1__n1(self, i) { return (() => { const at = i; return ((at === i) && (at >= 0)) && (at < self.length) ? (() => { return Duckstruct.Lib.Traits.tag({ value: Duckstruct.Lib.Values.index(self, at) }, "Option::Some"); })() : (() => { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); })(); })(); }
function Set$add$2(self, x) { return ((__ds_recv) => { return __ds_recv != null && __ds_recv[Symbol.for("duckstruct.map")] ? Duckstruct.Lib.Primitive.Map.has(__ds_recv, x) : Duckstruct.Lib.Traits.call(__ds_recv, "has", [x]); })(self.__elements) ? (() => { return self; })() : (() => { return Duckstruct.Lib.Traits.tag({ __elements: ((__ds_recv) => { return __ds_recv != null && __ds_recv[Symbol.for("duckstruct.map")] ? Duckstruct.Lib.Primitive.Map.set(__ds_recv, x, true) : __ds_recv.set(x, true); })(self.__elements) }, "Set"); })(); }
function Set$difference$3(self, other) { return Duckstruct.Lib.Traits.tag({ __elements: ((__ds_iter) => { 
        let __ds_acc = Duckstruct.Lib.Primitive.Map.of([]);
        for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++) {
          const x = __ds_iter[__ds_k];
          const m = __ds_acc;
          __ds_acc = ((__ds_recv) => { return __ds_recv != null && __ds_recv[Symbol.for("duckstruct.map")] ? Duckstruct.Lib.Primitive.Map.has(__ds_recv, x) : Duckstruct.Lib.Traits.call(__ds_recv, "has", [x]); })(other) ? (() => { return m; })() : (() => { return Duckstruct.Lib.Primitive.Map.set(m, x, true); })();
        }
        return __ds_acc;
       })(Duckstruct.Lib.Primitive.Map.items(((__ds_recv) => { return __ds_recv instanceof Uint8Array ? Duckstruct.Lib.Primitive.Bytes.to_array(__ds_recv) : Duckstruct.Lib.Traits.call(__ds_recv, "to_array", []); })(self))) }, "Set"); }
function Set$has$4(self, x) { return ((__ds_recv) => { return __ds_recv != null && __ds_recv[Symbol.for("duckstruct.map")] ? Duckstruct.Lib.Primitive.Map.has(__ds_recv, x) : Duckstruct.Lib.Traits.call(__ds_recv, "has", [x]); })(self.__elements); }
function Set$intersect$5(self, other) { return Duckstruct.Lib.Traits.tag({ __elements: ((__ds_iter) => { 
        let __ds_acc = Duckstruct.Lib.Primitive.Map.of([]);
        for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++) {
          const x = __ds_iter[__ds_k];
          const m = __ds_acc;
          __ds_acc = ((__ds_recv) => { return __ds_recv != null && __ds_recv[Symbol.for("duckstruct.map")] ? Duckstruct.Lib.Primitive.Map.has(__ds_recv, x) : Duckstruct.Lib.Traits.call(__ds_recv, "has", [x]); })(other) ? (() => { return Duckstruct.Lib.Primitive.Map.set(m, x, true); })() : (() => { return m; })();
        }
        return __ds_acc;
       })(Duckstruct.Lib.Primitive.Map.items(((__ds_recv) => { return __ds_recv instanceof Uint8Array ? Duckstruct.Lib.Primitive.Bytes.to_array(__ds_recv) : Duckstruct.Lib.Traits.call(__ds_recv, "to_array", []); })(self))) }, "Set"); }
function Set$is_subset$6(self, other) { return Duckstruct.Lib.Traits.call(((__ds_recv) => { return __ds_recv instanceof Uint8Array ? Duckstruct.Lib.Primitive.Bytes.to_array(__ds_recv) : Duckstruct.Lib.Traits.call(__ds_recv, "to_array", []); })(self), "all", [x => ((__ds_recv) => { return __ds_recv != null && __ds_recv[Symbol.for("duckstruct.map")] ? Duckstruct.Lib.Primitive.Map.has(__ds_recv, x) : Duckstruct.Lib.Traits.call(__ds_recv, "has", [x]); })(other)]); }
function Set$length$7(self) { return ((__ds_recv) => { return Array.isArray(__ds_recv) ? __ds_recv.length : typeof __ds_recv === "string" ? Duckstruct.Lib.Primitive.Str.length(__ds_recv) : __ds_recv instanceof Uint8Array ? __ds_recv.length : __ds_recv != null && __ds_recv[Symbol.for("duckstruct.map")] ? Duckstruct.Lib.Primitive.Map.length(__ds_recv) : Duckstruct.Lib.Traits.call(__ds_recv, "length", []); })(self.__elements); }
function Set$remove$8(self, x) { return Duckstruct.Lib.Traits.tag({ __elements: ((__ds_recv) => { return __ds_recv != null && __ds_recv[Symbol.for("duckstruct.map")] ? Duckstruct.Lib.Primitive.Map.remove(__ds_recv, x) : Duckstruct.Lib.Traits.call(__ds_recv, "remove", [x]); })(self.__elements) }, "Set"); }
function Set$to_array$9(self) { return ((__ds_recv) => { return __ds_recv != null && __ds_recv[Symbol.for("duckstruct.map")] ? Duckstruct.Lib.Primitive.Map.keys(__ds_recv) : __ds_recv.keys(); })(self.__elements); }
function Set$union$10(self, other) { return ((__ds_iter) => { 
        let __ds_acc = self;
        for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++) {
          const x = __ds_iter[__ds_k];
          const s = __ds_acc;
          __ds_acc = Duckstruct.Lib.Traits.call(s, "add", [x]);
        }
        return __ds_acc;
       })(Duckstruct.Lib.Primitive.Map.items(((__ds_recv) => { return __ds_recv instanceof Uint8Array ? Duckstruct.Lib.Primitive.Bytes.to_array(__ds_recv) : Duckstruct.Lib.Traits.call(__ds_recv, "to_array", []); })(other))); }
function json$Json$as_array$11(self) { return ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "json/Json::Array"))) { const __ds_match22 = __ds_m; const items = __ds_match22.items; return Duckstruct.Lib.Traits.tag({ value: items }, "Option::Some"); } { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); } })(self); }
function json$Json$as_bool$12(self) { return ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "json/Json::Bool"))) { const __ds_match21 = __ds_m; const value = __ds_match21.value; return Duckstruct.Lib.Traits.tag({ value: value }, "Option::Some"); } { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); } })(self); }
function json$Json$as_number$13(self) { return ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "json/Json::Number"))) { const __ds_match19 = __ds_m; const value = __ds_match19.value; return Duckstruct.Lib.Traits.tag({ value: value }, "Option::Some"); } { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); } })(self); }
function json$Json$as_object$14(self) { return ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "json/Json::Object"))) { const __ds_match23 = __ds_m; const fields = __ds_match23.fields; return Duckstruct.Lib.Traits.tag({ value: fields }, "Option::Some"); } { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); } })(self); }
function json$Json$as_string$15(self) { return ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "json/Json::String"))) { const __ds_match20 = __ds_m; const value = __ds_match20.value; return Duckstruct.Lib.Traits.tag({ value: value }, "Option::Some"); } { return Duckstruct.Lib.Traits.tag({  }, "Option::None"); } })(self); }
function json$Json$at$16(self, index) { return json$__at(self, index); }
function json$Json$get$17(self, key) { return json$__get(self, key); }
function json$Json$is_null$18(self) { return ((__ds_m) => { if ((Duckstruct.Lib.Traits.isStruct(__ds_m, "json/Json::Null"))) { return true; } { return false; } })(self); }
function array$all$19(self, test) { return ((__ds_iter) => { 
        let __ds_acc = true;
        for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++) {
          const x = __ds_iter[__ds_k];
          const acc = __ds_acc;
          const i = __ds_k;
          if ((test)(x)) { __ds_acc = (() => { return acc; })(); } else { { return false; } }
        }
        return __ds_acc;
       })(Duckstruct.Lib.Primitive.Map.items(self)); }
function array$any$20(self, test) { return ((__ds_iter) => { 
        let __ds_acc = false;
        for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++) {
          const x = __ds_iter[__ds_k];
          const acc = __ds_acc;
          const i = __ds_k;
          if ((test)(x)) { { return true; } } else { __ds_acc = (() => { return acc; })(); }
        }
        return __ds_acc;
       })(Duckstruct.Lib.Primitive.Map.items(self)); }
function array$find$21(self, keep) { return ((__ds_iter) => { 
        let __ds_acc = Duckstruct.Lib.Traits.tag({  }, "Option::None");
        for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++) {
          const x = __ds_iter[__ds_k];
          const acc = __ds_acc;
          const i = __ds_k;
          if ((keep)(x)) { { return Duckstruct.Lib.Traits.tag({ value: x }, "Option::Some"); } } else { __ds_acc = (() => { return acc; })(); }
        }
        return __ds_acc;
       })(Duckstruct.Lib.Primitive.Map.items(self)); }
function array$position$22(self, keep) { return ((__ds_iter) => { 
        let __ds_acc = Duckstruct.Lib.Traits.tag({  }, "Option::None");
        for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++) {
          const x = __ds_iter[__ds_k];
          const acc = __ds_acc;
          const i = __ds_k;
          if ((keep)(x)) { { return Duckstruct.Lib.Traits.tag({ value: i }, "Option::Some"); } } else { __ds_acc = (() => { return acc; })(); }
        }
        return __ds_acc;
       })(Duckstruct.Lib.Primitive.Map.items(self)); }
})();