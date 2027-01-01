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
    // Where a struct instance keeps which struct it is (see `traits.js`).
    var STRUCT = Symbol.for("duckstruct.struct");
    // What marks an array as a tuple, `(a, b)`: it's written so, and is otherwise an array.
    var TUPLE = Symbol.for("duckstruct.tuple");
    var stop = Duckstruct.Lib.stop;

    // The array `xs`, as a tuple.
    function tuple(xs) {
      // (Assigned, as a struct's type is: see `traits.js`.)
      xs[TUPLE] = true;
      return xs;
    }

    function isObject(v) {
      return v !== null && typeof v === "object";
    }

    // Whether `v`, an object that's none of Duckstruct's others (an array, bytes, a map, a
    // channel, a task), is JavaScript's own: a page's element, an event, an `Error`. It's more
    // than its fields, which it may have none of. An object made here, or by `JSON.parse`,
    // inherits from nothing but `Object`.
    function isForeign(v) {
      var of = Object.getPrototypeOf(v);
      return of !== null && Object.getPrototypeOf(of) !== null;
    }

    function isNumber(v) {
      return typeof v === "number" || typeof v === "bigint";
    }

    // Deep equality: arrays element by element, objects (and struct instances, including
    // which struct they are) field by field; numbers by what they are, whichever type each is
    // (an `i64` is a `BigInt`: `1n` and `1`); anything else as `===`.
    function equals(a, b) {
      if (a === b) return true;
      if (!isObject(a) || !isObject(b)) return isNumber(a) && isNumber(b) && a == b;
      // Two of one struct have the same fields.
      var struct = a[STRUCT];
      if (typeof struct === "string" && struct === b[STRUCT]) {
        for (var field in a) {
          var x = a[field];
          var y = b[field];
          if (x !== y && !equals(x, y)) return false;
        }
        return true;
      }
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
      if (a[STRUCT] !== b[STRUCT]) return false;
      // As a channel is.
      if (isForeign(a) || isForeign(b)) return false;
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
        return joined(a, b);
      }
      return a + b;
    }

    // `a` and then `b`, which are bytes. Adding to what was itself made so leaves as much room again after it, for
    // what's added next: a loop that builds bytes copies each a few times, not once for all that come after.
    // Nothing sees the room, and a value's own bytes are never written again. `USED` is where a buffer's end so far is,
    // so only the first to add to a value gets what follows it.
    var USED = Symbol("used");
    function joined(a, b) {
      var n = a.length + b.length;
      var end = a.byteOffset + a.length;
      var grows = a.buffer[USED] === end;
      if (grows && end + b.length <= a.buffer.byteLength) {
        a.buffer[USED] = end + b.length;
        var more = new Uint8Array(a.buffer, a.byteOffset, n);
        more.set(b, a.length);
        return more;
      }
      var out = grows ? new Uint8Array(new ArrayBuffer(n * 2), 0, n) : new Uint8Array(n);
      out.set(a, 0);
      out.set(b, a.length);
      // (A few bytes are as quick to copy.)
      if (n >= 256) out.buffer[USED] = n;
      return out;
    }

    // A promise can't give another: one that's kept with a promise, or with anything that has a
    // function `then`, waits for that and gives what it does. A task can (a task of a task), so a
    // promise is kept with a `Kept` of such a value, which only `given` and `wait` see.
    function Kept(value) {
      this.value = value;
    }

    // `v`, as an async function returns it.
    function kept(v) {
      return isObject(v) && typeof v.then === "function" ? new Kept(v) : v;
    }

    // `v`, what a promise gave, as the value it was kept with.
    function given(v) {
      return v instanceof Kept ? v.value : v;
    }

    // Whether `await` waits for what's in `v`: an array or an object, and not a struct, a tuple, or
    // anything else that's made of parts.
    function isOpen(v) {
      if (Array.isArray(v)) return !v[TUPLE];
      return (
        isObject(v) &&
        v[STRUCT] === undefined &&
        !(v instanceof Promise || v instanceof Uint8Array || v[MAP] || v[CHANNEL] || isForeign(v))
      );
    }

    // `v`, an array or an object, with what `of` gives for each part of it.
    function each(v, of) {
      if (Array.isArray(v)) return v.map(of);
      var out = {};
      for (var name of Object.keys(v)) out[name] = of(v[name]);
      return out;
    }

    // What `await v` waits for: `v` itself if it's a task, or each task in it, however deep. What it
    // comes to is `given`'s to read.
    function wait(v) {
      if (v instanceof Promise) return v;
      if (!isOpen(v)) return kept(v);
      var parts = Array.isArray(v) ? v : Object.values(v);
      return Promise.all(parts.map(wait)).then(function (values) {
        var i = 0;
        return kept(
          each(v, function () {
            return given(values[i++]);
          }),
        );
      });
    }

    // Waits for each task in `v`, an array or an object, one after another, and gives their values in the same shape.
    // `task` is the one that waits, in a program that can cancel it. (For `yield*`: see `task`.)
    function* waitEach(v, task) {
      var tasks = Duckstruct.Lib.Tasks;
      var out = Array.isArray(v) ? [] : {};
      for (var key of Object.keys(v)) {
        var part = v[key];
        if (part instanceof Promise) {
          part = task ? tasks.on(task, yield tasks.wait(task, part)) : yield part;
        }
        out[key] = part;
      }
      return out;
    }

    // In a blocking version (for `sync`): a task of `v` that's done, which `finished` can read.
    var DONE = Symbol("done");
    function done(v) {
      var task = Promise.resolve(kept(v));
      task[DONE] = { value: v };
      return task;
    }

    // `v`, which a function called with `sync` waits for: what's in each task, unless it's one that
    // was running before the call, which only `await` can wait for.
    function finished(v) {
      if (v instanceof Promise) {
        if (v[DONE]) return v[DONE].value;
        stop("`sync` can't wait for a task that's already running");
      }
      return isOpen(v) ? each(v, finished) : v;
    }

    // `xs[i]`: the element, or else the program stops with why, as a failed `?` at the
    // top level does.
    // The range is checked first, as the LLVM backend does: `5.5` is out of range.
    // And `m[key]`.
    function index(xs, i) {
      // (A map has no `length`.)
      if (typeof i === "number" && i >= 0 && i < xs.length && (i | 0) === i) return xs[i];
      return indexAny(xs, i);
    }

    // The same, of bytes.
    function byte(xs, i) {
      if (typeof i === "number" && i >= 0 && i < xs.length && (i | 0) === i) return xs[i];
      return indexAny(xs, i);
    }

    function indexAny(xs, i) {
      if (xs[MAP]) return xs[MAP].at(xs, i);
      if (typeof i === "bigint") i = Number(i);
      if (!(i >= 0 && i < xs.length)) {
        var whose = xs instanceof Uint8Array ? "the bytes' length" : "the array's length";
        stop("index " + i + " is out of range: " + whose + " is " + xs.length);
      }
      if (Math.floor(i) !== i) {
        stop("index " + i + " isn't a whole number");
      }
      return xs[i];
    }

    // `a.dot(b)`, of `f64`s, or of the type `t` that each step is rounded to. It has 16
    // running sums, the upper half of them added to the lower until there's one, and then what's
    // left over. (A native program has as many as suit the processor, so its last digits may differ.)
    function dot(a, b, t) {
      var n = a.length;
      if (b.length !== n) {
        stop("`dot` takes arrays of the same length, not of " + n + " and " + b.length);
      }
      return dotAt(a, 0, b, 0, n, t);
    }

    // `a.__dot_at(at, b, from, n)`: of the `n` numbers of `a` from `at` and those of `b` from `from`.
    function dotAt(a, at, b, from, n, t) {
      var round =
        t === "f32" ? Math.fround : t === "f16" ? f16round : t === "bf16" ? bf16round : Number;
      var sums = new Array(16).fill(0);
      var i = 0;
      for (; i + 16 <= n; i += 16) {
        for (var j = 0; j < 16; j++) sums[j] = round(sums[j] + round(a[at + i + j] * b[from + i + j]));
      }
      for (var half = 8; half > 0; half >>= 1) {
        for (var k = 0; k < half; k++) sums[k] = round(sums[k] + sums[k + half]);
      }
      var sum = sums[0];
      for (; i < n; i++) sum = round(sum + round(a[at + i] * b[from + i]));
      return sum;
    }

    // `a.__matmul(at, b, from, count, step, rows, mid, cols)`: `count` products of the `rows` by `mid`
    // numbers of `a` from `at`, and on, with the `mid` by `cols` of `b` from `from`, and each `step`
    // after. (A native program adds in another order, as with `dot`.)
    function matmul(a, at, b, from, count, step, rows, mid, cols, t) {
      var round = t === "f32" ? Math.fround : Number;
      var out = new Array(count * rows * cols).fill(0);
      for (var z = 0; z < count; z++) {
        for (var i = 0; i < rows; i++) {
          var to = (z * rows + i) * cols;
          for (var k = 0; k < mid; k++) {
            var x = a[at + (z * rows + i) * mid + k], row = from + z * step + k * cols;
            for (var j = 0; j < cols; j++) out[to + j] = round(out[to + j] + round(x * b[row + j]));
          }
        }
      }
      return out;
    }

    // `xs.__laid(at, count, sizes, steps)`: the `count` numbers of a tensor of `sizes` that are `steps`
    // apart in `xs` in each dimension.
    function laid(xs, at, count, sizes, steps) {
      var out = [], places = sizes.map(function () { return 0; });
      while (out.length < count) {
        out.push(xs[at]);
        for (var d = sizes.length - 1; d >= 0; d--) {
          at += steps[d];
          if (++places[d] < sizes[d]) break;
          at -= places[d] * steps[d];
          places[d] = 0;
        }
      }
      return out;
    }

    // `xs.set(i, x)`: a copy with `x` at `i`, which is checked as `xs[i]`'s is.
    function set(xs, i, x) {
      index(xs, i);
      var copy = xs.slice();
      copy[Number(i)] = x;
      return copy;
    }
    // `set` where nothing else can see `xs` once this run of a loop has made it: in place, in an
    // array the run made (see `pushOwned` in primitive/list.js).
    function setOwned(xs, i, x, token, owner) {
      index(xs, i);
      if (xs[owner] !== token) {
        xs = xs.slice();
        xs[owner] = token;
      }
      xs[Number(i)] = x;
      return xs;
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

    // `v`, the result of arithmetic on integers of type `t`, if it fits in one.
    function fit(v, t) {
      // (Most are this, and nearly all arithmetic comes here, so it's small enough to go where it's called.)
      if (t === "i32" && typeof v === "number" && (v | 0) === v) return v | 0;
      return fitted(v, t);
    }

    function fitted(v, t) {
      var l = LIMITS[t];
      if (!(v >= l[0] && v <= l[1])) {
        stop("integer overflow: the result doesn't fit in " + (t[0] === "i" ? "an " : "a ") + t);
      }
      // `-0` is `0` for integers.
      return typeof v === "number" ? v + 0 : v;
    }

    // `v`, a value whose type wasn't known when compiling, for arithmetic with an `i64` or a `u64`:
    // a number is one that was written without a type (`2`).
    function big(v) {
      return typeof v === "number" ? BigInt(v) : v;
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
        stop("shift amount is out of range: " + (t[0] === "i" ? "an " : "a ") + t + " shifts by 0 to " + (bits - 1));
      }
      return Number(n);
    }

    // `a << n` for `a` of integer type `t`: the bits shifted past its width dropped.
    function shl(a, n, t) {
      if (t === "i32" && n >= 0 && n < 32 && typeof n === "number") return a << n;
      n = amount(n, t);
      return wrap(typeof a === "bigint" ? a << BigInt(n) : a << n, t);
    }

    // `a >> n` for `a` of integer type `t`: arithmetic for a signed type, logical for an
    // unsigned one.
    function shr(a, n, t) {
      if (t === "i32" && n >= 0 && n < 32 && typeof n === "number") return a >> n;
      n = amount(n, t);
      if (typeof a === "bigint") return a >> BigInt(n);
      return t === "u32" ? a >>> n : a >> n;
    }

    // `a / b` on integers: toward zero.
    function idiv(a, b, t) {
      if (typeof a === "bigint") {
        if (b === 0n) stop("division by zero");
        return fit(a / b, t);
      }
      if (b === 0) stop("division by zero");
      if (t === "i32" && b !== -1) return (a / b) | 0;
      return fit(Math.trunc(a / b), t);
    }

    // `a % b` on integers: with the sign of `a`.
    function irem(a, b, t) {
      if (typeof a === "bigint") {
        if (b === 0n) stop("division by zero");
        return a % b;
      }
      if (b === 0) stop("division by zero");
      return (a % b) + 0;
    }

    // `v as to`, `v` of type `from`: a float to an integer truncates and saturates (`NaN`
    // is 0), an integer to a narrower one wraps.
    // A `from` of `null` is a number whose type isn't known when compiling: a `BigInt` is
    // an `i64` or a `u64`, and another is taken as a float.
    function cast(v, from, to) {
      // (A whole number that fits is itself.)
      if (typeof v === "number" && (v | 0) === v && (to === "i32" || (v >= 0 && (to === "u8" || to === "u32") && (to === "u32" || v <= 255)))) return v | 0;
      return castAny(v, from, to);
    }

    function castAny(v, from, to) {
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
      if (!big && typeof v === "number") return wrap(v, to);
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

    // Numbers as the bytes of their type `t`, the most significant first if `big`:
    // `xs.to_le_bytes()` and `xs.to_be_bytes()`, and `count` of them read back from `at`, where
    // they're known to be. Each NaN is written as the one with only its quiet bit set.
    var numbers = {
      i8: [1, "Int8"], u8: [1, "Uint8"], i16: [2, "Int16"], u16: [2, "Uint16"],
      i32: [4, "Int32"], u32: [4, "Uint32"], i64: [8, "BigInt64"], u64: [8, "BigUint64"],
      f16: [2, "Uint16", f16bits, f16ofBits], bf16: [2, "Uint16", bf16bits, bf16ofBits],
      f32: [4, "Float32"], f64: [8, "Float64"],
    };
    var isLittle = new Uint8Array(new Uint16Array([1]).buffer)[0] === 1;
    var whole = { i8: Int8Array, u8: Uint8Array, i16: Int16Array, u16: Uint16Array, i32: Int32Array, u32: Uint32Array };
    function toNumberBytes(xs, t, big) {
      var size = numbers[t][0];
      var set = "set" + numbers[t][1];
      var bits = numbers[t][2];
      // (Of these, the machine's own arrays have what's asked for, on one that has the lowest byte first.)
      if (!big && isLittle && whole[t]) return new Uint8Array(new whole[t](xs).buffer);
      var out = new Uint8Array(xs.length * size);
      var view = new DataView(out.buffer);
      for (var i = 0; i < xs.length; i++) {
        var x = xs[i];
        if (bits) view[set](i * size, bits(x), !big);
        else if (x === x) view[set](i * size, x, !big);
        else if (size === 4) view.setUint32(i * size, 0x7fc00000, !big);
        else view.setBigUint64(i * size, BigInt("0x7ff8000000000000"), !big);
      }
      return out;
    }
    function ofNumberBytes(b, at, count, t, big) {
      var size = numbers[t][0];
      var get = "get" + numbers[t][1];
      var of = numbers[t][3];
      var view = new DataView(b.buffer, b.byteOffset, b.length);
      var out = [];
      for (var i = 0; i < count; i++) {
        var x = view[get](at + i * size, !big);
        out.push(of ? of(x) : x);
      }
      return out;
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
    // character written as two units (from 0xd800) meets one from 0xe000 on. Bytes are in the
    // order of the first that differs, and one that runs out first is less.
    function compare(a, b) {
      if (typeof a !== "string" && !(a instanceof Uint8Array)) return a < b ? -1 : a > b ? 1 : a == b ? 0 : NaN;
      var n = Math.min(a.length, b.length);
      var i;
      if (typeof a !== "string") {
        for (i = 0; i < n; i++) if (a[i] !== b[i]) return a[i] - b[i];
        return a.length - b.length;
      }
      for (i = 0; i < n; i++) {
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

    // The positions of `xs`'s elements (numbers, strings or bytes) in order, largest first if
    // `descending`: equal ones in the order they're in, and NaN last, either way.
    function order(xs, descending) {
      var way = descending ? -1 : 1;
      // Numbers with no NaN, as most are.
      var isPlain = xs.every(function (x) {
        return typeof x === "number" && x === x;
      });
      if (isPlain) {
        var at = new Uint32Array(xs.length);
        for (var k = 0; k < at.length; k++) at[k] = k;
        at.sort(function (i, j) {
          return xs[i] < xs[j] ? -way : xs[i] > xs[j] ? way : i - j;
        });
        return Array.from(at);
      }
      return xs
        .map(function (_, i) {
          return i;
        })
        .sort(function (i, j) {
          return compareKeys(xs[i], xs[j], way) || i - j;
        });
    }

    // The elements of `xs` in that order.
    function sorted(xs, descending) {
      return order(xs, descending).map(function (i) {
        return xs[i];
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
      if (isForeign(v)) return kind(v);
      var name = v[STRUCT];
      var says = name !== undefined && Duckstruct.Lib.Traits && Duckstruct.Lib.Traits.text(v);
      if (says) return says(v);
      var keys = (name !== undefined && declared[name]) || Object.keys(v).sort();
      var own = name === undefined ? "" : name.slice(name.lastIndexOf("/") + 1);
      // The prelude's `Set`: its elements alone.
      if (isSet(v, own)) {
        return "Set {" + v.__elements[MAP].entries(v.__elements).map(function (e) {
          return text(e.key);
        }).join(", ") + "}";
      }
      if (!keys.length) return own.indexOf("::") >= 0 ? own : own ? own + " {}" : "{}";
      // A struct whose fields have no names: `Meters(2.5)`.
      if (keys[0] === "0") {
        return own + "(" + keys.map(function (k) { return text(v[k]); }).join(", ") + ")";
      }
      var fields = keys.map(function (k) {
        return k + ": " + text(v[k]);
      });
      return (own ? own + " " : "") + "{ " + fields.join(", ") + " }";
    }

    // What JavaScript's own object `v` is: `HTMLDivElement`.
    function kind(v) {
      var name = Object.prototype.toString.call(v).slice(8, -1);
      return name === "Object" ? String((v.constructor && v.constructor.name) || name) : name;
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
      // As JavaScript has it (a `DOMRect` says what its JSON is).
      if (isForeign(v)) return JSON.stringify(v) || "null";
      var name = v[STRUCT];
      var own = name === undefined ? "" : name.slice(name.lastIndexOf("/") + 1);
      if (own === "Option::None") return "null";
      // The prelude's `Set`: an array of its elements.
      if (isSet(v, own)) {
        return "[" + v.__elements[MAP].entries(v.__elements).map(function (e) {
          return json(e.key);
        }).join(",") + "]";
      }
      if (own === "Option::Some") return json(v[0]);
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
      // A tuple struct: its value, or an array of its values. A variant has that as `"value"`.
      if (keys[0] === "0") {
        var held = keys.map(function (k) { return json(v[k]); }).join(",");
        if (keys.length > 1) held = "[" + held + "]";
        return cut < 0 ? held : '{"type":' + JSON.stringify(variant) + ',"value":' + held + "}";
      }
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

    // `v` in a string, `"${v}"`, where its type may say how it's written.
    function string(v) {
      return isObject(v) ? text(v) : v;
    }

    // The promise of what the generator function `body` returns, going on with what each promise it gives
    // does: an async function whose `await`s can be in functions inside it, through `yield*`.
    // It takes the turns that `await` does.
    function task(body) {
      return new Promise(function (done, fail) {
        var steps = body();
        function go(how, value) {
          var step;
          try {
            step = steps[how](value);
          } catch (e) {
            fail(e);
            return;
          }
          if (step.done) done(step.value);
          else Promise.resolve(step.value).then(next, thrown);
        }
        function next(value) {
          go("next", value);
        }
        function thrown(e) {
          go("throw", e);
        }
        next();
      });
    }

    return {
      task: task,
      waitEach: waitEach,
      equals: equals,
      add: add,
      tuple: tuple,
      index: index,
      byte: byte,
      set: set,
      setOwned: setOwned,
      range: range,
      kept: kept,
      given: given,
      wait: wait,
      done: done,
      finished: finished,
      compare: compare,
      order: order,
      sorted: sorted,
      declare: declare,
      text: text,
      json: json,
      printed: printed,
      string: string,
      fit: fit,
      big: big,
      idiv: idiv,
      irem: irem,
      shl: shl,
      shr: shr,
      cast: cast,
      dot: dot,
      dotAt: dotAt,
      matmul: matmul,
      laid: laid,
      f16round: f16round,
      bf16round: bf16round,
      f16bits: f16bits,
      f16ofBits: f16ofBits,
      toNumberBytes: toNumberBytes,
      ofNumberBytes: ofNumberBytes,
      bf16bits: bf16bits,
      bf16ofBits: bf16ofBits,
    };
  })();
