// What crosses to the browser and back as something else (docs/design/browser.md): an `Option`'s
// value, bytes and lists of numbers, options, maps, handlers, and what it promises. Loaded, after
// `host.js`, only when a program has some of those. All assignments are idempotent so the same file
// may be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Cross =
  Duckstruct.Lib.Cross ||
  (function () {
    // Which struct a value is, where `traits.js` keeps it.
    var STRUCT = Symbol.for("duckstruct.struct");

    function tagged(name, value) {
      value[STRUCT] = name;
      return value;
    }

    // `v` as the browser takes it: an `Option`'s value, or `null`. `of` makes that the browser's, as
    // it does in what follows.
    function give(v, of) {
      var name = v !== null && typeof v === "object" ? v[STRUCT] : undefined;
      if (typeof name === "string") {
        if (/(^|\/)Option::None$/.test(name)) return null;
        if (/(^|\/)Option::Some$/.test(name)) v = v.value;
      }
      return of ? of(v) : v;
    }

    function why(e, error) {
      var isError = e !== null && typeof e === "object" && "message" in e;
      return tagged(error, { name: isError ? String(e.name) : "Error", message: String(isError ? e.message : e) });
    }

    // Functions given to the browser, as they were given: one that's given again (to stop
    // listening) is the same.
    var handlers = new WeakMap();

    return {
      give: give,
      each: function (v, of) {
        return Array.from(v, function (one) {
          return of(one);
        });
      },
      // What `work` gives, or why the browser threw instead, as `task` gives it. One of the program's
      // own errors ends it here too.
      attempt: function (work, name, error) {
        var v;
        try {
          v = work();
        } catch (e) {
          if (e && (e.__ds_stopped || e.__ds_cancelled)) throw e;
          return tagged(name + "::Err", { error: why(e, error) });
        }
        return tagged(name + "::Ok", { value: v });
      },
      // What `promise` comes to, as the `Result` whose enum is `name`. Why it failed is an `error`: a
      // struct of that name, with the browser's name for it and its message.
      task: function (promise, name, error, of) {
        return Promise.resolve(promise).then(
          function (v) {
            return tagged(name + "::Ok", { value: of ? of(v) : v });
          },
          function (e) {
            if (e && (e.__ds_stopped || e.__ds_cancelled)) throw e;
            return tagged(name + "::Err", { error: why(e, error) });
          },
        );
      },
      // The bytes in a buffer or a view of one, as they are now.
      bytes: function (v) {
        return ArrayBuffer.isView(v)
          ? new Uint8Array(v.buffer, v.byteOffset, v.byteLength).slice()
          : new Uint8Array(v).slice();
      },
      // What may be anything: a buffer or a view of one is bytes, or an array of its numbers, as it
      // is where that's known.
      any: function (v) {
        if (v === null || typeof v !== "object" || v instanceof Uint8Array) return v;
        var isView = ArrayBuffer.isView(v);
        if (isView && !(v instanceof DataView || v instanceof Uint8ClampedArray)) return Array.from(v);
        return isView || v instanceof ArrayBuffer ? this.bytes(v) : v;
      },
      // Bytes, or an array of numbers, as the browser's class `name` for them. They're copied: what
      // it writes there isn't the program's.
      view: function (v, name) {
        if (name === "ArrayBuffer") return v.slice().buffer;
        if (name === "DataView") return new DataView(v.slice().buffer);
        return new globalThis[name](v);
      },
      // An object's own properties, as a map.
      map: function (v, of) {
        return Duckstruct.Lib.Primitive.Map.of(
          Object.keys(v).map(function (key) {
            return [key, of ? of(v[key]) : v[key]];
          }),
        );
      },
      // A map, as an object.
      record: function (v, of) {
        var made = {};
        Duckstruct.Lib.Primitive.Map.entries(v).forEach(function (entry) {
          made[entry.key] = of ? of(entry.value) : entry.value;
        });
        return made;
      },
      // An object of the program's as options: `names` has the browser's for each, `[js, of]`.
      options: function (v, names) {
        if (!Duckstruct.Lib.Host.plain(v)) return v;
        var made = {};
        Object.keys(v).forEach(function (key) {
          var name = Object.hasOwn(names, key) ? names[key] : [key];
          // (What the program keeps is as it is.)
          var value = name[1] === null ? v[key] : give(v[key], name[1]);
          if (value !== null) made[name[0]] = value;
        });
        return made;
      },
      // The function that the browser is to call for `f`, as `make` makes it.
      handler: function (f, kind, make) {
        if (typeof f !== "function") return f;
        var made = handlers.get(f);
        if (!made) handlers.set(f, (made = {}));
        return made[kind] || (made[kind] = make(f));
      },
      // Calls `v`'s method `name`, which writes to the `at`th of `args`: that one.
      fill: function (v, name, args, at) {
        v[name].apply(v, args);
        return args[at];
      },
    };
  })();
