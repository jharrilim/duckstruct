// The browser's objects in a Duckstruct program (docs/design/browser.md): what may be null is
// an `Option`, and what the checker didn't know to be a browser object is told by what it is.
// Loaded only when a program needs it. All assignments are idempotent so the same file may be
// embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Host =
  Duckstruct.Lib.Host ||
  (function () {
    // Which struct a value is, where `traits.js` keeps it.
    var STRUCT = Symbol.for("duckstruct.struct");

    // Whether `v` is the browser's: of the type `name`, when it's given. (A type this browser
    // doesn't have has no values.)
    function is(v, name) {
      if (name !== undefined) return typeof globalThis[name] === "function" && v instanceof globalThis[name];
      if (v === null || typeof v !== "object" || Array.isArray(v) || v instanceof Uint8Array) return false;
      var of = Object.getPrototypeOf(v);
      // An object made here inherits from `Object.prototype` alone, and a map or a channel has
      // a mark.
      return (
        of !== null &&
        Object.getPrototypeOf(of) !== null &&
        !v[Symbol.for("duckstruct.map")] &&
        !v[Symbol.for("duckstruct.channel")]
      );
    }

    // `v`, or `null` where it's undefined, as the `Option` whose enum is `name`.
    function option(v, name) {
      var none = v === null || v === undefined;
      var made = none ? {} : { value: v };
      made[STRUCT] = name + (none ? "::None" : "::Some");
      return made;
    }

    // `v` as the browser takes it: an `Option`'s value, or `null`.
    function give(v) {
      var of = v !== null && typeof v === "object" ? v[STRUCT] : undefined;
      if (typeof of !== "string") return v;
      if (/(^|\/)Option::Some$/.test(of)) return v.value;
      return /(^|\/)Option::None$/.test(of) ? null : v;
    }

    // Which of `names` is `v`'s: `[js, option, type]`s, without the types where they're alike.
    function own(v, names) {
      for (var i = 0; i < names.length; i++) {
        if (names[i].length < 3 || is(v, names[i][2])) return names[i];
      }
      return names[0];
    }

    function given(v, name) {
      return name[1] ? option(v, name[1]) : v;
    }

    return {
      is: is,
      option: option,
      give: give,
      // `v.field`, which the browser has by `names`.
      get: function (v, field, names) {
        if (!is(v)) return v[field];
        var name = own(v, names);
        return given(v[name[0]], name);
      },
      set: function (v, field, names, to) {
        if (!is(v)) {
          Duckstruct.Lib.stop(
            "field `" + field + "` can't be set: only a browser object's properties can",
          );
        }
        v[own(v, names)[0]] = give(to);
      },
      call: function (v, names, args) {
        var name = own(v, names);
        return given(v[name[0]].apply(v, args.map(give)), name);
      },
    };
  })();
