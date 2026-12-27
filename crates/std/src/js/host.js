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

    // The class called `name`, which may be in another (`WebAssembly.Module`), or a package's
    // (`three/Scene`).
    function classOf(name) {
      var slash = name.lastIndexOf("/");
      var from = slash < 0 ? globalThis : (Duckstruct.From || {})[name.slice(0, slash)];
      return name
        .slice(slash + 1)
        .split(".")
        .reduce(function (at, part) {
          return at === undefined || at === null ? undefined : at[part];
        }, from);
    }

    // Whether `v` is the browser's: of the type `name`, when it's given. (A type this browser
    // doesn't have has no values.)
    function is(v, name) {
      if (name !== undefined) {
        var type = classOf(name);
        return typeof type === "function" && v instanceof type;
      }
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

    function tagged(name, value) {
      value[STRUCT] = name;
      return value;
    }

    // `v`, or `null` where it's undefined, as the `Option` whose enum is `name`. `of` makes what's in
    // it the program's, as it does in what follows.
    function option(v, name, of) {
      if (v === null || v === undefined) return tagged(name + "::None", {});
      return tagged(name + "::Some", { value: of ? of(v) : v });
    }

    // Whether `v` is an object of the program's, or options.
    function plain(v) {
      return v !== null && typeof v === "object" && !Array.isArray(v) && !(v instanceof Uint8Array) && !is(v);
    }

    // Which of `names` is `v`'s: `[js, from, to, type]`s, without the types where they're alike.
    function own(v, names) {
      for (var i = 0; i < names.length; i++) {
        if (names[i].length < 4 || is(v, names[i][3])) return names[i];
      }
      return names[0];
    }

    // Whether `v`, whose `field` is wanted, is the browser's: options it gave are an object like any,
    // but for the names in it.
    function has(v, field, names) {
      return is(v) || (plain(v) && !(field in v) && own(v, names)[0] in v);
    }

    // What's done with a property whatever its name, where others call a method.
    var named = {
      "[]": function (v, of) {
        return v[of[0]];
      },
      "[]=": function (v, of) {
        v[of[0]] = of[1];
      },
      "delete []": function (v, of) {
        delete v[of[0]];
      },
      "for await entries": function (v) {
        return Array.fromAsync(v.entries());
      },
      "for await values": function (v) {
        return Array.fromAsync(v.values());
      },
    };

    function from(v, name) {
      return name[1] ? name[1](v) : v;
    }

    function to(v, name, at) {
      return name[2][at] ? name[2][at](v) : v;
    }

    return {
      is: is,
      option: option,
      plain: plain,
      // `v.field`, which the browser has by `names`.
      get: function (v, field, names) {
        if (!has(v, field, names)) return v[field];
        var name = own(v, names);
        return from(v[name[0]], name);
      },
      set: function (v, field, names, value) {
        if (!is(v)) {
          Duckstruct.Lib.stop(
            "field `" + field + "` can't be set: only a browser object's properties can",
          );
        }
        var name = own(v, names);
        v[name[0]] = to(value, name, 0);
      },
      call: function (v, names, args) {
        var name = own(v, names);
        var given = args.map(function (arg, i) {
          return to(arg, name, i);
        });
        return from(name[0][0] === "!"
          ? Duckstruct.Lib.Classes[name[0].slice(1)].apply(undefined, [v].concat(given))
          : named[name[0]] ? named[name[0]](v, given) : v[name[0]].apply(v, given), name);
      },
    };
  })();
