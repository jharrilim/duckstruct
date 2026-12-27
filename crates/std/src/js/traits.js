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

    function ask(version, recv, method, args, trait, blocking) {
      var table = trait === undefined ? impls : byTrait[trait] || {};
      var found = (table[typeKey(recv)] || {})[method];
      if (found) {
        var made = (blocking && found.blocking) || found;
        var fn = (version && made.versions && made.versions[version]) || made.fn;
        return fn.apply(null, found.takesReceiver ? [recv].concat(args) : args);
      }
      var own = recv[method];
      return ((version && own[version]) || own).apply(recv, args);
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
      // `trait`: the trait it's from, for calls that name it. `versions`: those of `fn` for
      // integers, by the names calls ask for them by.
      impl: function (type, method, fn, takesReceiver, trait, versions) {
        var found = { fn: fn, versions: versions, takesReceiver: takesReceiver };
        (impls[type] = impls[type] || {})[method] = found;
        var ofTrait = (byTrait[trait] = byTrait[trait] || {});
        (ofTrait[type] = ofTrait[type] || {})[method] = found;
      },
      // Registers `fn` as the blocking version (for `sync`) of `method`, registered before.
      blocking: function (type, method, fn, trait, versions) {
        byTrait[trait][type][method].blocking = { fn: fn, versions: versions };
      },
      // What a method that uses names of the block its impl is in is until that block runs.
      unmade: function (method) {
        return function () {
          Duckstruct.Lib.stop(
            "`" + method + "` was called before the block its impl is in, whose names it uses, ran",
          );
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
        return ask(undefined, recv, method, args, trait, blocking);
      },
      // The same, with the version called `version` for the arguments, if there's one.
      ask: ask,
    };
  })();
