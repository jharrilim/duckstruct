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

    // What the trait by which a type says how it's written (`ToString`) is called here.
    var writes;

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

    // What `a`'s type has for an operator, `method` of `trait` ("Add"), if it's one of the
    // program's that has it.
    function own(a, trait, method) {
      if (typeof a !== "object" || a === null) return undefined;
      var ofType = (byTrait[trait] || {})[a[structType]];
      return ofType && ofType[method];
    }

    function run(found, blocking) {
      return ((blocking && found.blocking) || found).fn;
    }

    return {
      // An operator on `a`, which may be of one of the program's types that has it from `trait`
      // (`Add`, by the name it has here), or else is a built-in one. `blocking`: as in `call`.
      add: function (a, b, trait, blocking) {
        var found = own(a, trait, "add");
        return found ? run(found, blocking)(a, b) : Duckstruct.Lib.Values.add(a, b);
      },
      sub: function (a, b, trait, blocking) {
        var found = own(a, trait, "sub");
        return found ? run(found, blocking)(a, b) : a - b;
      },
      mul: function (a, b, trait, blocking) {
        var found = own(a, trait, "mul");
        return found ? run(found, blocking)(a, b) : a * b;
      },
      div: function (a, b, trait, blocking) {
        var found = own(a, trait, "div");
        return found ? run(found, blocking)(a, b) : a / b;
      },
      rem: function (a, b, trait, blocking) {
        var found = own(a, trait, "rem");
        return found ? run(found, blocking)(a, b) : a % b;
      },
      neg: function (a, trait, blocking) {
        var found = own(a, trait, "neg");
        return found ? run(found, blocking)(a) : -a;
      },
      // Below 0 where `a < b`, 0 where they're equal, above 0 where `a > b` (and `NaN` where
      // one of them is).
      compare: function (a, b, trait, blocking) {
        var found = own(a, trait, "compare");
        return found ? run(found, blocking)(a, b) : Duckstruct.Lib.Values.compare(a, b);
      },
      // Has values be written by the `to_string` of `trait` that their types have.
      writeBy: function (trait) {
        writes = trait;
      },
      // The function that writes `value`, if its type says how it's written.
      text: function (value) {
        var found = writes && own(value, writes, "to_string");
        return found && found.fn;
      },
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
      // having them as its own methods), or is one of `builtIn`, if that's given.
      implements: function (value, name, builtIn) {
        if (builtIn && builtIn.indexOf(typeKey(value)) >= 0) return true;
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
