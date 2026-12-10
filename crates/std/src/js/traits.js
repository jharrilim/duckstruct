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
    var structType = Symbol("duckstruct.struct");
    // impls[type][method] = { fn, takesReceiver }
    var impls = {};

    function typeKey(value) {
      switch (typeof value) {
        case "number":
          return "number";
        case "string":
          return "string";
        case "boolean":
          return "boolean";
        default:
          return value == null ? undefined : value[structType];
      }
    }

    return {
      // Marks `value` as an instance of struct `name`.
      tag: function (value, name) {
        Object.defineProperty(value, structType, { value: name });
        return value;
      },
      // Registers `fn` as `method` for values of `type` (a struct name, "number", ...).
      // `takesReceiver`: whether the value is passed as the first argument.
      impl: function (type, method, fn, takesReceiver) {
        (impls[type] = impls[type] || {})[method] = { fn: fn, takesReceiver: takesReceiver };
      },
      // Calls `method` on `recv`: the implementation for its type, or else its own method.
      call: function (recv, method, args) {
        var found = (impls[typeKey(recv)] || {})[method];
        if (found) {
          return found.fn.apply(null, found.takesReceiver ? [recv].concat(args) : args);
        }
        return recv[method].apply(recv, args);
      },
    };
  })();
