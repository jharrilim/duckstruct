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
    Object.defineProperty(copy, Duckstruct.Lib.Primitive.List.owner, { value: token });
    return copy;
  },
  // Which run of a loop made an array, out of sight of anything else.
  owner: Symbol("duckstruct.owner"),
};
