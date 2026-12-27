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

    // Whether `v` is JavaScript's own object, a page's element (see `values.js`), and which
    // of them it is: each has a number, once it's asked for.
    var numbers = new WeakMap();
    var last = 0;
    function isForeign(v) {
      if (Array.isArray(v)) return false;
      var of = Object.getPrototypeOf(v);
      return of !== null && Object.getPrototypeOf(of) !== null;
    }
    function numberOf(v) {
      if (!numbers.has(v)) numbers.set(v, ++last);
      return numbers.get(v);
    }

    // A key as text that only an equal one has: each part says what it is, and how long.
    function textOf(key) {
      switch (typeof key) {
        // (An equal `i64` is a `BigInt`, and the same key.)
        case "number":
          return "n" + (key === 0 ? 0 : key) + ";";
        case "bigint":
          return "n" + key + ";";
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
      if (isForeign(key)) return "o" + numberOf(key) + ";";
      text = "{" + key[STRUCT] + "{";
      var fields = Object.keys(key).sort();
      for (var f = 0; f < fields.length; f++) text += fields[f] + ":" + textOf(key[fields[f]]);
      return text + "}";
    }

    function placeOf(store, key) {
      if (typeof key === "object") {
        return store.texts === null ? undefined : store.texts.get(textOf(key));
      }
      var at = store.places.get(key);
      if (at !== undefined || !(typeof key === "bigint" ? store.numbers : store.bigints)) return at;
      return store.places.get(otherSize(key));
    }

    // The number `key` as the type of number it isn't: an `i64` or a `u64` is a `BigInt`, and
    // the others a number, though equal ones are the same key. Only where there's one.
    function otherSize(key) {
      if (typeof key === "bigint") {
        var n = Number(key);
        return n == key ? n : undefined;
      }
      return Number.isInteger(key) ? BigInt(key) : undefined;
    }

    function setPlace(store, key, at) {
      if (typeof key === "object") {
        if (store.texts === null) store.texts = new Map();
        store.texts.set(textOf(key), at);
      } else {
        store.places.set(key, at);
        if (typeof key === "number") store.numbers = true;
        else if (typeof key === "bigint") store.bigints = true;
      }
    }

    function storeOf(entries) {
      // (`numbers`, `bigints`: whether there may be keys that are.)
      var store = {
        entries: entries,
        places: new Map(),
        texts: null,
        numbers: false,
        bigints: false,
      };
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
      if (isForeign(key)) return Object.prototype.toString.call(key).slice(8, -1);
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
          Duckstruct.Lib.stop("the map has no key " + shown(key, false));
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
