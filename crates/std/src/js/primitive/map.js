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

    // `store`: `{ entries, places, bytes }`, or null once there's a newer version.
    // `entries` are `{ key, value }` in order, with null where one was removed; `places`
    // is where each key is, and `bytes` the same for keys that are bytes (or null).
    function Version(store, size) {
      this.store = store;
      this.size = size;
      // For an older version: the newer one, and what was at `at` before its change
      // (undefined when there was nothing: the entry was added).
      this.next = null;
      this.at = 0;
      this.before = undefined;
    }

    // Bytes as a key of `bytes`: by what they hold, rather than which they are.
    function textOf(key) {
      var text = "";
      for (var i = 0; i < key.length; i++) text += String.fromCharCode(key[i]);
      return text;
    }

    function placeOf(store, key) {
      if (key instanceof Uint8Array) {
        return store.bytes === null ? undefined : store.bytes.get(textOf(key));
      }
      return store.places.get(key);
    }

    function setPlace(store, key, at) {
      if (key instanceof Uint8Array) {
        if (store.bytes === null) store.bytes = new Map();
        store.bytes.set(textOf(key), at);
      } else {
        store.places.set(key, at);
      }
    }

    function storeOf(entries) {
      var store = { entries: entries, places: new Map(), bytes: null };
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

    function shown(key) {
      if (!(key instanceof Uint8Array)) return String(key);
      var hex = "";
      for (var i = 0; i < key.length; i++) hex += (key[i] < 16 ? "0" : "") + key[i].toString(16);
      return hex;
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
          console.error("the map has no key " + shown(key));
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
        if (key instanceof Uint8Array) store.bytes.delete(textOf(key));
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
