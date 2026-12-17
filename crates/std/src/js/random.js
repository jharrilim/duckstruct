// The `random` module's leaves (`Duckstruct.Lib.Random`): bytes from the engine's secure
// random source, `crypto.getRandomValues`, which fills at most 65536 bytes a call. Loaded
// only when a program uses the module. All assignments are idempotent so the same file may
// be embedded multiple times.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Random =
  Duckstruct.Lib.Random ||
  (function () {
    var MOST = 65536;

    // `n` random bytes, or empty bytes when there's no secure source to read.
    function bytes(n) {
      var c = typeof crypto === "object" && crypto;
      if (!c || typeof c.getRandomValues !== "function") return new Uint8Array(0);
      var out = new Uint8Array(n);
      for (var at = 0; at < n; at += MOST) {
        c.getRandomValues(out.subarray(at, Math.min(n, at + MOST)));
      }
      return out;
    }

    // 32 random bits, from a pool of 1024 draws refilled as it runs out, or -1 when
    // there's no secure source.
    var pool = new Uint32Array(1024);
    var next = pool.length;
    function u32() {
      if (next === pool.length) {
        var c = typeof crypto === "object" && crypto;
        if (!c || typeof c.getRandomValues !== "function") return -1;
        c.getRandomValues(pool);
        next = 0;
      }
      return pool[next++];
    }

    return { bytes: bytes, u32: u32 };
  })();
