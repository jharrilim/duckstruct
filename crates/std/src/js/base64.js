// The `base64` module's fast path (`Duckstruct.Lib.Base64`), over the engine's own base64:
// `Uint8Array`'s `toBase64` and `fromBase64` where it has them, `btoa` and `atob` where it
// doesn't. Loaded only when a program uses the module. All assignments are idempotent so
// the same file may be embedded multiple times.
//
// `encode` gives exactly what the module's own code would. `decode` gives the bytes only
// for text it has checked against every rule the module's own decoder applies, and
// otherwise empty bytes, which sends the text to that decoder: so what's accepted, and
// every error and where it is, stays the module's.

var Duckstruct = (typeof Duckstruct === "object" && Duckstruct) || {};
Duckstruct.Lib = Duckstruct.Lib || {};
Duckstruct.Lib.Base64 =
  Duckstruct.Lib.Base64 ||
  (function () {
    var STANDARD = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    var URL_SAFE = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_";
    // Text in one alphabet, then up to two `=`.
    var STANDARD_TEXT = /^[A-Za-z0-9+\/]*={0,2}$/;
    var URL_SAFE_TEXT = /^[A-Za-z0-9_-]*={0,2}$/;
    // The whitespace the module skips: space, tab, `\r` and `\n` (not `\f`, which the
    // engine's own decoders would skip too).
    var SPACE = /[ \t\r\n]/;
    var SPACES = /[ \t\r\n]+/g;
    var EMPTY = new Uint8Array(0);
    var CHUNK = 0x8000;

    // Bytes as a string with one character (below 256) for each.
    function binary(b) {
      var s = "";
      for (var i = 0; i < b.length; i += CHUNK) {
        s += String.fromCharCode.apply(null, b.subarray(i, i + CHUNK));
      }
      return s;
    }

    function encode(b, url, padding) {
      if (typeof b.toBase64 === "function") {
        return b.toBase64({ alphabet: url ? "base64url" : "base64", omitPadding: !padding });
      }
      var s = btoa(binary(b));
      if (url) s = s.replace(/\+/g, "-").replace(/\//g, "_");
      if (!padding) s = s.replace(/=+$/, "");
      return s;
    }

    function decode(text, url) {
      var s = text;
      if (typeof s !== "string") {
        // Bytes: base64 is ASCII, so any other byte is the module's to report.
        for (var i = 0; i < s.length; i++) {
          if (s[i] > 127) return EMPTY;
        }
        s = binary(s);
      }
      if (SPACE.test(s)) s = s.replace(SPACES, "");
      if (!(url ? URL_SAFE_TEXT : STANDARD_TEXT).test(s)) return EMPTY;
      var eq = s.indexOf("=");
      var body = eq < 0 ? s : s.slice(0, eq);
      var rest = body.length % 4;
      // A lone character at the end, or padding where it can't be or of the wrong length.
      if (body.length === 0 || rest === 1) return EMPTY;
      if (eq >= 0 && (rest === 0 || s.length % 4 !== 0)) return EMPTY;
      // Bits left over in the last character that aren't 0.
      var last = (url ? URL_SAFE : STANDARD).indexOf(body[body.length - 1]);
      if ((rest === 2 && last % 16 !== 0) || (rest === 3 && last % 4 !== 0)) return EMPTY;
      var full = rest === 0 ? body : body + (rest === 2 ? "==" : "=");
      try {
        if (typeof Uint8Array.fromBase64 === "function") {
          return Uint8Array.fromBase64(full, {
            alphabet: url ? "base64url" : "base64",
            lastChunkHandling: "strict",
          });
        }
        var bin = atob(url ? full.replace(/-/g, "+").replace(/_/g, "/") : full);
        var out = new Uint8Array(bin.length);
        for (var j = 0; j < bin.length; j++) out[j] = bin.charCodeAt(j);
        return out;
      } catch (e) {
        return EMPTY;
      }
    }

    return { encode: encode, decode: decode };
  })();
